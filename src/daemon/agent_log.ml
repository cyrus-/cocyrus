(* Persistent log of recent AI / MCP edits so the user can inspect and revert
   changes made by external agents directly from the cocyrus top bar. *)

open Cocyrus_core
open Node_ffi

let max_entries = 200

type undo_op =
  | Undo_delete_blocks of string list
  | Undo_restore_block of {
      block_id : string;
      content : string;
      archived : bool;
      snoozed_until : float option;
      after_content : string option;
      after_archived : bool option;
    }
  | Undo_restore_position of {
      block_id : string;
      parent_kind : string; (* "page" | "block" *)
      parent_id : string;
      index : int;
    }

type entry = {
  id : string;
  timestamp : float;
  tool : string;
  action : string;
  summary : string;
  page_id : string;
  page_title : string;
  block_id : string;
  breadcrumb : string;
  before_content : string option;
  after_content : string option;
  before_archived : bool option;
  after_archived : bool option;
  created_block_ids : string list;
  undo_ops : undo_op list;
  seen : bool;
  reverted : bool;
}

type t = {
  path : string;
  mutable entries : entry list;
}

let opt_string_to_json = function
  | Some s -> `String s
  | None -> `Null

let opt_bool_to_json = function
  | Some b -> `Bool b
  | None -> `Null

let opt_float_to_json = function
  | Some f -> `Float f
  | None -> `Null

let undo_op_to_json = function
  | Undo_delete_blocks ids ->
      `Assoc
        [
          ("kind", `String "delete_blocks");
          ("blockIds", `List (List.map (fun s -> `String s) ids));
        ]
  | Undo_restore_block
      { block_id; content; archived; snoozed_until; after_content; after_archived }
    ->
      `Assoc
        [
          ("kind", `String "restore_block");
          ("blockId", `String block_id);
          ("content", `String content);
          ("archived", `Bool archived);
          ("snoozedUntil", opt_float_to_json snoozed_until);
          ("afterContent", opt_string_to_json after_content);
          ("afterArchived", opt_bool_to_json after_archived);
        ]
  | Undo_restore_position { block_id; parent_kind; parent_id; index } ->
      `Assoc
        [
          ("kind", `String "restore_position");
          ("blockId", `String block_id);
          ("parentKind", `String parent_kind);
          ("parentId", `String parent_id);
          ("index", `Int index);
        ]

let is_revertible (e : entry) : bool =
  (not e.reverted)
  && (e.undo_ops <> []
     || ((e.tool = "create_blocks" || e.tool = "import_markdown")
        && e.created_block_ids <> [])
     || e.tool = "update_block"
     || (e.tool = "archive_block" && e.after_archived = Some true))

let entry_to_json (e : entry) : Yojson.Safe.t =
  `Assoc
    [
      ("id", `String e.id);
      ("timestamp", `Float e.timestamp);
      ("tool", `String e.tool);
      ("action", `String e.action);
      ("summary", `String e.summary);
      ("pageId", `String e.page_id);
      ("pageTitle", `String e.page_title);
      ("blockId", `String e.block_id);
      ("breadcrumb", `String e.breadcrumb);
      ("beforeContent", opt_string_to_json e.before_content);
      ("afterContent", opt_string_to_json e.after_content);
      ("beforeArchived", opt_bool_to_json e.before_archived);
      ("afterArchived", opt_bool_to_json e.after_archived);
      ( "createdBlockIds",
        `List (List.map (fun s -> `String s) e.created_block_ids) );
      ("undoOps", `List (List.map undo_op_to_json e.undo_ops));
      ("revertible", `Bool (is_revertible e));
      ("seen", `Bool e.seen);
      ("reverted", `Bool e.reverted);
    ]

let get_str fields k d =
  match List.assoc_opt k fields with
  | Some (`String s) -> s
  | _ -> d

let get_str_opt fields k =
  match List.assoc_opt k fields with
  | Some (`String s) -> Some s
  | _ -> None

let get_bool fields k d =
  match List.assoc_opt k fields with
  | Some (`Bool b) -> b
  | _ -> d

let get_bool_opt fields k =
  match List.assoc_opt k fields with
  | Some (`Bool b) -> Some b
  | _ -> None

let get_float fields k d =
  match List.assoc_opt k fields with
  | Some (`Float f) -> f
  | Some (`Int i) -> float_of_int i
  | _ -> d

let get_float_opt fields k =
  match List.assoc_opt k fields with
  | Some (`Float f) -> Some f
  | Some (`Int i) -> Some (float_of_int i)
  | _ -> None

let get_int fields k d =
  match List.assoc_opt k fields with
  | Some (`Int i) -> i
  | Some (`Float f) -> int_of_float f
  | _ -> d

let get_str_list fields k =
  match List.assoc_opt k fields with
  | Some (`List xs) ->
      List.filter_map (function `String s -> Some s | _ -> None) xs
  | _ -> []

let undo_op_of_json = function
  | `Assoc fs -> (
      match get_str fs "kind" "" with
      | "delete_blocks" ->
          let ids = get_str_list fs "blockIds" in
          if ids = [] then None else Some (Undo_delete_blocks ids)
      | "restore_block" ->
          let block_id = get_str fs "blockId" "" in
          if block_id = "" then None
          else
            Some
              (Undo_restore_block
                 {
                   block_id;
                   content = get_str fs "content" "";
                   archived = get_bool fs "archived" false;
                   snoozed_until = get_float_opt fs "snoozedUntil";
                   after_content = get_str_opt fs "afterContent";
                   after_archived = get_bool_opt fs "afterArchived";
                 })
      | "restore_position" ->
          let block_id = get_str fs "blockId" "" in
          let parent_id = get_str fs "parentId" "" in
          let parent_kind = get_str fs "parentKind" "" in
          if block_id = "" || parent_id = "" then None
          else
            Some
              (Undo_restore_position
                 {
                   block_id;
                   parent_kind;
                   parent_id;
                   index = get_int fs "index" 0;
                 })
      | _ -> None)
  | _ -> None

let entry_of_json = function
  | `Assoc fields ->
      let id = get_str fields "id" "" in
      if id = "" then None
      else
        let undo_ops =
          match List.assoc_opt "undoOps" fields with
          | Some (`List xs) -> List.filter_map undo_op_of_json xs
          | _ -> []
        in
        Some
          {
            id;
            timestamp = get_float fields "timestamp" 0.0;
            tool = get_str fields "tool" "";
            action = get_str fields "action" "";
            summary = get_str fields "summary" "";
            page_id = get_str fields "pageId" "";
            page_title = get_str fields "pageTitle" "";
            block_id = get_str fields "blockId" "";
            breadcrumb = get_str fields "breadcrumb" "";
            before_content = get_str_opt fields "beforeContent";
            after_content = get_str_opt fields "afterContent";
            before_archived = get_bool_opt fields "beforeArchived";
            after_archived = get_bool_opt fields "afterArchived";
            created_block_ids = get_str_list fields "createdBlockIds";
            undo_ops;
            seen = get_bool fields "seen" false;
            reverted = get_bool fields "reverted" false;
          }
  | _ -> None

let take n xs =
  let rec loop k acc = function
    | [] -> List.rev acc
    | _ when k <= 0 -> List.rev acc
    | x :: rest -> loop (k - 1) (x :: acc) rest
  in
  loop n [] xs

let persist (t : t) =
  let json = `Assoc [ ("edits", `List (List.map entry_to_json t.entries)) ] in
  write_file_atomic_utf8 t.path (Yojson.Safe.pretty_to_string json ^ "\n")

let create ~data_dir : t =
  let path = path_join [ data_dir; "agent-edits.json" ] in
  let entries =
    match read_file_utf8 path with
    | None -> []
    | Some raw -> (
        try
          match Yojson.Safe.from_string raw with
          | `Assoc fields -> (
              match List.assoc_opt "edits" fields with
              | Some (`List xs) -> take max_entries (List.filter_map entry_of_json xs)
              | _ -> [])
          | _ -> []
        with _ -> [])
  in
  { path; entries }

let record (t : t) ~(tool : string) ~(action : string) ~(summary : string)
    ~(page_id : string) ~(page_title : string) ~(block_id : string)
    ~(breadcrumb : string) ?before_content ?after_content ?before_archived
    ?after_archived ?(created_block_ids = []) ?(undo_ops = []) ?(seen = false)
    () : entry =
  let e =
    {
      id = Id.fresh ~prefix:"ae" ();
      timestamp = now_ms ();
      tool;
      action;
      summary;
      page_id;
      page_title;
      block_id;
      breadcrumb;
      before_content;
      after_content;
      before_archived;
      after_archived;
      created_block_ids;
      undo_ops;
      seen;
      reverted = false;
    }
  in
  t.entries <- take max_entries (e :: t.entries);
  persist t;
  e

let unseen_count (t : t) : int =
  List.fold_left (fun acc e -> if e.seen then acc else acc + 1) 0 t.entries

let list_json (t : t) ?(limit = 50) () : Yojson.Safe.t =
  let slice = take (max 1 (min max_entries limit)) t.entries in
  `Assoc
    [
      ("unseenCount", `Int (unseen_count t));
      ("total", `Int (List.length t.entries));
      ("edits", `List (List.map entry_to_json slice));
    ]

let mark_seen (t : t) ?id () : int =
  let changed = ref false in
  t.entries <-
    List.map
      (fun e ->
        let match_ =
          match id with
          | None -> true
          | Some target -> e.id = target
        in
        if match_ && not e.seen then (
          changed := true;
          { e with seen = true })
        else e)
      t.entries;
  if !changed then persist t;
  unseen_count t

let find (t : t) (id : string) : entry option =
  List.find_opt (fun e -> e.id = id) t.entries

let mark_reverted (t : t) (id : string) : unit =
  t.entries <-
    List.map
      (fun e -> if e.id = id then { e with reverted = true; seen = true } else e)
      t.entries;
  persist t
