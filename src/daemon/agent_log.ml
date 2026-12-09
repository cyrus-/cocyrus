(* Persistent log of recent AI / MCP edits so the user can inspect and revert
   changes made by external agents directly from the cocyrus top bar. *)

open Cocyrus_core
open Node_ffi

let max_entries = 200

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

let get_str_list fields k =
  match List.assoc_opt k fields with
  | Some (`List xs) ->
      List.filter_map (function `String s -> Some s | _ -> None) xs
  | _ -> []

let entry_of_json = function
  | `Assoc fields ->
      let id = get_str fields "id" "" in
      if id = "" then None
      else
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
    ?after_archived ?(created_block_ids = []) ?(seen = false) () : entry =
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
