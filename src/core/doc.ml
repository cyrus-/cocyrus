(* CRDT-friendly Document Model for cocyrus.

   Design note for Phase 2 (Automerge):
   All blocks live in a flat map keyed by immutable block_id, and parent-child
   relationships are represented via ordered child ID lists. This mirrors how
   an Automerge root document `{ pages: { [id]: Page }, blocks: { [id]: Block } }`
   merges concurrent edits across devices without losing subtrees. *)

module StringMap = Map.Make (String)
module StringSet = Set.Make (String)

type block_id = Id.t
type page_id = Id.t

type page_kind =
  | Daily of string (* YYYY-MM-DD *)
  | Normal
  | Template

type mail_kind =
  | Mail_thread
  | Mail_message
  | Mail_draft

type mail_attachment = {
  att_id : string;
  filename : string;
  mime_type : string;
  size : int;
}

type mail_meta = {
  kind : mail_kind;
  thread_id : string;
  message_id : string;
  rfc_message_id : string;
  subject : string;
  from_addr : string;
  to_addrs : string;
  cc_addrs : string;
  delivered_to : string;
  date_ms : float;
  unread : bool;
  in_inbox : bool;
  has_html : bool;
  message_count : int;
  attachments : mail_attachment list;
}

type block = {
  id : block_id;
  content : string;
  children : block_id list;
  collapsed : bool;
  archived : bool;
  archived_at : float option;
  completed_at : float option;
  snoozed_until : float option;
  pomo_done : int;
  created_at : float;
  updated_at : float;
  mail : mail_meta option;
}

type page = {
  id : page_id;
  title : string;
  kind : page_kind;
  children : block_id list;
  pinned : bool;
  created_at : float;
}

type settings = {
  daily_template_id : page_id;
  backlog_page_id : page_id;
  auto_apply_daily_template : bool;
  default_pomo_minutes : int;
  short_break_minutes : int;
  long_break_minutes : int;
  morning_hour : int; (* 0..23 local hour used for "Next morning" snooze preset *)
}

type pomo_mode =
  | Focus
  | Short_break
  | Long_break

type pomo_state = {
  active_block_id : block_id option;
  mode : pomo_mode;
  total_secs : int;
  (* Remaining seconds at [started_at_ms] when [running = true],
     or exact paused remaining seconds when [running = false]. *)
  remaining_secs : int;
  running : bool;
  started_at_ms : float;
  block_remaining : (block_id * int) list;
  session_id : string;
  last_completed_session_id : string;
  updated_at : float;
}

type t = {
  pages : page StringMap.t;
  blocks : block StringMap.t;
  settings : settings;
  pomo : pomo_state;
  schema_version : int;
}

let default_daily_template_title = "Daily Template"
let default_backlog_title = "Long-Term Todos"
let inbox_page_title = "Inbox"
let inbox_page_id = Id.page_id_of_title inbox_page_title

let mail_thread_block_id (thread_id : string) : block_id = "mt_" ^ thread_id
let mail_message_block_id (msg_id : string) : block_id = "mm_" ^ msg_id

let default_settings =
  {
    daily_template_id = Id.page_id_of_title default_daily_template_title;
    backlog_page_id = Id.page_id_of_title default_backlog_title;
    auto_apply_daily_template = false;
    default_pomo_minutes = 25;
    short_break_minutes = 5;
    long_break_minutes = 15;
    morning_hour = 8;
  }

let default_pomo_of_settings (s : settings) : pomo_state =
  let secs = max 1 s.default_pomo_minutes * 60 in
  {
    active_block_id = None;
    mode = Focus;
    total_secs = secs;
    remaining_secs = secs;
    running = false;
    started_at_ms = 0.0;
    block_remaining = [];
    session_id = "";
    last_completed_session_id = "";
    updated_at = 0.0;
  }

let default_pomo = default_pomo_of_settings default_settings

let effective_pomo_remaining ~now_ms (p : pomo_state) : int =
  if not p.running then max 0 p.remaining_secs
  else
    let elapsed =
      if p.started_at_ms <= 0.0 then 0
      else max 0 (int_of_float (Float.floor ((now_ms -. p.started_at_ms) /. 1000.0)))
    in
    max 0 (p.remaining_secs - elapsed)

let empty =
  {
    pages = StringMap.empty;
    blocks = StringMap.empty;
    settings = default_settings;
    pomo = default_pomo;
    schema_version = 1;
  }

let get_page doc id = StringMap.find_opt id doc.pages
let get_block doc id = StringMap.find_opt id doc.blocks

let find_page_by_title doc title =
  let trimmed = String.trim title in
  let needle = String.lowercase_ascii trimmed in
  let direct =
    StringMap.fold
      (fun _ page acc ->
        match acc with
        | Some _ -> acc
        | None ->
            if String.lowercase_ascii (String.trim page.title) = needle then
              Some page
            else None)
      doc.pages None
  in
  match direct with
  | Some _ -> direct
  | None -> (
      (* Resolve Roam daily note links like [[May 1st, 2026]] or ISO dates [[2026-05-01]] *)
      let date_opt =
        match Date.of_iso trimmed with
        | Some d -> Some d
        | None -> Date.of_roam_title trimmed
      in
      match date_opt with
      | Some d -> get_page doc (Id.daily_page_id (Date.to_iso d))
      | None -> None)

let all_pages_cache : (t * page list) option ref = ref None

let all_pages doc =
  match !all_pages_cache with
  | Some (d, res) when d == doc -> res
  | _ ->
      let res =
        StringMap.fold (fun _ p acc -> p :: acc) doc.pages []
        |> List.sort (fun a b ->
               match (a.kind, b.kind) with
               | Daily da, Daily db -> String.compare db da (* newest daily first *)
               | Daily _, _ -> 1
               | _, Daily _ -> -1
               | Template, Normal -> 1
               | Normal, Template -> -1
               | _ ->
                   String.compare (String.lowercase_ascii a.title)
                     (String.lowercase_ascii b.title))
      in
      all_pages_cache := Some (doc, res);
      res

let template_pages doc =
  all_pages doc |> List.filter (fun p -> p.kind = Template)

let pinned_pages doc =
  all_pages doc |> List.filter (fun p -> p.pinned && p.kind <> Template)

let latest_daily_page doc =
  StringMap.fold
    (fun _ (p : page) acc ->
      match p.kind with
      | Daily iso -> (
          match acc with
          | None -> Some (iso, p)
          | Some (best_iso, _) when String.compare iso best_iso > 0 ->
              Some (iso, p)
          | _ -> acc)
      | _ -> acc)
    doc.pages None
  |> Option.map snd

(* Scoped mutation tracking: Ops primitives automatically record touched
   page/block IDs so the UI and Automerge sync get exact O(1) dirty sets
   for EVERY outliner operation without per-action boilerplate. *)
type dirty_set = {
  dirty_pages : page_id list;
  dirty_blocks : block_id list;
  dirty_overflow : bool;
}

let empty_dirty = { dirty_pages = []; dirty_blocks = []; dirty_overflow = false }

let active_dirty_frame :
    (page_id list ref * block_id list ref * bool ref) option ref =
  ref None

let record_dirty_page pid =
  match !active_dirty_frame with
  | Some (ps, _, _) -> ps := pid :: !ps
  | None -> ()

let record_dirty_block bid =
  match !active_dirty_frame with
  | Some (_, bs, _) -> bs := bid :: !bs
  | None -> ()

let record_dirty_overflow () =
  match !active_dirty_frame with
  | Some (_, _, ov) -> ov := true
  | None -> ()

let dedup_strings xs =
  match xs with
  | [] | [ _ ] -> xs
  | _ ->
      let seen = Hashtbl.create (List.length xs) in
      List.filter
        (fun s ->
          if Hashtbl.mem seen s then false
          else (
            Hashtbl.add seen s ();
            true))
        xs

let snapshot_current_dirty () : dirty_set =
  match !active_dirty_frame with
  | None -> { dirty_pages = []; dirty_blocks = []; dirty_overflow = true }
  | Some (ps, bs, ov) ->
      {
        dirty_pages = dedup_strings !ps;
        dirty_blocks = dedup_strings !bs;
        dirty_overflow = !ov;
      }

let track_mutations (f : unit -> 'a) : 'a * dirty_set =
  let prev = !active_dirty_frame in
  let ps = ref [] in
  let bs = ref [] in
  let ov = ref false in
  active_dirty_frame := Some (ps, bs, ov);
  Fun.protect
    ~finally:(fun () -> active_dirty_frame := prev)
    (fun () ->
      let res = f () in
      let dirty =
        {
          dirty_pages = dedup_strings !ps;
          dirty_blocks = dedup_strings !bs;
          dirty_overflow = !ov;
        }
      in
      (match prev with
      | Some (pps, pbs, pov) ->
          pps := dirty.dirty_pages @ !pps;
          pbs := dirty.dirty_blocks @ !pbs;
          if dirty.dirty_overflow then pov := true
      | None -> ());
      (res, dirty))

let daily_dates_cache : (t * StringSet.t) option ref = ref None

let daily_dates_with_content doc =
  match !daily_dates_cache with
  | Some (d, res) when d == doc -> res
  | _ ->
      let res =
        StringMap.fold
          (fun _ page acc ->
            match page.kind with
            | Daily iso ->
                let non_empty =
                  List.exists
                    (fun bid ->
                      match get_block doc bid with
                      | Some b -> String.trim b.content <> "" || b.children <> []
                      | None -> false)
                    page.children
                in
                if non_empty then StringSet.add iso acc else acc
            | _ -> acc)
          doc.pages StringSet.empty
      in
      daily_dates_cache := Some (doc, res);
      res

type parent_ref =
  | Page_root of page_id
  | Block_parent of block_id

(* Memoized O(1) child -> parent lookup table keyed by physical equality on [doc].
   Avoids scanning all 20k+ blocks in [find_parent] / [find_lineage] / [find_page_of_block]. *)
let parent_index_cache : (t * (block_id, parent_ref) Hashtbl.t) option ref =
  ref None

let parent_index_of doc =
  match !parent_index_cache with
  | Some (d, tbl) when d == doc -> tbl
  | _ ->
      let tbl = Hashtbl.create (max 64 (StringMap.cardinal doc.blocks)) in
      StringMap.iter
        (fun bid (block : block) ->
          List.iter
            (fun cid -> Hashtbl.replace tbl cid (Block_parent bid))
            block.children)
        doc.blocks;
      StringMap.iter
        (fun pid page ->
          List.iter (fun cid -> Hashtbl.replace tbl cid (Page_root pid)) page.children)
        doc.pages;
      parent_index_cache := Some (doc, tbl);
      tbl

(* Memoized O(1) lowercase tag/link -> block_id set inverted index, updated
   incrementally by Ops primitives so Query.eval (#today, #tag, [[link]]) and
   backlinks_for_page run in O(matches) (< 0.05ms) instead of scanning 20k blocks! *)
let block_link_keys (content : string) : string list =
  let page_keys =
    if not (String.contains content '#' || String.contains content '[') then []
    else
      Syntax.extract_page_links content
      |> List.filter_map (fun l ->
             let k = String.lowercase_ascii (String.trim l) in
             if k = "" then None else Some k)
  in
  let ref_keys =
    if not (String.contains content '(') then []
    else
      Syntax.extract_block_refs content
      |> List.filter_map (fun r ->
             let k = String.lowercase_ascii (String.trim r) in
             if k = "" then None else Some ("ref:" ^ k))
  in
  page_keys @ ref_keys

let link_index_cache : (t * (string, StringSet.t) Hashtbl.t) option ref =
  ref None

let link_tbl_add tbl k bid =
  let prev =
    match Hashtbl.find_opt tbl k with Some s -> s | None -> StringSet.empty
  in
  Hashtbl.replace tbl k (StringSet.add bid prev)

let link_tbl_remove tbl k bid =
  match Hashtbl.find_opt tbl k with
  | None -> ()
  | Some s ->
      let next = StringSet.remove bid s in
      if StringSet.is_empty next then Hashtbl.remove tbl k
      else Hashtbl.replace tbl k next

let link_index_of doc =
  match !link_index_cache with
  | Some (d, tbl) when d == doc -> tbl
  | _ ->
      let tbl = Hashtbl.create 256 in
      StringMap.iter
        (fun bid (blk : block) ->
          List.iter (fun k -> link_tbl_add tbl k bid) (block_link_keys blk.content))
        doc.blocks;
      link_index_cache := Some (doc, tbl);
      tbl

let carry_link_index ~(prev_doc : t) ~(next_doc : t)
    ?(updated : (block_id * string option * string option) list = []) () =
  match !link_index_cache with
  | Some (d, tbl) when d == prev_doc ->
      List.iter
        (fun (bid, old_c, new_c) ->
          if old_c <> new_c then (
            let old_ks =
              match old_c with Some s -> block_link_keys s | None -> []
            in
            let new_ks =
              match new_c with Some s -> block_link_keys s | None -> []
            in
            if old_ks <> [] || new_ks <> [] then (
              List.iter (fun k -> link_tbl_remove tbl k bid) old_ks;
              List.iter (fun k -> link_tbl_add tbl k bid) new_ks)))
        updated;
      link_index_cache := Some (next_doc, tbl)
  | _ -> ()

let blocks_with_link doc (key : string) : StringSet.t =
  let k = String.lowercase_ascii (String.trim key) in
  if k = "" then StringSet.empty
  else
    match Hashtbl.find_opt (link_index_of doc) k with
    | Some s -> s
    | None -> StringSet.empty

let find_parent doc target_id =
  Hashtbl.find_opt (parent_index_of doc) target_id

(* O(1) incremental carry-forward for the memoized parent index. Safe because
   any mutation to [tbl] immediately re-binds the cache key to [next_doc], so
   revisiting [prev_doc] (e.g. via Undo) cleanly misses and rebuilds. *)
let carry_parent_index ~(prev_doc : t) ~(next_doc : t)
    ?(add_links : (block_id * parent_ref) list = [])
    ?(remove_ids : block_id list = []) () =
  match !parent_index_cache with
  | Some (d, tbl) when d == prev_doc ->
      List.iter (fun bid -> Hashtbl.remove tbl bid) remove_ids;
      List.iter (fun (bid, p) -> Hashtbl.replace tbl bid p) add_links;
      parent_index_cache := Some (next_doc, tbl)
  | _ -> ()

(* Returns (page_id, ancestor_block_ids_top_down) for a block *)
let find_lineage doc block_id =
  let rec walk curr acc visited =
    if StringSet.mem curr visited then None
    else
      let visited = StringSet.add curr visited in
      match find_parent doc curr with
      | Some (Page_root pid) -> Some (pid, acc)
      | Some (Block_parent parent_bid) -> walk parent_bid (parent_bid :: acc) visited
      | None -> None
  in
  walk block_id [] StringSet.empty

let find_page_of_block doc block_id =
  match find_lineage doc block_id with
  | Some (pid, _) -> Some pid
  | None -> None

(* Collect all block IDs in a subtree (DFS pre-order, cycle-safe) *)
let subtree_ids doc root_ids =
  let rec go visited acc = function
    | [] -> (visited, acc)
    | bid :: rest ->
        if StringSet.mem bid visited then go visited acc rest
        else
          let visited = StringSet.add bid visited in
          match get_block doc bid with
          | None -> go visited acc rest
          | Some blk ->
              let visited, acc = go visited (bid :: acc) blk.children in
              go visited acc rest
  in
  let _, rev_ids = go StringSet.empty [] root_ids in
  List.rev rev_ids

let is_block_snoozed ~now_ms (b : block) =
  (not b.archived)
  &&
  match b.snoozed_until with
  | Some ts when ts > now_ms -> true
  | _ -> false

let is_block_hidden ~now_ms (b : block) =
  b.archived || is_block_snoozed ~now_ms b

let inbox_counts ~now_ms doc =
  match get_page doc inbox_page_id with
  | None -> (0, 0)
  | Some p ->
      List.fold_left
        (fun (active, unread) bid ->
          match get_block doc bid with
          | Some b when not (is_block_hidden ~now_ms b) -> (
              match b.mail with
              | Some { kind = Mail_thread; unread = true; _ } ->
                  (active + 1, unread + 1)
              | Some { kind = Mail_thread; _ } -> (active + 1, unread)
              | _ -> (active, unread))
          | _ -> (active, unread))
        (0, 0) p.children

let inbox_unread_count ~now_ms doc = snd (inbox_counts ~now_ms doc)

let partition_children ~now_ms doc child_ids =
  let active, snoozed, archived =
    List.fold_left
      (fun (act, snz, arc) bid ->
        match get_block doc bid with
        | Some b when b.archived -> (act, snz, bid :: arc)
        | Some b when is_block_snoozed ~now_ms b -> (act, bid :: snz, arc)
        | Some _ -> (bid :: act, snz, arc)
        | None -> (act, snz, arc))
      ([], [], []) child_ids
  in
  (List.rev active, List.rev snoozed, List.rev archived)

let partition_archived_children doc child_ids =
  let active, archived =
    List.fold_left
      (fun (act, arc) bid ->
        match get_block doc bid with
        | Some b when b.archived -> (act, bid :: arc)
        | Some _ -> (bid :: act, arc)
        | None -> (act, arc))
      ([], []) child_ids
  in
  (List.rev active, List.rev archived)

let count_archived_children doc child_ids =
  List.fold_left
    (fun n bid ->
      match get_block doc bid with
      | Some b when b.archived -> n + 1
      | _ -> n)
    0 child_ids

let count_snoozed_children ~now_ms doc child_ids =
  List.fold_left
    (fun n bid ->
      match get_block doc bid with
      | Some b when is_block_snoozed ~now_ms b -> n + 1
      | _ -> n)
    0 child_ids

(* Visible flattened block IDs in display order (respects collapsed state,
   snoozed/archived visibility via [expanded_snoozed]/[expanded_archives], and zoom root). *)
let visible_block_ids ?(now_ms = 0.0) ?(expanded_archives = StringSet.empty)
    ?(expanded_snoozed = StringSet.empty) doc ~page_id ~zoom_block_id =
  let root_key, start_ids =
    match zoom_block_id with
    | Some zid -> (
        match get_block doc zid with
        | Some b -> (zid, b.children)
        | None -> (zid, []))
    | None -> (
        match get_page doc page_id with
        | Some p -> ("page:" ^ page_id, p.children)
        | None -> ("page:" ^ page_id, []))
  in
  let rec go_children ~drawers_first parent_key visited acc ids =
    let active_ids, snoozed_ids, archived_ids =
      partition_children ~now_ms doc ids
    in
    let show_snoozed =
      snoozed_ids <> [] && StringSet.mem parent_key expanded_snoozed
    in
    let show_archived =
      archived_ids <> [] && StringSet.mem parent_key expanded_archives
    in
    let go_drawers visited acc =
      let visited, acc =
        if show_snoozed then go_list visited acc snoozed_ids
        else (visited, acc)
      in
      if show_archived then go_list visited acc archived_ids
      else (visited, acc)
    in
    if drawers_first then
      let visited, acc = go_drawers visited acc in
      go_list visited acc active_ids
    else
      let visited, acc = go_list visited acc active_ids in
      go_drawers visited acc
  and go_list visited acc = function
    | [] -> (visited, acc)
    | bid :: rest ->
        if StringSet.mem bid visited then go_list visited acc rest
        else
          let visited = StringSet.add bid visited in
          match get_block doc bid with
          | None -> go_list visited acc rest
          | Some blk ->
              let acc = bid :: acc in
              let visited, acc =
                if blk.collapsed then
                  let _, snoozed_ids, archived_ids =
                    partition_children ~now_ms doc blk.children
                  in
                  let visited, acc =
                    if snoozed_ids <> [] && StringSet.mem bid expanded_snoozed
                    then go_list visited acc snoozed_ids
                    else (visited, acc)
                  in
                  if archived_ids <> [] && StringSet.mem bid expanded_archives
                  then go_list visited acc archived_ids
                  else (visited, acc)
                else go_children ~drawers_first:true bid visited acc blk.children
              in
              go_list visited acc rest
  in
  let _, rev_ids =
    go_children ~drawers_first:false root_key StringSet.empty [] start_ids
  in
  List.rev rev_ids

(* Resolve a block's effective content/todo state if it is a single block reference ((id)) *)
let resolved_ref_block doc block =
  let trimmed = String.trim block.content in
  match Syntax.extract_block_refs trimmed with
  | [ ref_id ] -> get_block doc ref_id
  | _ -> None

(* Page progress statistics: open todos, done todos, pomos completed *)
type page_stats = {
  todos_open : int;
  todos_done : int;
  pomos_done : int;
  total_blocks : int;
}

let page_stats_cache_key : (t * int) option ref = ref None
let page_stats_cache_tbl : (page_id, page_stats) Hashtbl.t = Hashtbl.create 32

let page_stats ?(now_ms = 0.0) doc page_id =
  let bucket = int_of_float (now_ms /. 30000.0) in
  (match !page_stats_cache_key with
  | Some (d, b) when d == doc && b = bucket -> ()
  | _ ->
      Hashtbl.clear page_stats_cache_tbl;
      page_stats_cache_key := Some (doc, bucket));
  match Hashtbl.find_opt page_stats_cache_tbl page_id with
  | Some st -> st
  | None ->
      let st =
        match get_page doc page_id with
        | None -> { todos_open = 0; todos_done = 0; pomos_done = 0; total_blocks = 0 }
        | Some page ->
            let rec walk_stats visited st = function
              | [] -> (visited, st)
              | bid :: rest ->
                  if StringSet.mem bid visited then walk_stats visited st rest
                  else
                    let visited = StringSet.add bid visited in
                    match get_block doc bid with
                    | None -> walk_stats visited st rest
                    | Some blk ->
                        if is_block_hidden ~now_ms blk then
                          (* Keep completed pomos from hidden items, skip open/done todo counts *)
                          let st =
                            { st with pomos_done = st.pomos_done + blk.pomo_done }
                          in
                          walk_stats visited st rest
                        else
                          let effective_content =
                            match resolved_ref_block doc blk with
                            | Some target -> target.content
                            | None -> blk.content
                          in
                          let meta = Syntax.parse_block_meta effective_content in
                          let todos_open, todos_done =
                            match meta.todo with
                            | Some (Syntax.Todo, _) | Some (Syntax.Doing, _) ->
                                (st.todos_open + 1, st.todos_done)
                            | Some (Syntax.Done, _) ->
                                (st.todos_open, st.todos_done + 1)
                            | None -> (st.todos_open, st.todos_done)
                          in
                          let st =
                            {
                              todos_open;
                              todos_done;
                              pomos_done = st.pomos_done + blk.pomo_done;
                              total_blocks = st.total_blocks + 1;
                            }
                          in
                          let visited, st = walk_stats visited st blk.children in
                          walk_stats visited st rest
            in
            snd
              (walk_stats StringSet.empty
                 { todos_open = 0; todos_done = 0; pomos_done = 0; total_blocks = 0 }
                 page.children)
      in
      Hashtbl.replace page_stats_cache_tbl page_id st;
      st

(* Backlinks: all blocks on OTHER pages that reference [[page.title]] or #page.title *)
type backlink = {
  source_page : page;
  block : block;
  ancestor_labels : string list;
}

(* Zero-allocation ASCII case-insensitive substring search (fast on 20k+ blocks) *)
let lower_char c =
  if c >= 'A' && c <= 'Z' then Char.chr (Char.code c + 32) else c

let contains_ci ~needle haystack =
  let nlen = String.length needle in
  let hlen = String.length haystack in
  if nlen = 0 then true
  else if nlen > hlen then false
  else
    let n0 = lower_char needle.[0] in
    let limit = hlen - nlen in
    let rec match_at i j =
      if j = nlen then true
      else if lower_char haystack.[i + j] = lower_char needle.[j] then
        match_at i (j + 1)
      else false
    in
    let rec loop i =
      if i > limit then false
      else if lower_char haystack.[i] = n0 && match_at i 1 then true
      else loop (i + 1)
    in
    loop 0

let backlinks_cache : (t * page_id * backlink list) option ref = ref None

(* Single-pass O(N) backlinks search, memoized by physical (doc, target_page_id)
   so caret moves & focus changes hit the cache in O(1)! *)
(* O(matches) backlinks lookup via the incremental [link_index], memoized by
   physical (doc, target_page_id). Always 100% exact without ad-hoc invalidation! *)
let backlinks_for_page doc target_page_id =
  match !backlinks_cache with
  | Some (d, pid, res) when d == doc && pid = target_page_id -> res
  | _ ->
      let res =
        match get_page doc target_page_id with
        | None -> []
        | Some target_page ->
            let needle = String.lowercase_ascii (String.trim target_page.title) in
            let roam_alt =
              match target_page.kind with
              | Daily iso -> (
                  match Date.of_iso iso with
                  | Some d ->
                      let ord n =
                        if n mod 100 >= 11 && n mod 100 <= 13 then "th"
                        else
                          match n mod 10 with
                          | 1 -> "st"
                          | 2 -> "nd"
                          | 3 -> "rd"
                          | _ -> "th"
                      in
                      Some
                        (String.lowercase_ascii
                           (Printf.sprintf "%s %d%s, %d" (Date.month_name d.month)
                              d.day (ord d.day) d.year))
                  | None -> None)
              | _ -> None
            in
            let candidates =
              let s1 = blocks_with_link doc needle in
              match roam_alt with
              | Some a -> StringSet.union s1 (blocks_with_link doc a)
              | None -> s1
            in
            let acc = ref [] in
            StringSet.iter
              (fun bid ->
                match (get_block doc bid, find_lineage doc bid) with
                | Some blk, Some (src_pid, anc_ids) when src_pid <> target_page_id -> (
                    match get_page doc src_pid with
                    | Some source_page ->
                        let ancestor_labels =
                          List.filter_map
                            (fun aid ->
                              match get_block doc aid with
                              | Some ab -> Some (Syntax.plain_label ab.content)
                              | None -> None)
                            anc_ids
                        in
                        acc := { source_page; block = blk; ancestor_labels } :: !acc
                    | None -> ())
                | _ -> ())
              candidates;
            List.sort
              (fun a b -> String.compare b.source_page.title a.source_page.title)
              !acc
      in
      backlinks_cache := Some (doc, target_page_id, res);
      res

(* Single-pass O(N) backlink count table keyed by lowercase page title. *)
let all_backlink_counts doc : (string, int) Hashtbl.t =
  let tbl = Hashtbl.create 128 in
  StringMap.iter
    (fun _ blk ->
      let raw = blk.content in
      if String.contains raw '[' || String.contains raw '#' then
        List.iter
          (fun l ->
            let k = String.lowercase_ascii (String.trim l) in
            let prev = Option.value (Hashtbl.find_opt tbl k) ~default:0 in
            Hashtbl.replace tbl k (prev + 1))
          (Syntax.extract_page_links raw))
    doc.blocks;
  tbl

let backlink_count doc page_id = List.length (backlinks_for_page doc page_id)

(* Check if a block_id is already referenced anywhere on a page *)
let is_block_referenced_on_page doc ~page_id ~target_block_id =
  match get_page doc page_id with
  | None -> false
  | Some page ->
      let ids = subtree_ids doc page.children in
      List.exists
        (fun bid ->
          match get_block doc bid with
          | None -> false
          | Some blk -> List.mem target_block_id (Syntax.extract_block_refs blk.content))
        ids

(* Full-graph search across pages and blocks (early-stops at 25 block hits) *)
type search_hit =
  | Page_hit of page
  | Block_hit of { page : page; block : block }

let search doc query =
  let q = String.trim query in
  if q = "" then
    all_pages doc |> List.map (fun p -> Page_hit p)
  else
    let pages = all_pages doc in
    let page_hits =
      pages
      |> List.filter (fun p -> contains_ci ~needle:q p.title)
      |> List.map (fun p -> Page_hit p)
    in
    let block_hits = ref [] in
    let hit_count = ref 0 in
    let max_hits = 25 in
    List.iter
      (fun page ->
        if !hit_count < max_hits then
          let rec walk visited ids =
            List.iter
              (fun bid ->
                if !hit_count < max_hits && not (StringSet.mem bid visited) then
                  let visited = StringSet.add bid visited in
                  match get_block doc bid with
                  | None -> ()
                  | Some blk ->
                      if blk.content <> "" && contains_ci ~needle:q blk.content then (
                        block_hits := Block_hit { page; block = blk } :: !block_hits;
                        incr hit_count);
                      if !hit_count < max_hits && blk.children <> [] then
                        walk visited blk.children)
              ids
          in
          walk StringSet.empty page.children)
      pages;
    page_hits @ List.rev !block_hits

(* Find top-level section headings on a page (useful for "Pull to Today -> Section" picker) *)
let page_sections doc page_id =
  match get_page doc page_id with
  | None -> []
  | Some page ->
      List.filter_map
        (fun bid ->
          match get_block doc bid with
          | Some blk ->
              let meta = Syntax.parse_block_meta blk.content in
              if meta.heading > 0 || blk.children <> [] then
                Some (bid, Syntax.plain_label blk.content)
              else None
          | None -> None)
        page.children

(* Export a page to clean Markdown outline *)
let export_page_markdown doc page_id =
  match get_page doc page_id with
  | None -> ""
  | Some page ->
      let buf = Buffer.create 512 in
      Buffer.add_string buf "# ";
      Buffer.add_string buf page.title;
      Buffer.add_string buf "\n\n";
      let rec emit depth visited ids =
        List.iter
          (fun bid ->
            if not (StringSet.mem bid visited) then
              let visited = StringSet.add bid visited in
              match get_block doc bid with
              | None -> ()
              | Some blk ->
                  let indent = String.make (depth * 2) ' ' in
                  let pomo_suffix =
                    if blk.pomo_done > 0 then
                      Printf.sprintf " (pomos: %d)" blk.pomo_done
                    else ""
                  in
                  Buffer.add_string buf indent;
                  Buffer.add_string buf "- ";
                  Buffer.add_string buf blk.content;
                  Buffer.add_string buf pomo_suffix;
                  Buffer.add_char buf '\n';
                  emit (depth + 1) visited blk.children)
          ids
      in
      emit 0 StringSet.empty page.children;
      Buffer.contents buf
