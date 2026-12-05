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
(* O(1) incremental cache carry-forward for backlinks & daily_dates_with_content
   after any tracked Ops mutation, avoiding 20k-block rescans on routine edits. *)
let reconcile_caches ~(prev_doc : t) ~(next_doc : t) ~(dirty : dirty_set) : unit =
  if prev_doc == next_doc || dirty.dirty_overflow then ()
  else (
    (* 1. Carry daily_dates_cache forward when no daily page changed emptiness *)
    (match !daily_dates_cache with
    | Some (d, res) when d == prev_doc ->
        let check_daily_page pid acc =
          match (get_page prev_doc pid, get_page next_doc pid) with
          | _, Some ({ kind = Daily iso; children; _ }) ->
              let non_empty =
                List.exists
                  (fun bid ->
                    match get_block next_doc bid with
                    | Some b -> String.trim b.content <> "" || b.children <> []
                    | None -> false)
                  children
              in
              if non_empty then StringSet.add iso acc else StringSet.remove iso acc
          | Some ({ kind = Daily iso; _ }), None -> StringSet.remove iso acc
          | _ -> acc
        in
        let next_res =
          List.fold_left (fun acc pid -> check_daily_page pid acc) res dirty.dirty_pages
        in
        let block_emptiness_flipped =
          List.exists
            (fun bid ->
              let is_empty = function
                | None -> true
                | Some b -> String.trim b.content = "" && b.children = []
              in
              is_empty (get_block prev_doc bid) <> is_empty (get_block next_doc bid))
            dirty.dirty_blocks
        in
        if not block_emptiness_flipped then
          daily_dates_cache := Some (next_doc, next_res)
    | _ -> ());
    (* 2. Carry backlinks_cache forward when no dirty block added/removed/changed
          a [[link]] or #tag or altered a page title *)
    match !backlinks_cache with
    | Some (d, pid, res) when d == prev_doc ->
        let page_title_changed =
          List.exists
            (fun dpid ->
              match (get_page prev_doc dpid, get_page next_doc dpid) with
              | Some p1, Some p2 -> p1.title <> p2.title
              | _ -> true)
            dirty.dirty_pages
        in
        let has_link_char s = String.contains s '[' || String.contains s '#' in
        let link_changed =
          page_title_changed
          || List.exists
               (fun bid ->
                 match (get_block prev_doc bid, get_block next_doc bid) with
                 | Some pb, Some nb ->
                     if has_link_char pb.content || has_link_char nb.content then
                       pb.content <> nb.content || pb.children != nb.children
                     else false
                 | Some pb, None -> has_link_char pb.content
                 | None, Some nb -> has_link_char nb.content
                 | None, None -> false)
               dirty.dirty_blocks
        in
        if not link_changed then backlinks_cache := Some (next_doc, pid, res)
    | _ -> ())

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
            let acc = ref [] in
            StringMap.iter
              (fun src_pid source_page ->
                if src_pid <> target_page_id then
                  let rec walk visited anc_labels ids =
                    List.iter
                      (fun bid ->
                        if not (StringSet.mem bid visited) then
                          let visited = StringSet.add bid visited in
                          match get_block doc bid with
                          | None -> ()
                          | Some blk ->
                              let raw = blk.content in
                              let maybe =
                                (String.contains raw '[' || String.contains raw '#')
                                && (contains_ci ~needle raw
                                   ||
                                   match roam_alt with
                                   | Some a -> contains_ci ~needle:a raw
                                   | None -> false)
                              in
                              if maybe then (
                                let links = Syntax.extract_page_links raw in
                                let matches =
                                  List.exists
                                    (fun l ->
                                      let ll = String.lowercase_ascii (String.trim l) in
                                      ll = needle
                                      ||
                                      match roam_alt with
                                      | Some a -> ll = a
                                      | None -> false)
                                    links
                                in
                                if matches then
                                  acc :=
                                    {
                                      source_page;
                                      block = blk;
                                      ancestor_labels = List.rev anc_labels;
                                    }
                                    :: !acc);
                              if blk.children <> [] then
                                let next_anc = Syntax.plain_label raw :: anc_labels in
                                walk visited next_anc blk.children)
                      ids
                  in
                  walk StringSet.empty [] source_page.children)
              doc.pages;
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
