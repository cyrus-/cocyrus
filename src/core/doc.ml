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
}

type t = {
  pages : page StringMap.t;
  blocks : block StringMap.t;
  settings : settings;
  schema_version : int;
}

let default_daily_template_title = "Daily Template"
let default_backlog_title = "Long-Term Todos"

let default_settings =
  {
    daily_template_id = Id.page_id_of_title default_daily_template_title;
    backlog_page_id = Id.page_id_of_title default_backlog_title;
    auto_apply_daily_template = true;
    default_pomo_minutes = 25;
    short_break_minutes = 5;
    long_break_minutes = 15;
  }

let empty =
  {
    pages = StringMap.empty;
    blocks = StringMap.empty;
    settings = default_settings;
    schema_version = 1;
  }

let get_page doc id = StringMap.find_opt id doc.pages
let get_block doc id = StringMap.find_opt id doc.blocks

let find_page_by_title doc title =
  let needle = String.lowercase_ascii (String.trim title) in
  StringMap.fold
    (fun _ page acc ->
      match acc with
      | Some _ -> acc
      | None ->
          if String.lowercase_ascii (String.trim page.title) = needle then
            Some page
          else None)
    doc.pages None

let all_pages doc =
  StringMap.fold (fun _ p acc -> p :: acc) doc.pages []
  |> List.sort (fun a b ->
         match (a.kind, b.kind) with
         | Daily da, Daily db -> String.compare db da (* newest daily first *)
         | Daily _, _ -> 1
         | _, Daily _ -> -1
         | Template, Normal -> 1
         | Normal, Template -> -1
         | _ -> String.compare (String.lowercase_ascii a.title) (String.lowercase_ascii b.title))

let template_pages doc =
  all_pages doc |> List.filter (fun p -> p.kind = Template)

let pinned_pages doc =
  all_pages doc |> List.filter (fun p -> p.pinned && p.kind <> Template)

let daily_dates_with_content doc =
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

type parent_ref =
  | Page_root of page_id
  | Block_parent of block_id

let find_parent doc target_id =
  (* Check pages first *)
  let from_pages =
    StringMap.fold
      (fun pid page acc ->
        match acc with
        | Some _ -> acc
        | None ->
            if List.mem target_id page.children then Some (Page_root pid)
            else None)
      doc.pages None
  in
  match from_pages with
  | Some _ -> from_pages
  | None ->
      StringMap.fold
        (fun bid (block : block) acc ->
          match acc with
          | Some _ -> acc
          | None ->
              if List.mem target_id block.children then Some (Block_parent bid)
              else None)
        doc.blocks None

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

(* Visible flattened block IDs in display order (respects collapsed state & zoom root) *)
let visible_block_ids doc ~page_id ~zoom_block_id =
  let start_ids =
    match zoom_block_id with
    | Some zid -> (
        match get_block doc zid with
        | Some b -> b.children
        | None -> [])
    | None -> (
        match get_page doc page_id with
        | Some p -> p.children
        | None -> [])
  in
  let rec go visited acc = function
    | [] -> (visited, acc)
    | bid :: rest ->
        if StringSet.mem bid visited then go visited acc rest
        else
          let visited = StringSet.add bid visited in
          match get_block doc bid with
          | None -> go visited acc rest
          | Some blk ->
              let acc = bid :: acc in
              let visited, acc =
                if blk.collapsed then (visited, acc)
                else go visited acc blk.children
              in
              go visited acc rest
  in
  let _, rev_ids = go StringSet.empty [] start_ids in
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

let page_stats doc page_id =
  match get_page doc page_id with
  | None -> { todos_open = 0; todos_done = 0; pomos_done = 0; total_blocks = 0 }
  | Some page ->
      let ids = subtree_ids doc page.children in
      List.fold_left
        (fun st bid ->
          match get_block doc bid with
          | None -> st
          | Some blk ->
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
                | Some (Syntax.Done, _) -> (st.todos_open, st.todos_done + 1)
                | None -> (st.todos_open, st.todos_done)
              in
              {
                todos_open;
                todos_done;
                pomos_done = st.pomos_done + blk.pomo_done;
                total_blocks = st.total_blocks + 1;
              })
        { todos_open = 0; todos_done = 0; pomos_done = 0; total_blocks = 0 }
        ids

(* Backlinks: all blocks on OTHER pages that reference [[page.title]] or #page.title *)
type backlink = {
  source_page : page;
  block : block;
  ancestor_labels : string list;
}

let backlinks_for_page doc target_page_id =
  match get_page doc target_page_id with
  | None -> []
  | Some target_page ->
      let needle = String.lowercase_ascii (String.trim target_page.title) in
      StringMap.fold
        (fun _ blk acc ->
          let links = Syntax.extract_page_links blk.content in
          let matches =
            List.exists
              (fun l -> String.lowercase_ascii (String.trim l) = needle)
              links
          in
          if not matches then acc
          else
            match find_lineage doc blk.id with
            | Some (src_pid, ancestors) when src_pid <> target_page_id -> (
                match get_page doc src_pid with
                | Some source_page ->
                    let ancestor_labels =
                      List.filter_map
                        (fun aid ->
                          Option.map
                            (fun b -> Syntax.plain_label b.content)
                            (get_block doc aid))
                        ancestors
                    in
                    { source_page; block = blk; ancestor_labels } :: acc
                | None -> acc)
            | _ -> acc)
        doc.blocks []
      |> List.sort (fun a b ->
             String.compare b.source_page.title a.source_page.title)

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

(* Full-graph search across pages and blocks *)
type search_hit =
  | Page_hit of page
  | Block_hit of { page : page; block : block }

let contains_ci ~needle haystack =
  let n = String.lowercase_ascii needle in
  let h = String.lowercase_ascii haystack in
  let nlen = String.length n in
  let hlen = String.length h in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub h i nlen = n then true
      else loop (i + 1)
    in
    loop 0

let search doc query =
  let q = String.trim query in
  if q = "" then
    all_pages doc |> List.map (fun p -> Page_hit p)
  else
    let page_hits =
      all_pages doc
      |> List.filter (fun p -> contains_ci ~needle:q p.title)
      |> List.map (fun p -> Page_hit p)
    in
    let block_hits =
      StringMap.fold
        (fun _ blk acc ->
          if blk.content <> "" && contains_ci ~needle:q blk.content then
            match find_page_of_block doc blk.id with
            | Some pid -> (
                match get_page doc pid with
                | Some page -> Block_hit { page; block = blk } :: acc
                | None -> acc)
            | None -> acc
          else acc)
        doc.blocks []
    in
    let rec take n xs =
      if n <= 0 then []
      else match xs with [] -> [] | x :: tl -> x :: take (n - 1) tl
    in
    page_hits @ take 25 block_hits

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
