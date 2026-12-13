(* Pure OCaml bidirectional Markdown outline codec & tree reconciler.
   Maps cocyrus pages <-> clean human/AI-readable indented Markdown files:
     - Daily notes:  daily/YYYY-MM-DD.md
     - Templates:    templates/<Title>.md
     - Normal pages: <Title>.md
   Preserves block IDs, pomo_done counts, collapsed states, and timestamps
   across external edits by AI agents or text editors without cluttering
   the Markdown files with inline ID comments. *)

open Doc

let put_page (doc : Doc.t) (p : page) =
  { doc with pages = StringMap.add p.id p doc.pages }

type parsed_node = {
  text : string;
  children : parsed_node list;
}

let sanitize_filename title =
  let s = String.trim title in
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '/' | '\\' | ':' | '*' | '?' | '"' | '<' | '>' | '|' ->
          Buffer.add_char buf '-'
      | c when Char.code c < 32 -> ()
      | c -> Buffer.add_char buf c)
    s;
  let cleaned = String.trim (Buffer.contents buf) in
  let cleaned =
    let len = String.length cleaned in
    let i = ref 0 in
    while !i < len && cleaned.[!i] = '.' do
      incr i
    done;
    String.sub cleaned !i (len - !i)
  in
  if cleaned = "" then "Untitled" else cleaned

let page_rel_path (p : page) =
  match p.kind with
  | Daily iso -> "daily/" ^ iso ^ ".md"
  | Template -> "templates/" ^ sanitize_filename p.title ^ ".md"
  | Normal -> sanitize_filename p.title ^ ".md"

let normalize_rel_path raw =
  let s =
    String.map (fun c -> if c = '\\' then '/' else c) (String.trim raw)
  in
  let rec strip_lead s =
    if String.length s >= 2 && String.sub s 0 2 = "./" then
      strip_lead (String.sub s 2 (String.length s - 2))
    else if String.length s >= 1 && s.[0] = '/' then
      strip_lead (String.sub s 1 (String.length s - 1))
    else s
  in
  strip_lead s

let ends_with_ci ~suffix s =
  let sl = String.length s in
  let pl = String.length suffix in
  sl >= pl
  && String.lowercase_ascii (String.sub s (sl - pl) pl)
     = String.lowercase_ascii suffix

let starts_with ~prefix s =
  let sl = String.length s in
  let pl = String.length prefix in
  sl >= pl && String.sub s 0 pl = prefix

let is_reserved_root_doc stem =
  let lc = String.lowercase_ascii stem in
  lc = "readme" || lc = "agents" || lc = "claude"

let kind_and_title_of_rel_path raw =
  let rel = normalize_rel_path raw in
  if not (ends_with_ci ~suffix:".md" rel) then None
  else if String.length rel > 0 && rel.[0] = '.' then None
  else
    let without_ext = String.sub rel 0 (String.length rel - 3) in
    if starts_with ~prefix:"daily/" without_ext then
      let iso = String.sub without_ext 6 (String.length without_ext - 6) in
      if String.contains iso '/' then None
      else
        match Date.of_iso iso with
        | Some d -> Some (Daily iso, Date.format_long d)
        | None -> None
    else if starts_with ~prefix:"templates/" without_ext then
      let name = String.sub without_ext 10 (String.length without_ext - 10) in
      if name = "" || String.contains name '/' then None
      else Some (Template, name)
    else if String.contains without_ext '/' then None
    else if without_ext = "" || is_reserved_root_doc without_ext then None
    else Some (Normal, without_ext)

let export_page_md (doc : Doc.t) (p : page) : string =
  let buf = Buffer.create 512 in
  let rec emit visited depth ids =
    List.iter
      (fun bid ->
        if not (StringSet.mem bid visited) then
          let visited = StringSet.add bid visited in
          match get_block doc bid with
          | None -> ()
          | Some blk ->
              let indent = String.make (depth * 2) ' ' in
              let lines = String.split_on_char '\n' blk.content in
              (match lines with
              | [] ->
                  Buffer.add_string buf indent;
                  Buffer.add_string buf "-\n"
              | first :: rest ->
                  Buffer.add_string buf indent;
                  if first = "" then Buffer.add_string buf "-\n"
                  else (
                    Buffer.add_string buf "- ";
                    Buffer.add_string buf first;
                    Buffer.add_char buf '\n');
                  List.iter
                    (fun l ->
                      Buffer.add_string buf indent;
                      Buffer.add_string buf "  ";
                      Buffer.add_string buf l;
                      Buffer.add_char buf '\n')
                    rest);
              emit visited (depth + 1) blk.children)
      ids
  in
  emit StringSet.empty 0 p.children;
  Buffer.contents buf

let export_all_pages (doc : Doc.t) : (string * string) list =
  Doc.all_pages doc |> List.map (fun p -> (page_rel_path p, export_page_md doc p))

(* Parse an indented Markdown outline into a tree of [parsed_node]. *)
type mut_node = {
  m_indent : int;
  mutable m_text : string;
  mutable m_rev_children : mut_node list;
}

let strip_cr s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

let measure_indent line =
  let len = String.length line in
  let rec loop i cols =
    if i >= len then (i, cols)
    else
      match line.[i] with
      | ' ' -> loop (i + 1) (cols + 1)
      | '\t' -> loop (i + 1) (cols + 2)
      | _ -> (i, cols)
  in
  loop 0 0

let parse_bullet rest =
  let len = String.length rest in
  if len = 0 then None
  else if (rest.[0] = '-' || rest.[0] = '*' || rest.[0] = '+') && len = 1 then
    Some ""
  else if
    (rest.[0] = '-' || rest.[0] = '*' || rest.[0] = '+')
    && (rest.[1] = ' ' || rest.[1] = '\t')
  then Some (String.sub rest 2 (len - 2))
  else if
    (* UTF-8 bullet "• " = \xe2\x80\xa2 *)
    len >= 4 && rest.[0] = '\xe2' && rest.[1] = '\x80' && rest.[2] = '\xa2'
    && (rest.[3] = ' ' || rest.[3] = '\t')
  then Some (String.sub rest 4 (len - 4))
  else None

let parse_outline_lines (lines : string list) : parsed_node list =
  let roots : mut_node list ref = ref [] in
  let stack : mut_node list ref = ref [] in
  let push_node indent text =
    let node = { m_indent = indent; m_text = text; m_rev_children = [] } in
    while
      match !stack with
      | top :: _ when top.m_indent >= indent -> true
      | _ -> false
    do
      stack := List.tl !stack
    done;
    (match !stack with
    | parent :: _ -> parent.m_rev_children <- node :: parent.m_rev_children
    | [] -> roots := node :: !roots);
    stack := node :: !stack
  in
  List.iter
    (fun line ->
      let idx, cols = measure_indent line in
      let rest = String.sub line idx (String.length line - idx) in
      let trimmed = String.trim rest in
      if trimmed = "" then ()
      else if starts_with ~prefix:"<!--" trimmed && ends_with_ci ~suffix:"-->" trimmed
      then ()
      else
        match parse_bullet rest with
        | Some txt -> push_node cols txt
        | None -> (
            match !stack with
            | top :: _ when cols > top.m_indent ->
                (* Indented continuation line of a multi-line block *)
                let cont =
                  let extra = max 0 (cols - top.m_indent - 2) in
                  String.make extra ' ' ^ rest
                in
                top.m_text <-
                  if top.m_text = "" then cont else top.m_text ^ "\n" ^ cont
            | _ -> push_node cols rest))
    lines;
  let rec freeze n =
    {
      text = n.m_text;
      children = List.rev_map freeze n.m_rev_children;
    }
  in
  List.rev_map freeze !roots

let parse_outline_md (raw : string) : parsed_node list =
  let lines = String.split_on_char '\n' raw |> List.map strip_cr in
  (* Skip optional YAML frontmatter delimited by --- *)
  let lines =
    match lines with
    | first :: rest when String.trim first = "---" ->
        let rec drop_fm = function
          | [] -> []
          | l :: tl -> if String.trim l = "---" then tl else drop_fm tl
        in
        drop_fm rest
    | _ -> lines
  in
  parse_outline_lines lines

(* Detect whether clipboard plain text represents a structured outline (either
   bulleted lines like cocyrus's own cut/copy export, or multi-line text) and
   parse it into nested [parsed_node]s. Returns [None] for ordinary single-line
   inline text or fenced code blocks so normal inline paste stays untouched. *)
let parse_pasted_outline (raw : string) : (parsed_node list * bool) option =
  let lines = String.split_on_char '\n' raw |> List.map strip_cr in
  let non_empty = List.filter (fun l -> String.trim l <> "") lines in
  match non_empty with
  | [] -> None
  | first :: rest ->
      let trimmed_first = String.trim first in
      if starts_with ~prefix:"```" trimmed_first then None
      else
        let idx, _ = measure_indent first in
        let first_rest = String.sub first idx (String.length first - idx) in
        let is_bulleted = Option.is_some (parse_bullet first_rest) in
        if (not is_bulleted) && rest = [] then None
        else
          let nodes = parse_outline_lines lines in
          match nodes with
          | [] -> None
          | _ -> Some (nodes, is_bulleted)

(* Similarity score for preserving block IDs when an agent edits a line in place *)
let normalize_for_match s =
  let meta = Syntax.parse_block_meta s in
  let no_today = Syntax.remove_tag ~tag:"today" meta.body in
  let clean, _ = Syntax.strip_pomo_tokens no_today in
  String.lowercase_ascii (String.trim clean)

let words_of_string s =
  let len = String.length s in
  let buf = Buffer.create 16 in
  let acc = ref [] in
  let flush () =
    if Buffer.length buf > 0 then (
      acc := Buffer.contents buf :: !acc;
      Buffer.clear buf)
  in
  for i = 0 to len - 1 do
    let c = Char.lowercase_ascii s.[i] in
    if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then
      Buffer.add_char buf c
    else flush ()
  done;
  flush ();
  !acc

let text_similarity a b =
  let na = normalize_for_match a in
  let nb = normalize_for_match b in
  if na = nb && na <> "" then 1.0
  else
    let wa = words_of_string na in
    let wb = words_of_string nb in
    match (wa, wb) with
    | [], [] -> 0.0
    | [], _ | _, [] -> 0.0
    | _ ->
        let set_b =
          List.fold_left (fun s w -> StringSet.add w s) StringSet.empty wb
        in
        let shared =
          List.fold_left
            (fun n w -> if StringSet.mem w set_b then n + 1 else n)
            0 wa
        in
        let total = max (List.length wa) (List.length wb) in
        float_of_int shared /. float_of_int total

let find_page_for_rel_path (doc : Doc.t) rel_path =
  let rel = normalize_rel_path rel_path in
  let by_path =
    StringMap.fold
      (fun _ p acc ->
        match acc with
        | Some _ -> acc
        | None ->
            if String.lowercase_ascii (page_rel_path p) = String.lowercase_ascii rel
            then Some p
            else None)
      doc.pages None
  in
  match by_path with
  | Some _ as hit -> hit
  | None -> (
      match kind_and_title_of_rel_path rel with
      | Some (Daily iso, _) -> get_page doc (Id.daily_page_id iso)
      | Some (_, title) -> find_page_by_title doc title
      | None -> None)

(* Reconcile a Markdown file edited on disk back into [doc], preserving block IDs,
   pomo_done counts, collapsed flags, and timestamps for matched/edited lines. *)
let reconcile_page_md ~now (doc : Doc.t) ~(rel_path : string) ~(md : string) :
    Doc.t =
  match kind_and_title_of_rel_path rel_path with
  | None -> doc
  | Some (inferred_kind, inferred_title) ->
      let page, doc =
        match find_page_for_rel_path doc rel_path with
        | Some p -> (p, doc)
        | None ->
            let pid =
              match inferred_kind with
              | Daily iso -> Id.daily_page_id iso
              | Normal | Template -> Id.page_id_of_title inferred_title
            in
            let fresh_page =
              {
                id = pid;
                title = inferred_title;
                kind = inferred_kind;
                children = [];
                pinned = false;
                created_at = now;
              }
            in
            (fresh_page, put_page doc fresh_page)
      in
      let parsed =
        match parse_outline_md md with
        | [] -> [ { text = ""; children = [] } ]
        | xs -> xs
      in
      let old_page_ids = subtree_ids doc page.children in
      let old_page_set =
        List.fold_left (fun s id -> StringSet.add id s) StringSet.empty old_page_ids
      in
      let used = ref StringSet.empty in
      let updated_blocks = ref doc.blocks in

      let take_unused_exact_from pool text =
        List.find_opt
          (fun bid ->
            (not (StringSet.mem bid !used))
            &&
            match get_block doc bid with
            | Some b -> b.content = text
            | None -> false)
          pool
      in

      let take_unused_norm_from pool text =
        let nt = normalize_for_match text in
        if nt = "" then None
        else
          List.find_opt
            (fun bid ->
              (not (StringSet.mem bid !used))
              &&
              match get_block doc bid with
              | Some b -> normalize_for_match b.content = nt
              | None -> false)
            pool
      in

      let take_unused_similar_from pool text ~idx =
        (* First prefer same-index sibling if reasonably similar or non-exact edit *)
        let at_idx =
          match List.nth_opt pool idx with
          | Some bid when not (StringSet.mem bid !used) -> (
              match get_block doc bid with
              | Some b when text_similarity b.content text >= 0.34 -> Some bid
              | _ -> None)
          | _ -> None
        in
        match at_idx with
        | Some _ as hit -> hit
        | None ->
            let best = ref None in
            let best_score = ref 0.45 in
            List.iter
              (fun bid ->
                if not (StringSet.mem bid !used) then
                  match get_block doc bid with
                  | Some b ->
                      let sc = text_similarity b.content text in
                      if sc > !best_score then (
                        best_score := sc;
                        best := Some bid)
                  | None -> ())
              pool;
            !best
      in

      let rec reconcile_level old_siblings (nodes : parsed_node list) =
        (* Pass 1: reserve exact matches in this sibling group first so edits/inserts
           cannot steal an unchanged sibling's ID. *)
        let n = List.length nodes in
        let assigned : block_id option array = Array.make n None in
        List.iteri
          (fun i node ->
            match take_unused_exact_from old_siblings node.text with
            | Some bid ->
                used := StringSet.add bid !used;
                assigned.(i) <- Some bid
            | None -> ())
          nodes;
        (* Pass 2: normalized match in same sibling group (e.g. TODO -> DONE or #today added!) *)
        List.iteri
          (fun i node ->
            if Option.is_none assigned.(i) then
              match take_unused_norm_from old_siblings node.text with
              | Some bid ->
                  used := StringSet.add bid !used;
                  assigned.(i) <- Some bid
              | None -> ())
          nodes;
        (* Pass 3: high-similarity edited block in same sibling group *)
        List.iteri
          (fun i node ->
            if Option.is_none assigned.(i) then
              match take_unused_similar_from old_siblings node.text ~idx:i with
              | Some bid ->
                  used := StringSet.add bid !used;
                  assigned.(i) <- Some bid
              | None -> ())
          nodes;
        (* Pass 4: exact or normalized match anywhere on this page (moved item!) *)
        List.iteri
          (fun i node ->
            if Option.is_none assigned.(i) then
              match take_unused_exact_from old_page_ids node.text with
              | Some bid ->
                  used := StringSet.add bid !used;
                  assigned.(i) <- Some bid
              | None -> (
                  match take_unused_norm_from old_page_ids node.text with
                  | Some bid ->
                      used := StringSet.add bid !used;
                      assigned.(i) <- Some bid
                  | None -> ()))
          nodes;
        (* Build/update blocks recursively *)
        List.mapi
          (fun i node ->
            let old_blk_opt =
              match assigned.(i) with
              | Some bid -> get_block doc bid
              | None -> None
            in
            let old_child_pool =
              match old_blk_opt with Some b -> b.children | None -> []
            in
            let new_children = reconcile_level old_child_pool node.children in
            let blk =
              let is_done s =
                match (Syntax.parse_block_meta s).todo with
                | Some (Syntax.Done, _) -> true
                | _ -> false
              in
              match old_blk_opt with
              | Some ob ->
                  let changed =
                    ob.content <> node.text || ob.children <> new_children
                  in
                  let completed_at =
                    match (is_done ob.content, is_done node.text) with
                    | false, true -> Some now
                    | true, false -> None
                    | _ -> ob.completed_at
                  in
                  {
                    ob with
                    content = node.text;
                    children = new_children;
                    completed_at;
                    updated_at = (if changed then now else ob.updated_at);
                  }
              | None ->
                  let bid = Id.fresh () in
                  used := StringSet.add bid !used;
                  {
                    id = bid;
                    content = node.text;
                    children = new_children;
                    collapsed = false;
                    archived = false;
                    archived_at = None;
                    completed_at = (if is_done node.text then Some now else None);
                    snoozed_until = None;
                    pomo_done = 0;
                    created_at = now;
                    updated_at = now;
                    mail = None;
                  }
            in
            updated_blocks := StringMap.add blk.id blk !updated_blocks;
            blk.id)
          nodes
      in

      let new_root_ids = reconcile_level page.children parsed in
      let updated_page = { page with children = new_root_ids } in
      (* GC deleted blocks from this page (never touching blocks owned by other pages) *)
      let other_page_ids =
        StringMap.fold
          (fun pid (p : page) acc ->
            if pid = page.id then acc
            else
              List.fold_left
                (fun s bid -> StringSet.add bid s)
                acc (subtree_ids doc p.children))
          doc.pages StringSet.empty
      in
      let final_blocks =
        StringSet.fold
          (fun bid acc ->
            if StringSet.mem bid !used || StringSet.mem bid other_page_ids then
              acc
            else StringMap.remove bid acc)
          old_page_set !updated_blocks
      in
      let doc = { doc with blocks = final_blocks } in
      put_page doc updated_page

(* ---------- Rich Markdown document import & export (#4) ---------- *)

type table_mode =
  | Table_markdown
  | Table_list

type export_format =
  | Export_document
  | Export_outline

let parse_atx_heading (trimmed : string) : (int * string) option =
  let len = String.length trimmed in
  let i = ref 0 in
  while !i < len && !i < 6 && trimmed.[!i] = '#' do
    incr i
  done;
  if !i >= 1 && !i < len && (trimmed.[!i] = ' ' || trimmed.[!i] = '\t') then
    let text = String.trim (String.sub trimmed (!i + 1) (len - !i - 1)) in
    if text = "" then None
    else Some (!i, String.make !i '#' ^ " " ^ text)
  else None

let parse_fence_open (trimmed : string) : (char * int) option =
  let len = String.length trimmed in
  if len >= 3 && (trimmed.[0] = '`' || trimmed.[0] = '~') then (
    let ch = trimmed.[0] in
    let i = ref 0 in
    while !i < len && trimmed.[!i] = ch do
      incr i
    done;
    if !i >= 3 then
      (* Backtick info strings cannot contain backticks per CommonMark *)
      let rest = String.sub trimmed !i (len - !i) in
      if ch = '`' && String.contains rest '`' then None
      else Some (ch, !i)
    else None)
  else None

let is_fence_close (ch : char) (min_len : int) (trimmed : string) : bool =
  let len = String.length trimmed in
  if len < min_len then false
  else
    let i = ref 0 in
    while !i < len && trimmed.[!i] = ch do
      incr i
    done;
    !i >= min_len && String.trim (String.sub trimmed !i (len - !i)) = ""

let is_hr_line (trimmed : string) : bool =
  let no_sp =
    let buf = Buffer.create (String.length trimmed) in
    String.iter (fun c -> if c <> ' ' && c <> '\t' then Buffer.add_char buf c) trimmed;
    Buffer.contents buf
  in
  let len = String.length no_sp in
  len >= 3
  && (no_sp.[0] = '-' || no_sp.[0] = '*' || no_sp.[0] = '_')
  &&
  let c0 = no_sp.[0] in
  let ok = ref true in
  for i = 1 to len - 1 do
    if no_sp.[i] <> c0 then ok := false
  done;
  !ok

let split_table_cells (line : string) : string list =
  let s = String.trim line in
  let s =
    if String.length s > 0 && s.[0] = '|' then
      String.sub s 1 (String.length s - 1)
    else s
  in
  let s =
    let len = String.length s in
    if len > 0 && s.[len - 1] = '|' then String.sub s 0 (len - 1) else s
  in
  String.split_on_char '|' s |> List.map String.trim

let is_table_sep_line (line : string) : bool =
  if not (String.contains line '|') then false
  else
    let cells = split_table_cells line in
    cells <> []
    && List.for_all
         (fun c ->
           let s = String.trim c in
           let len = String.length s in
           if len < 2 then false
           else
             let start_i = if s.[0] = ':' then 1 else 0 in
             let end_i = if s.[len - 1] = ':' then len - 1 else len in
             if end_i - start_i < 2 then false
             else
               let ok = ref true in
               for i = start_i to end_i - 1 do
                 if s.[i] <> '-' then ok := false
               done;
               !ok)
         cells

let normalize_checkbox_item (txt : string) : string =
  let len = String.length txt in
  if len >= 4 && txt.[0] = '[' && txt.[2] = ']' && (txt.[3] = ' ' || txt.[3] = '\t')
  then
    let rest = String.trim (String.sub txt 4 (len - 4)) in
    match txt.[1] with
    | ' ' -> "TODO " ^ rest
    | 'x' | 'X' -> "DONE " ^ rest
    | '-' | '/' -> "DOING " ^ rest
    | _ -> txt
  else txt

let parse_ordered_item (rest : string) : string option =
  let len = String.length rest in
  let i = ref 0 in
  while !i < len && rest.[!i] >= '0' && rest.[!i] <= '9' do
    incr i
  done;
  if !i >= 1 && !i + 1 < len
     && (rest.[!i] = '.' || rest.[!i] = ')')
     && (rest.[!i + 1] = ' ' || rest.[!i + 1] = '\t')
  then
    let body = String.sub rest (!i + 2) (len - !i - 2) in
    Some (normalize_checkbox_item body)
  else None

let parse_list_item (rest : string) : string option =
  match parse_bullet rest with
  | Some txt -> Some (normalize_checkbox_item txt)
  | None -> parse_ordered_item rest

let has_task_prefix (s : string) : bool =
  starts_with ~prefix:"TODO " s
  || starts_with ~prefix:"DOING " s
  || starts_with ~prefix:"DONE " s

let parse_document_md ?(table_mode = Table_markdown) (raw : string) :
    parsed_node list =
  let lines = String.split_on_char '\n' raw |> List.map strip_cr in
  let lines =
    match lines with
    | first :: rest when String.trim first = "---" ->
        let rec drop_fm = function
          | [] -> []
          | l :: tl -> if String.trim l = "---" then tl else drop_fm tl
        in
        drop_fm rest
    | _ -> lines
  in
  let arr = Array.of_list lines in
  let nlines = Array.length arr in
  let roots : mut_node list ref = ref [] in
  let heading_stack : (int * mut_node) list ref = ref [] in
  let list_stack : (int * mut_node) list ref = ref [] in
  let para_buf : string list ref = ref [] in

  let attach_to_container (node : mut_node) =
    match !heading_stack with
    | (_, h) :: _ -> h.m_rev_children <- node :: h.m_rev_children
    | [] -> roots := node :: !roots
  in

  let flush_para () =
    match !para_buf with
    | [] -> ()
    | rev_ls ->
        let text = String.concat "\n" (List.rev rev_ls) in
        para_buf := [];
        if String.trim text <> "" then (
          let node = { m_indent = 0; m_text = text; m_rev_children = [] } in
          attach_to_container node)
  in

  let i = ref 0 in
  while !i < nlines do
    let line = arr.(!i) in
    let idx, cols = measure_indent line in
    let rest = String.sub line idx (String.length line - idx) in
    let trimmed = String.trim rest in
    if trimmed = "" then (
      flush_para ();
      incr i)
    else if starts_with ~prefix:"<!--" trimmed && ends_with_ci ~suffix:"-->" trimmed
    then incr i
    else
      match parse_fence_open trimmed with
      | Some (fch, flen) ->
          flush_para ();
          let code_lines = ref [ rest ] in
          incr i;
          let closed = ref false in
          while !i < nlines && not !closed do
            let cl = arr.(!i) in
            (* Strip up to opening fence's indent so nested code preserves inner indentation *)
            let cidx, ccols = measure_indent cl in
            let stripped =
              if ccols >= cols then
                let rec drop_cols p rem =
                  if rem <= 0 || p >= String.length cl then p
                  else if cl.[p] = ' ' then drop_cols (p + 1) (rem - 1)
                  else if cl.[p] = '\t' then drop_cols (p + 1) (rem - 2)
                  else p
                in
                let cut = drop_cols 0 cols in
                String.sub cl cut (String.length cl - cut)
              else String.sub cl cidx (String.length cl - cidx)
            in
            code_lines := stripped :: !code_lines;
            if is_fence_close fch flen (String.trim stripped) then
              closed := true;
            incr i
          done;
          if not !closed then
            code_lines := String.make flen fch :: !code_lines;
          let block_txt = String.concat "\n" (List.rev !code_lines) in
          let node = { m_indent = cols; m_text = block_txt; m_rev_children = [] } in
          (match !list_stack with
          | (lcol, lnode) :: _ when cols > lcol ->
              lnode.m_rev_children <- node :: lnode.m_rev_children
          | _ ->
              list_stack := [];
              attach_to_container node)
      | None -> (
          match parse_atx_heading trimmed with
          | Some (lvl, heading_txt) ->
              flush_para ();
              list_stack := [];
              while
                match !heading_stack with
                | (top_lvl, _) :: _ when top_lvl >= lvl -> true
                | _ -> false
              do
                heading_stack := List.tl !heading_stack
              done;
              let node =
                { m_indent = 0; m_text = heading_txt; m_rev_children = [] }
              in
              attach_to_container node;
              heading_stack := (lvl, node) :: !heading_stack;
              incr i
          | None ->
              if is_hr_line trimmed then (
                flush_para ();
                list_stack := [];
                let node = { m_indent = 0; m_text = "---"; m_rev_children = [] } in
                attach_to_container node;
                incr i)
              else if
                String.contains trimmed '|'
                && !i + 1 < nlines
                && is_table_sep_line arr.(!i + 1)
              then (
                flush_para ();
                let header_line = trimmed in
                let sep_line = String.trim arr.(!i + 1) in
                let rows = ref [] in
                i := !i + 2;
                while
                  !i < nlines
                  &&
                  let rl = String.trim arr.(!i) in
                  rl <> "" && String.contains rl '|'
                do
                  rows := String.trim arr.(!i) :: !rows;
                  incr i
                done;
                let data_rows = List.rev !rows in
                let attach_table_node node =
                  match !list_stack with
                  | (lcol, lnode) :: _ when cols > lcol ->
                      lnode.m_rev_children <- node :: lnode.m_rev_children
                  | _ ->
                      list_stack := [];
                      attach_to_container node
                in
                match table_mode with
                | Table_markdown ->
                    let txt =
                      String.concat "\n" (header_line :: sep_line :: data_rows)
                    in
                    attach_table_node
                      { m_indent = cols; m_text = txt; m_rev_children = [] }
                | Table_list ->
                    let headers = split_table_cells header_line in
                    List.iter
                      (fun rline ->
                        let cells = split_table_cells rline in
                        match cells with
                        | [] -> ()
                        | first_cell :: rest_cells ->
                            let children =
                              List.mapi
                                (fun idx cell ->
                                  let h =
                                    match List.nth_opt headers (idx + 1) with
                                    | Some name when name <> "" -> name
                                    | _ -> Printf.sprintf "Col %d" (idx + 2)
                                  in
                                  {
                                    m_indent = cols + 2;
                                    m_text = Printf.sprintf "**%s**: %s" h cell;
                                    m_rev_children = [];
                                  })
                                rest_cells
                            in
                            let title_txt =
                              match headers with
                              | h0 :: _ when h0 <> "" && rest_cells = [] ->
                                  Printf.sprintf "**%s**: %s" h0 first_cell
                              | _ -> first_cell
                            in
                            attach_table_node
                              {
                                m_indent = cols;
                                m_text = title_txt;
                                m_rev_children = List.rev children;
                              })
                      data_rows)
              else
                match parse_list_item rest with
                | Some item_txt ->
                    flush_para ();
                    while
                      match !list_stack with
                      | (lcol, _) :: _ when lcol >= cols -> true
                      | _ -> false
                    do
                      list_stack := List.tl !list_stack
                    done;
                    let node =
                      { m_indent = cols; m_text = item_txt; m_rev_children = [] }
                    in
                    (match !list_stack with
                    | (_, parent) :: _ ->
                        parent.m_rev_children <- node :: parent.m_rev_children
                    | [] -> attach_to_container node);
                    list_stack := (cols, node) :: !list_stack;
                    incr i
                | None -> (
                    match !list_stack with
                    | (lcol, lnode) :: _ when cols > lcol ->
                        lnode.m_text <-
                          if lnode.m_text = "" then rest
                          else lnode.m_text ^ "\n" ^ rest;
                        incr i
                    | _ ->
                        list_stack := [];
                        if has_task_prefix trimmed then (
                          flush_para ();
                          let node =
                            {
                              m_indent = 0;
                              m_text = trimmed;
                              m_rev_children = [];
                            }
                          in
                          attach_to_container node;
                          incr i)
                        else (
                          para_buf := trimmed :: !para_buf;
                          incr i)))
  done;
  flush_para ();
  let rec freeze n =
    {
      text = n.m_text;
      children = List.rev_map freeze n.m_rev_children;
    }
  in
  List.rev_map freeze !roots

let is_fenced_code_block (s : string) : bool =
  match String.split_on_char '\n' (String.trim s) with
  | first :: _ -> Option.is_some (parse_fence_open (String.trim first))
  | [] -> false

let is_pipe_table_block (s : string) : bool =
  match String.split_on_char '\n' (String.trim s) with
  | l1 :: l2 :: _ -> String.contains l1 '|' && is_table_sep_line l2
  | _ -> false

let export_subtree_md ~(format : export_format) ~(include_archived : bool)
    ~(max_depth : int) (doc : Doc.t) (root_ids : block_id list) : string =
  let buf = Buffer.create 1024 in
  match format with
  | Export_outline ->
      let rec emit visited depth ids =
        if depth > max_depth then ()
        else
          List.iter
            (fun bid ->
              if not (StringSet.mem bid visited) then
                let visited = StringSet.add bid visited in
                match get_block doc bid with
                | None -> ()
                | Some blk ->
                    if blk.archived && not include_archived then ()
                    else (
                      let indent = String.make (depth * 2) ' ' in
                      let lines = String.split_on_char '\n' blk.content in
                      (match lines with
                      | [] ->
                          Buffer.add_string buf indent;
                          Buffer.add_string buf "-\n"
                      | first :: rest ->
                          Buffer.add_string buf indent;
                          if first = "" then Buffer.add_string buf "-\n"
                          else (
                            Buffer.add_string buf "- ";
                            Buffer.add_string buf first;
                            Buffer.add_char buf '\n');
                          List.iter
                            (fun l ->
                              Buffer.add_string buf indent;
                              Buffer.add_string buf "  ";
                              Buffer.add_string buf l;
                              Buffer.add_char buf '\n')
                            rest);
                      emit visited (depth + 1) blk.children))
            ids
      in
      emit StringSet.empty 0 root_ids;
      Buffer.contents buf
  | Export_document ->
      let ensure_blank_line () =
        let len = Buffer.length buf in
        if len > 0 then
          let last = Buffer.nth buf (len - 1) in
          if last <> '\n' then Buffer.add_string buf "\n\n"
          else if len >= 2 && Buffer.nth buf (len - 2) <> '\n' then
            Buffer.add_char buf '\n'
      in
      let visible_kids ids =
        List.filter
          (fun cid ->
            match get_block doc cid with
            | Some b -> include_archived || not b.archived
            | None -> false)
          ids
      in
      let rec emit_list visited depth list_depth ids =
        if depth > max_depth then ()
        else
          List.iter
            (fun bid ->
              if not (StringSet.mem bid visited) then
                let visited = StringSet.add bid visited in
                match get_block doc bid with
                | None -> ()
                | Some blk ->
                    if blk.archived && not include_archived then ()
                    else
                      let content = String.trim blk.content in
                      let kids = visible_kids blk.children in
                      if content = "" && kids = [] then ()
                      else
                        let indent = String.make (list_depth * 2) ' ' in
                        let lines = String.split_on_char '\n' blk.content in
                        if
                          list_depth > 0
                          && (is_fenced_code_block content
                             || is_pipe_table_block content)
                        then
                          List.iter
                            (fun l ->
                              if l = "" then Buffer.add_char buf '\n'
                              else (
                                Buffer.add_string buf indent;
                                Buffer.add_string buf l;
                                Buffer.add_char buf '\n'))
                            lines
                        else
                          (match lines with
                          | [] -> ()
                          | first :: rest ->
                              Buffer.add_string buf indent;
                              Buffer.add_string buf "- ";
                              Buffer.add_string buf first;
                              Buffer.add_char buf '\n';
                              List.iter
                                (fun l ->
                                  Buffer.add_string buf indent;
                                  Buffer.add_string buf "  ";
                                  Buffer.add_string buf l;
                                  Buffer.add_char buf '\n')
                                rest);
                        if depth < max_depth && kids <> [] then
                          emit_list visited (depth + 1) (list_depth + 1) kids)
            ids
      in
      let rec emit_doc visited depth ids =
        if depth > max_depth then ()
        else
          List.iter
            (fun bid ->
              if not (StringSet.mem bid visited) then
                let visited_next = StringSet.add bid visited in
                match get_block doc bid with
                | None -> ()
                | Some blk ->
                    if blk.archived && not include_archived then ()
                    else
                      let trimmed = String.trim blk.content in
                      let kids = visible_kids blk.children in
                      if trimmed = "" && kids = [] then ()
                      else if Option.is_some (parse_atx_heading trimmed) then (
                        ensure_blank_line ();
                        Buffer.add_string buf trimmed;
                        Buffer.add_string buf "\n\n";
                        if depth < max_depth && kids <> [] then
                          emit_doc visited_next (depth + 1) kids)
                      else if
                        is_fenced_code_block trimmed
                        || is_pipe_table_block trimmed
                        || is_hr_line trimmed
                      then (
                        ensure_blank_line ();
                        Buffer.add_string buf blk.content;
                        Buffer.add_string buf "\n\n";
                        if depth < max_depth && kids <> [] then
                          emit_list visited_next (depth + 1) 0 kids)
                      else if kids = [] && not (has_task_prefix trimmed) then (
                        ensure_blank_line ();
                        Buffer.add_string buf blk.content;
                        Buffer.add_string buf "\n\n")
                      else (
                        emit_list visited depth 0 [ bid ];
                        ensure_blank_line ()))
            ids
      in
      emit_doc StringSet.empty 0 root_ids;
      String.trim (Buffer.contents buf) ^ "\n"
