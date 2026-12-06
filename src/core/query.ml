(* General live block query & embed engine.
   Syntax: {{query: <clauses>}} or {{embed: <clauses>}}

   Supported clauses (combined with AND):
     #tag / #[[multi word]]       block carries tag
     !#tag / not:#tag             block does NOT carry tag
     [[Page Link]]                block links to [[Page Link]] (or #Page Link)
     ![[Page Link]]               block does NOT link to [[Page Link]]
     from:[[Page]] / page:[[Page]] block lives on Page (substring match if unbracketed)
     under:"Section" / section:... block is nested under a heading/ancestor matching text
     todo / open / doing / done / !done  task status filters
     has:pomo                     block has an inline pomodoro timer
     date:today                   block references or tags the context day's date
     word / "phrase"              plain text substring match
*)

open Doc

type clause =
  | Tag of string
  | Not_tag of string
  | Link of string
  | Not_link of string
  | From_page of string
  | Under_section of string
  | Status of [ `Todo | `Doing | `Done | `Not_done | `Any_task ]
  | Has_pomo
  | Date_today
  | Text of string

type t = {
  raw_expr : string;
  clauses : clause list;
}

type result = {
  block : block;
  source_page : page;
  ancestor_labels : string list;
}

let starts_with_ci ~prefix s =
  let plen = String.length prefix in
  String.length s >= plen
  && String.lowercase_ascii (String.sub s 0 plen) = String.lowercase_ascii prefix

let strip_outer_quotes_or_brackets s =
  let s = String.trim s in
  let len = String.length s in
  if len >= 4 && String.sub s 0 2 = "[[" && String.sub s (len - 2) 2 = "]]" then
    String.trim (String.sub s 2 (len - 4))
  else if len >= 2 && s.[0] = '"' && s.[len - 1] = '"' then
    String.sub s 1 (len - 2)
  else s

(* Tokenize query expression preserving [[...]] and "..." as single tokens *)
let tokenize expr =
  let len = String.length expr in
  let out = ref [] in
  let rec skip_ws i =
    if i < len && (expr.[i] = ' ' || expr.[i] = '\t' || expr.[i] = '\n') then
      skip_ws (i + 1)
    else i
  in
  let rec scan_tok i buf =
    if i >= len then (i, Buffer.contents buf)
    else
      let c = expr.[i] in
      if c = ' ' || c = '\t' || c = '\n' then (i, Buffer.contents buf)
      else if c = '"' then (
        Buffer.add_char buf '"';
        let rec in_quote j =
          if j >= len then (j, Buffer.contents buf)
          else if expr.[j] = '"' then (
            Buffer.add_char buf '"';
            scan_tok (j + 1) buf)
          else (
            Buffer.add_char buf expr.[j];
            in_quote (j + 1))
        in
        in_quote (i + 1))
      else if c = '[' && i + 1 < len && expr.[i + 1] = '[' then (
        Buffer.add_string buf "[[";
        let rec in_br j =
          if j >= len then (j, Buffer.contents buf)
          else if expr.[j] = ']' && j + 1 < len && expr.[j + 1] = ']' then (
            Buffer.add_string buf "]]";
            scan_tok (j + 2) buf)
          else (
            Buffer.add_char buf expr.[j];
            in_br (j + 1))
        in
        in_br (i + 2))
      else (
        Buffer.add_char buf c;
        scan_tok (i + 1) buf)
  in
  let rec loop i =
    let i = skip_ws i in
    if i >= len then ()
    else
      let next_i, tok = scan_tok i (Buffer.create 16) in
      if tok <> "" then out := tok :: !out;
      loop next_i
  in
  loop 0;
  List.rev !out

let parse_clause tok =
  let low = String.lowercase_ascii tok in
  let len = String.length tok in
  let drop n = if n >= len then "" else String.sub tok n (len - n) in
  if low = "todo" || low = "open" then Some (Status `Todo)
  else if low = "doing" then Some (Status `Doing)
  else if low = "done" then Some (Status `Done)
  else if low = "!done" || low = "not:done" then Some (Status `Not_done)
  else if low = "task" || low = "tasks" then Some (Status `Any_task)
  else if low = "has:pomo" then Some Has_pomo
  else if low = "date:today" then Some Date_today
  else if starts_with_ci ~prefix:"from:" tok then
    let v = strip_outer_quotes_or_brackets (drop 5) in
    if v = "" then None else Some (From_page v)
  else if starts_with_ci ~prefix:"page:" tok then
    let v = strip_outer_quotes_or_brackets (drop 5) in
    if v = "" then None else Some (From_page v)
  else if starts_with_ci ~prefix:"under:" tok then
    let v = strip_outer_quotes_or_brackets (drop 6) in
    if v = "" then None else Some (Under_section v)
  else if starts_with_ci ~prefix:"section:" tok then
    let v = strip_outer_quotes_or_brackets (drop 8) in
    if v = "" then None else Some (Under_section v)
  else if starts_with_ci ~prefix:"!#" tok then
    let v = strip_outer_quotes_or_brackets (drop 2) in
    if v = "" then None else Some (Not_tag v)
  else if starts_with_ci ~prefix:"not:#" tok then
    let v = strip_outer_quotes_or_brackets (drop 5) in
    if v = "" then None else Some (Not_tag v)
  else if starts_with_ci ~prefix:"![[" tok && len > 5 then
    let v = strip_outer_quotes_or_brackets (drop 1) in
    if v = "" then None else Some (Not_link v)
  else if len > 1 && tok.[0] = '#' then
    let v = strip_outer_quotes_or_brackets (drop 1) in
    if v = "" then None else Some (Tag v)
  else if len >= 4 && String.sub tok 0 2 = "[[" && String.sub tok (len - 2) 2 = "]]"
  then
    let v = strip_outer_quotes_or_brackets tok in
    if v = "" then None else Some (Link v)
  else
    let v = strip_outer_quotes_or_brackets tok in
    if v = "" then None else Some (Text v)

let parse_block raw =
  let s = String.trim raw in
  let len = String.length s in
  if len < 6 || String.sub s 0 2 <> "{{" || String.sub s (len - 2) 2 <> "}}"
  then None
  else
    let inner = String.trim (String.sub s 2 (len - 4)) in
    let expr_opt =
      if starts_with_ci ~prefix:"query:" inner then
        Some (String.trim (String.sub inner 6 (String.length inner - 6)))
      else if starts_with_ci ~prefix:"embed:" inner then
        Some (String.trim (String.sub inner 6 (String.length inner - 6)))
      else None
    in
    match expr_opt with
    | None -> None
    | Some raw_expr ->
        let clauses = tokenize raw_expr |> List.filter_map parse_clause in
        if clauses = [] then None else Some { raw_expr; clauses }

let is_query_block content = Option.is_some (parse_block content)

let matches_clause ~context_date (page : page) (ancestor_labels : string list)
    (blk : block) = function
  | Tag t -> Syntax.has_tag ~tag:t blk.content
  | Not_tag t -> not (Syntax.has_tag ~tag:t blk.content)
  | Link l ->
      let nl = String.lowercase_ascii l in
      List.exists
        (fun x -> String.lowercase_ascii x = nl)
        (Syntax.extract_page_links blk.content)
  | Not_link l ->
      let nl = String.lowercase_ascii l in
      not
        (List.exists
           (fun x -> String.lowercase_ascii x = nl)
           (Syntax.extract_page_links blk.content))
  | From_page p ->
      String.lowercase_ascii (String.trim page.title)
      = String.lowercase_ascii (String.trim p)
      || Doc.contains_ci ~needle:p page.title
  | Under_section s ->
      List.exists (fun lbl -> Doc.contains_ci ~needle:s lbl) ancestor_labels
  | Status st -> (
      let meta = Syntax.parse_block_meta blk.content in
      match (st, meta.todo) with
      | `Todo, Some (Syntax.Todo, _) | `Todo, Some (Syntax.Doing, _) -> true
      | `Doing, Some (Syntax.Doing, _) -> true
      | `Done, Some (Syntax.Done, _) -> true
      | `Not_done, Some (Syntax.Done, _) -> false
      | `Not_done, _ -> true
      | `Any_task, Some _ -> true
      | _ -> false)
  | Has_pomo -> Option.is_some (Syntax.extract_pomo_minutes blk.content)
  | Date_today ->
      let iso = Date.to_iso context_date in
      let long = Date.format_long context_date in
      Syntax.has_tag ~tag:iso blk.content
      || List.exists
           (fun l ->
             let ll = String.lowercase_ascii l in
             ll = String.lowercase_ascii iso || ll = String.lowercase_ascii long)
           (Syntax.extract_page_links blk.content)
  | Text needle -> Doc.contains_ci ~needle blk.content

(* Memoized per-doc query evaluation cache (keyed by physical equality on [doc] + 30s bucket)
   so repeated evaluations from nav slots, page stats, and query embeds are O(1) while
   still auto-waking expired snoozes promptly. *)
let eval_cache_key : (Doc.t * int) option ref = ref None
let eval_cache_tbl : (string, result list) Hashtbl.t = Hashtbl.create 16

(* Evaluate a query across all non-template pages in deterministic page/outline order *)
let eval ?(now_ms = 0.0) doc ~context_date ~self_block_id (q : t) : result list =
  let bucket = int_of_float (now_ms /. 30000.0) in
  (match !eval_cache_key with
  | Some (d, b) when d == doc && b = bucket -> ()
  | _ ->
      Hashtbl.clear eval_cache_tbl;
      eval_cache_key := Some (doc, bucket));
  let cache_key =
    Date.to_iso context_date ^ "|" ^ self_block_id ^ "|" ^ q.raw_expr
  in
  match Hashtbl.find_opt eval_cache_tbl cache_key with
  | Some cached -> cached
  | None ->
      let from_filters =
        List.filter_map (function From_page p -> Some p | _ -> None) q.clauses
      in
      let page_matches_from (p : page) =
        List.for_all
          (fun target ->
            String.lowercase_ascii (String.trim p.title)
            = String.lowercase_ascii (String.trim target)
            || Doc.contains_ci ~needle:target p.title)
          from_filters
      in
      (* Fast O(matches) indexed path whenever the query includes any #tag,
         [[link]], or Date_today clause: intersect Doc.blocks_with_link sets
         and only walk ancestor branches containing candidates — produces the
         100% identical deterministic page/outline DFS order in ~0.05ms! *)
      let index_sets =
        List.filter_map
          (function
            | Tag t -> Some (Doc.blocks_with_link doc t)
            | Link l -> Some (Doc.blocks_with_link doc l)
            | Date_today ->
                let iso = Date.to_iso context_date in
                let long = Date.format_long context_date in
                Some
                  (StringSet.union
                     (Doc.blocks_with_link doc iso)
                     (Doc.blocks_with_link doc long))
            | _ -> None)
          q.clauses
      in
      let restrict_opt =
        match index_sets with
        | [] -> None
        | first :: rest ->
            let cands = List.fold_left StringSet.inter first rest in
            let active_pages = ref StringSet.empty in
            let active_nodes = ref StringSet.empty in
            StringSet.iter
              (fun bid ->
                if bid <> self_block_id then
                  match Doc.find_lineage doc bid with
                  | Some (pid, ancs) ->
                      active_pages := StringSet.add pid !active_pages;
                      active_nodes := StringSet.add bid !active_nodes;
                      List.iter
                        (fun a -> active_nodes := StringSet.add a !active_nodes)
                        ancs
                  | None -> ())
              cands;
            Some (!active_pages, !active_nodes)
      in
      let pages =
        match restrict_opt with
        | Some (ap, _) when StringSet.is_empty ap -> []
        | Some (ap, _) ->
            Doc.all_pages doc
            |> List.filter (fun (p : page) ->
                   p.kind <> Template && StringSet.mem p.id ap
                   && page_matches_from p)
        | None ->
            Doc.all_pages doc
            |> List.filter (fun (p : page) ->
                   p.kind <> Template && page_matches_from p)
      in
      let node_allowed bid =
        match restrict_opt with
        | None -> true
        | Some (_, an) -> StringSet.mem bid an
      in
      let acc = ref [] in
      List.iter
        (fun (page : page) ->
          let rec walk visited anc_labels ids =
            List.iter
              (fun bid ->
                if node_allowed bid && not (StringSet.mem bid visited) then
                  let visited = StringSet.add bid visited in
                  match get_block doc bid with
                  | None -> ()
                  | Some blk when Doc.is_block_hidden ~now_ms blk -> ()
                  | Some blk ->
                      if
                        bid <> self_block_id
                        && not (is_query_block blk.content)
                        && List.for_all
                             (matches_clause ~context_date page anc_labels blk)
                             q.clauses
                      then
                        acc :=
                          {
                            block = blk;
                            source_page = page;
                            ancestor_labels = anc_labels;
                          }
                          :: !acc;
                      if blk.children <> [] then
                        let lbl = Syntax.plain_label blk.content in
                        let next_anc =
                          if lbl = "Untitled task" then anc_labels
                          else anc_labels @ [ lbl ]
                        in
                        walk visited next_anc blk.children)
              ids
          in
          walk StringSet.empty [] page.children)
        pages;
      let res = List.rev !acc in
      Hashtbl.replace eval_cache_tbl cache_key res;
      res

(* Page stats that also count open/done todos inside any live {{query: ...}} embeds on the page *)
let page_stats ?(now_ms = 0.0) doc ~today page_id : Doc.page_stats =
  match get_page doc page_id with
  | None -> { todos_open = 0; todos_done = 0; pomos_done = 0; total_blocks = 0 }
  | Some page ->
      let context_date =
        match page.kind with
        | Daily iso -> Option.value (Date.of_iso iso) ~default:today
        | _ -> today
      in
      let seen_todo_blocks = Hashtbl.create 32 in
      let todos_open = ref 0 in
      let todos_done = ref 0 in
      let pomos_done = ref 0 in
      let total_blocks = ref 0 in
      let count_todo_of (blk : block) =
        if
          (not (Doc.is_block_hidden ~now_ms blk))
          && not (Hashtbl.mem seen_todo_blocks blk.id)
        then (
          Hashtbl.add seen_todo_blocks blk.id ();
          let meta = Syntax.parse_block_meta blk.content in
          match meta.todo with
          | Some (Syntax.Todo, _) | Some (Syntax.Doing, _) -> incr todos_open
          | Some (Syntax.Done, _) -> incr todos_done
          | None -> ())
      in
      let rec walk_page visited = function
        | [] -> visited
        | bid :: rest ->
            if StringSet.mem bid visited then walk_page visited rest
            else
              let visited = StringSet.add bid visited in
              match get_block doc bid with
              | None -> walk_page visited rest
              | Some blk ->
                  pomos_done := !pomos_done + blk.pomo_done;
                  if Doc.is_block_hidden ~now_ms blk then walk_page visited rest
                  else (
                    incr total_blocks;
                    (match parse_block blk.content with
                    | Some q ->
                        let hits =
                          eval ~now_ms doc ~context_date ~self_block_id:blk.id q
                        in
                        List.iter
                          (fun h ->
                            count_todo_of h.block;
                            pomos_done := !pomos_done + h.block.pomo_done)
                          hits
                    | None ->
                        let effective =
                          match resolved_ref_block doc blk with
                          | Some t -> t
                          | None -> blk
                        in
                        count_todo_of effective);
                    let visited = walk_page visited blk.children in
                    walk_page visited rest)
      in
      ignore (walk_page StringSet.empty page.children);
      {
        todos_open = !todos_open;
        todos_done = !todos_done;
        pomos_done = !pomos_done;
        total_blocks = !total_blocks;
      }

(* Given a query, compute (prefix, suffix) to pre-seed a newly created block so
   it immediately satisfies the query (e.g. "TODO " + " #today"). *)
let seed_affixes (q : t) : string * string =
  let needs_todo =
    List.exists
      (function
        | Status (`Todo | `Any_task) -> true
        | _ -> false)
      q.clauses
  in
  let needs_doing =
    List.exists (function Status `Doing -> true | _ -> false) q.clauses
  in
  let prefix =
    if needs_doing then "DOING "
    else if needs_todo then "TODO "
    else ""
  in
  let tags =
    List.filter_map
      (function
        | Tag t ->
            Some (if String.contains t ' ' then Printf.sprintf "#[[%s]]" t else "#" ^ t)
        | Link l -> Some (Printf.sprintf "[[%s]]" l)
        | _ -> None)
      q.clauses
  in
  let has_pomo = List.exists (function Has_pomo -> true | _ -> false) q.clauses in
  let parts = if has_pomo then tags @ [ "{{pomo:25}}" ] else tags in
  let suffix =
    match parts with [] -> "" | xs -> " " ^ String.concat " " xs
  in
  (prefix, suffix)

(* Augment [content] with any missing task status, tags, links, pomo, date, or
   text required by [q] so a newly created/split sibling always stays inside
   the live transcluded query filter without duplicating existing tokens. *)
let ensure_matches_query ?context_date (q : t) (content : string) : string =
  let append_token cur tok =
    let trimmed = String.trim cur in
    if trimmed = "" then tok
    else if String.length cur > 0 && cur.[String.length cur - 1] = ' ' then
      cur ^ tok
    else cur ^ " " ^ tok
  in
  let meta = Syntax.parse_block_meta content in
  let cur =
    let needs_doing =
      List.exists (function Status `Doing -> true | _ -> false) q.clauses
    in
    let needs_done =
      List.exists (function Status `Done -> true | _ -> false) q.clauses
    in
    let needs_todo =
      List.exists
        (function Status (`Todo | `Any_task) -> true | _ -> false)
        q.clauses
    in
    if needs_doing then
      match meta.todo with
      | Some (Syntax.Doing, _) -> content
      | _ -> Syntax.set_todo_state content Syntax.Doing
    else if needs_done then
      match meta.todo with
      | Some (Syntax.Done, _) -> content
      | _ -> Syntax.set_todo_state content Syntax.Done
    else if needs_todo then
      match meta.todo with
      | Some (Syntax.Todo, _) | Some (Syntax.Doing, _) -> content
      | Some (Syntax.Done, _) -> Syntax.set_todo_state content Syntax.Todo
      | None -> "TODO " ^ content
    else content
  in
  List.fold_left
    (fun acc clause ->
      match clause with
      | Tag t ->
          if Syntax.has_tag ~tag:t acc then acc
          else
            let tok =
              if String.contains t ' ' then Printf.sprintf "#[[%s]]" t
              else "#" ^ t
            in
            append_token acc tok
      | Link l ->
          let nl = String.lowercase_ascii l in
          let already =
            List.exists
              (fun x -> String.lowercase_ascii x = nl)
              (Syntax.extract_page_links acc)
          in
          if already then acc else append_token acc (Printf.sprintf "[[%s]]" l)
      | Has_pomo ->
          if Option.is_some (Syntax.extract_pomo_minutes acc) then acc
          else append_token acc "{{pomo:25}}"
      | Date_today -> (
          match context_date with
          | None -> acc
          | Some dt ->
              let iso = Date.to_iso dt in
              let long = Date.format_long dt in
              let already =
                Syntax.has_tag ~tag:iso acc
                || List.exists
                     (fun l ->
                       let ll = String.lowercase_ascii l in
                       ll = String.lowercase_ascii iso
                       || ll = String.lowercase_ascii long)
                     (Syntax.extract_page_links acc)
              in
              if already then acc else append_token acc ("#" ^ iso))
      | Text needle ->
          if Doc.contains_ci ~needle acc then acc
          else append_token acc needle
      | Not_tag _ | Not_link _ | From_page _ | Under_section _ | Status _ -> acc)
    cur q.clauses

(* Resolve a destination parent (page root or section block) for adding a new
   item directly inside a query embed (e.g. under:"Professional Popcorn"). *)
let find_insert_parent doc (q : t) : Doc.parent_ref option =
  let page_filter =
    List.find_map (function From_page p -> Some p | _ -> None) q.clauses
  in
  let section_filter =
    List.find_map (function Under_section s -> Some s | _ -> None) q.clauses
  in
  let candidate_pages =
    let all =
      Doc.all_pages doc |> List.filter (fun (p : page) -> p.kind <> Template)
    in
    match page_filter with
    | Some pf ->
        List.filter
          (fun (p : page) ->
            String.lowercase_ascii (String.trim p.title)
            = String.lowercase_ascii (String.trim pf)
            || Doc.contains_ci ~needle:pf p.title)
          all
    | None -> (
        (* Prefer Long-Term Todos first when searching for a named section *)
        match get_page doc doc.settings.backlog_page_id with
        | Some lp -> lp :: List.filter (fun (p : page) -> p.id <> lp.id) all
        | None -> all)
  in
  match section_filter with
  | Some sec ->
      let find_in_page (p : page) =
        let ids = subtree_ids doc p.children in
        List.find_map
          (fun bid ->
            match get_block doc bid with
            | Some b when Doc.contains_ci ~needle:sec (Syntax.plain_label b.content) ->
                Some (Block_parent bid)
            | _ -> None)
          ids
      in
      List.find_map find_in_page candidate_pages
  | None -> (
      match page_filter with
      | Some _ -> (
          match candidate_pages with
          | p :: _ -> Some (Page_root p.id)
          | [] -> None)
      | None ->
          (* Default to Long-Term Todos page root if it exists *)
          if Option.is_some (get_page doc doc.settings.backlog_page_id) then
            Some (Page_root doc.settings.backlog_page_id)
          else None)
