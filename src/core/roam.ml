(* Pure OCaml Roam Research JSON importer.
   Converts a standard Roam "Export All -> JSON" array into a cocyrus Doc.t:
   - Filters daily pages by optional [since_date] (e.g. >= 2026-05-01)
   - Imports non-daily wiki pages (skipping empty 0-block Roam tag stubs by default)
   - Merges case-insensitive duplicate page titles cleanly (safe on macOS APFS)
   - Maps a chosen daily-routine page -> cocyrus Daily Template (unwrapping #roam/templates)
   - Maps a chosen main todo page -> pinned Long-Term Todos right pane (unwrapping single root wrapper)
   - Preserves Roam block UIDs so ((block refs)) remain intact
   - Normalizes Roam heading fields, {{[[TODO]]}}/{{[[DONE]]}}, and {{[[POMO]]: N}} syntax
   - Auto-collapses very large nested archive subtrees so large graphs open instantaneously *)

open Doc

type config = {
  since_date : Date.t option;
  daily_template_title : string option;
  todos_page_title : string option;
  todos_target_title : string;
  auto_collapse_threshold : int;
  keep_empty_pages : bool;
}

let default_config =
  {
    since_date = None;
    daily_template_title = None;
    todos_page_title = None;
    todos_target_title = "Long-Term Todos";
    auto_collapse_threshold = 40;
    keep_empty_pages = false;
  }

type import_stats = {
  total_source_pages : int;
  imported_pages : int;
  imported_daily_pages : int;
  imported_normal_pages : int;
  imported_blocks : int;
  skipped_old_dailies : int;
  skipped_empty_pages : int;
  merged_duplicate_pages : int;
  daily_template_source : string option;
  todos_page_source : string option;
}

type raw_block = {
  uid : string;
  text : string;
  heading : int;
  create_time : float;
  edit_time : float;
  has_pomo_prop : bool;
  children : raw_block list;
}

type raw_page = {
  title : string;
  uid : string;
  create_time : float;
  children : raw_block list;
}

let is_roam_json_string (raw : string) : bool =
  let len = String.length raw in
  let i = ref 0 in
  while
    !i < len
    && (raw.[!i] = ' ' || raw.[!i] = '\n' || raw.[!i] = '\r' || raw.[!i] = '\t')
  do
    incr i
  done;
  !i < len && raw.[!i] = '['

let json_string_field fields k =
  match List.assoc_opt k fields with Some (`String s) -> s | _ -> ""

let json_int_field fields k =
  match List.assoc_opt k fields with
  | Some (`Int n) -> n
  | Some (`Float f) -> int_of_float f
  | Some (`Intlit s) -> (try int_of_string s with Failure _ -> 0)
  | _ -> 0

let json_float_field fields k default =
  match List.assoc_opt k fields with
  | Some (`Int n) -> float_of_int n
  | Some (`Float f) -> f
  | Some (`Intlit s) -> (try float_of_string s with Failure _ -> default)
  | _ -> default

let has_pomo_prop_in_fields fields =
  let check_obj = function
    | Some (`Assoc ps) ->
        List.exists
          (fun (k, _) ->
            let kl = String.lowercase_ascii k in
            kl = "pomo" || kl = ":pomo")
          ps
    | _ -> false
  in
  check_obj (List.assoc_opt "props" fields)
  || check_obj (List.assoc_opt ":block/props" fields)

let rec parse_raw_block ~default_ts = function
  | `Assoc fields ->
      let uid = json_string_field fields "uid" in
      let text = json_string_field fields "string" in
      let heading = json_int_field fields "heading" in
      let create_time = json_float_field fields "create-time" default_ts in
      let edit_time = json_float_field fields "edit-time" create_time in
      let has_pomo_prop = has_pomo_prop_in_fields fields in
      let children =
        match List.assoc_opt "children" fields with
        | Some (`List xs) -> List.filter_map (parse_raw_block ~default_ts) xs
        | _ -> []
      in
      Some { uid; text; heading; create_time; edit_time; has_pomo_prop; children }
  | _ -> None

let parse_raw_page ~default_ts = function
  | `Assoc fields ->
      let title = String.trim (json_string_field fields "title") in
      if title = "" then None
      else
        let uid = json_string_field fields "uid" in
        let create_time = json_float_field fields "create-time" default_ts in
        let children =
          match List.assoc_opt "children" fields with
          | Some (`List xs) -> List.filter_map (parse_raw_block ~default_ts) xs
          | _ -> []
        in
        Some { title; uid; create_time; children }
  | _ -> None

let starts_with ~prefix s =
  let plen = String.length prefix in
  String.length s >= plen && String.sub s 0 plen = prefix

let drop_prefix n s =
  let len = String.length s in
  if n >= len then "" else String.sub s n (len - n)

let find_substring ~needle s start =
  let slen = String.length s in
  let nlen = String.length needle in
  if nlen = 0 then Some start
  else
    let rec loop i =
      if i + nlen > slen then None
      else if String.sub s i nlen = needle then Some i
      else loop (i + 1)
    in
    loop start

(* Normalize Roam block text into clean native cocyrus syntax:
   - Apply Roam JSON heading (1..3) as "# " / "## " / "### "
   - {{[[TODO]]}} -> TODO, {{[[DONE]]}} / {{{[[DONE]]}}} -> DONE
   - {{[[POMO]]: 30}} / {{[[POMO]]}} -> {{pomo:30}} / {{pomo:25}} *)
let normalize_macros (s : string) : string =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len then ()
    else if s.[i] = '{' && i + 1 < len && s.[i + 1] = '{' then
      match find_substring ~needle:"}}" s (i + 2) with
      | Some close -> (
          let inner = String.trim (String.sub s (i + 2) (close - (i + 2))) in
          let inner_lc = String.lowercase_ascii inner in
          match Syntax.parse_pomo_inner inner with
          | Some mins ->
              Buffer.add_string buf (Printf.sprintf "{{pomo:%d}}" mins);
              loop (close + 2)
          | None ->
              if inner_lc = "[[todo]]" || inner_lc = "todo" then (
                Buffer.add_string buf "TODO";
                loop (close + 2))
              else if inner_lc = "[[done]]" || inner_lc = "done" then (
                Buffer.add_string buf "DONE";
                loop (close + 2))
              else if
                inner_lc = "{[[done]]"
                && close + 2 < len
                && s.[close + 2] = '}'
              then (
                (* Typo {{{[[DONE]]}}} observed in Roam exports *)
                Buffer.add_string buf "DONE";
                loop (close + 3))
              else (
                Buffer.add_string buf "{{";
                loop (i + 2)))
      | None ->
          Buffer.add_char buf s.[i];
          loop (i + 1)
    else (
      Buffer.add_char buf s.[i];
      loop (i + 1))
  in
  loop 0;
  Buffer.contents buf

let normalize_roam_content ~heading (raw : string) : string =
  let s = normalize_macros (String.trim raw) in
  (* Normalize Roam's "TODO  foo" double spaces after macro replacement *)
  let s =
    if starts_with ~prefix:"TODO  " s then "TODO " ^ String.trim (drop_prefix 5 s)
    else if starts_with ~prefix:"DONE  " s then "DONE " ^ String.trim (drop_prefix 5 s)
    else s
  in
  let has_md_heading =
    starts_with ~prefix:"# " s
    || starts_with ~prefix:"## " s
    || starts_with ~prefix:"### " s
  in
  if heading >= 1 && heading <= 3 && not has_md_heading then
    Syntax.heading_prefix heading ^ s
  else s

(* Detect Roam {{embed-children: ((uid))}} or {{embed: ((uid))}} *)
let extract_embed_target_uid (s : string) : string option =
  let trimmed = String.trim s in
  let lc = String.lowercase_ascii trimmed in
  if
    (starts_with ~prefix:"{{embed-children:" lc
    || starts_with ~prefix:"{{embed:" lc)
    && String.length trimmed >= 6
  then
    match find_substring ~needle:"((" trimmed 0 with
    | Some i -> (
        match find_substring ~needle:"))" trimmed (i + 2) with
        | Some j when j > i + 2 ->
            Some (String.trim (String.sub trimmed (i + 2) (j - (i + 2))))
        | _ -> None)
    | None -> None
  else None

let rec subtree_node_count (b : raw_block) : int =
  1
  + List.fold_left (fun acc c -> acc + subtree_node_count c) 0 b.children

let is_roam_template_wrapper (b : raw_block) : bool =
  contains_ci ~needle:"#roam/templates" b.text
  || contains_ci ~needle:"[[roam/templates]]" b.text

let rec page_has_roam_template (blocks : raw_block list) : bool =
  List.exists
    (fun b -> is_roam_template_wrapper b || page_has_roam_template b.children)
    blocks

(* Strip redundant embedded todos wrapper (e.g. "- tasks -> {{embed-children: ((todos_uid))}}")
   since the main todo list is already permanently pinned in cocyrus's right split pane.
   If the parent block also has other real children, keep the parent and those children! *)
let rec strip_redundant_todos_embed ~todos_uid (blocks : raw_block list) :
    raw_block list =
  match todos_uid with
  | None -> blocks
  | Some target_uid ->
      List.filter_map
        (fun b ->
          match extract_embed_target_uid b.text with
          | Some u when u = target_uid -> None
          | _ ->
              let children' =
                strip_redundant_todos_embed ~todos_uid b.children
              in
              if
                b.children <> [] && children' = []
                && List.exists
                     (fun c -> extract_embed_target_uid c.text = Some target_uid)
                     b.children
              then None
              else Some { b with children = children' })
        blocks

let has_uppercase (s : string) : bool =
  let found = ref false in
  String.iter
    (fun c -> if c >= 'A' && c <= 'Z' then found := true)
    s;
  !found

let import_yojson ?(config = default_config) ?(now = 1795950000000.0)
    (json : Yojson.Safe.t) : (Doc.t * import_stats, string) result =
  match json with
  | `List raw_items ->
      let raw_pages = List.filter_map (parse_raw_page ~default_ts:now) raw_items in
      let total_source_pages = List.length raw_pages in

      (* 1. Partition into daily vs non-daily pages *)
      let daily_pages = ref [] in
      let non_daily_pages = ref [] in
      List.iter
        (fun (rp : raw_page) ->
          match Date.of_roam_title rp.title with
          | Some d -> daily_pages := (d, rp) :: !daily_pages
          | None -> non_daily_pages := rp :: !non_daily_pages)
        raw_pages;

      let non_daily_list = List.rev !non_daily_pages in

      (* 2. Identify daily template source page *)
      let find_non_daily_ci title =
        let needle = String.lowercase_ascii (String.trim title) in
        List.find_opt
          (fun (p : raw_page) ->
            String.lowercase_ascii (String.trim p.title) = needle)
          non_daily_list
      in
      let template_src : raw_page option =
        match config.daily_template_title with
        | Some t when String.trim t <> "" -> find_non_daily_ci t
        | _ -> (
            match find_non_daily_ci "daily routine" with
            | Some p -> Some p
            | None -> (
                match find_non_daily_ci "daily template" with
                | Some p -> Some p
                | None ->
                    List.find_opt
                      (fun p -> page_has_roam_template p.children)
                      non_daily_list))
      in
      let template_src_key =
        Option.map
          (fun (p : raw_page) -> String.lowercase_ascii (String.trim p.title))
          template_src
      in

      (* 3. Identify main todos source page *)
      let todos_src : raw_page option =
        match config.todos_page_title with
        | Some t when String.trim t <> "" -> find_non_daily_ci t
        | _ -> (
            match find_non_daily_ci "long-term todos" with
            | Some p -> Some p
            | None -> (
                match find_non_daily_ci "popcorn" with
                | Some p -> Some p
                | None -> find_non_daily_ci "todos"))
      in
      let todos_src_key =
        Option.map
          (fun (p : raw_page) -> String.lowercase_ascii (String.trim p.title))
          todos_src
      in

      (* If todos page has a single root wrapper block (like popcorn -> "tasks"), record its UID and unwrap it *)
      let unwrapped_todos_uid, todos_root_blocks =
        match todos_src with
        | Some tp -> (
            match tp.children with
            | [ single ] when single.children <> [] ->
                ( (if single.uid <> "" then Some single.uid else None),
                  single.children )
            | xs -> (None, xs))
        | None -> (None, [])
      in

      let todos_display_title =
        let t = String.trim config.todos_target_title in
        if t <> "" then t
        else match todos_src with Some tp -> tp.title | None -> "Long-Term Todos"
      in

      (* 4. Block & Page builder state with collision-safe UID preservation *)
      let blocks_map : block StringMap.t ref = ref StringMap.empty in
      let used_block_ids : (string, int) Hashtbl.t = Hashtbl.create 4096 in
      let alloc_block_id raw_uid =
        let base =
          let u = String.trim raw_uid in
          if u = "" then Id.fresh () else u
        in
        match Hashtbl.find_opt used_block_ids base with
        | None ->
            Hashtbl.replace used_block_ids base 1;
            base
        | Some n ->
            let next_n = n + 1 in
            Hashtbl.replace used_block_ids base next_n;
            Printf.sprintf "%s_%d" base next_n
      in

      let rec insert_raw_block ~depth ~collapse_large (rb : raw_block) : block_id =
        let bid = alloc_block_id rb.uid in
        let child_ids =
          List.map
            (insert_raw_block ~depth:(depth + 1) ~collapse_large)
            rb.children
        in
        let content =
          match (unwrapped_todos_uid, extract_embed_target_uid rb.text) with
          | Some target_uid, Some u when u = target_uid ->
              Printf.sprintf "[[%s]]" todos_display_title
          | _ -> normalize_roam_content ~heading:rb.heading rb.text
        in
        let is_done =
          match (Syntax.parse_block_meta content).todo with
          | Some (Syntax.Done, _) -> true
          | _ -> false
        in
        let pomo_done = if rb.has_pomo_prop && is_done then 1 else 0 in
        let collapsed =
          collapse_large
          && config.auto_collapse_threshold > 0
          && depth >= 1
          && rb.children <> []
          && subtree_node_count rb >= config.auto_collapse_threshold
        in
        let blk : block =
          {
            id = bid;
            content;
            children = child_ids;
            collapsed;
            archived = false;
            archived_at = None;
            completed_at = None;
            snoozed_until = None;
            pomo_done;
            created_at = rb.create_time;
            updated_at = rb.edit_time;
            mail = None;
          }
        in
        blocks_map := StringMap.add bid blk !blocks_map;
        bid
      in

      let pages_map : page StringMap.t ref = ref StringMap.empty in
      let imported_daily_pages = ref 0 in
      let imported_normal_pages = ref 0 in
      let skipped_old_dailies = ref 0 in
      let skipped_empty_pages = ref 0 in
      let merged_duplicate_pages = ref 0 in

      (* 5. Build Daily Template (tmpl:daily) *)
      let template_blocks =
        match template_src with
        | None -> []
        | Some tp ->
            let unwrapped =
              match tp.children with
              | [ single ] when is_roam_template_wrapper single && single.children <> []
                ->
                  single.children
              | xs -> xs
            in
            strip_redundant_todos_embed ~todos_uid:unwrapped_todos_uid unwrapped
      in
      let tmpl_child_ids =
        List.map
          (insert_raw_block ~depth:0 ~collapse_large:false)
          template_blocks
      in
      let tmpl_page : page =
        {
          id = default_settings.daily_template_id;
          title = "Daily Template";
          kind = Template;
          children = tmpl_child_ids;
          pinned = false;
          created_at =
            (match template_src with Some p -> p.create_time | None -> now);
        }
      in
      pages_map := StringMap.add tmpl_page.id tmpl_page !pages_map;

      (* 6. Build pinned Long-Term Todos page (page:backlog) *)
      let todos_child_ids =
        List.map
          (insert_raw_block ~depth:0 ~collapse_large:true)
          todos_root_blocks
      in
      let todos_page : page =
        {
          id = default_settings.backlog_page_id;
          title = todos_display_title;
          kind = Normal;
          children = todos_child_ids;
          pinned = true;
          created_at =
            (match todos_src with Some p -> p.create_time | None -> now);
        }
      in
      pages_map := StringMap.add todos_page.id todos_page !pages_map;
      incr imported_normal_pages;

      (* 7. Import Daily Pages >= since_date *)
      List.iter
        (fun (d, (rp : raw_page)) ->
          let keep_date =
            match config.since_date with
            | None -> true
            | Some min_d -> Date.compare d min_d >= 0
          in
          if not keep_date then incr skipped_old_dailies
          else if (not config.keep_empty_pages) && rp.children = [] then
            incr skipped_empty_pages
          else (
            let iso = Date.to_iso d in
            let pid = Id.daily_page_id iso in
            let cleaned_children =
              strip_redundant_todos_embed ~todos_uid:unwrapped_todos_uid
                rp.children
            in
            let child_ids =
              List.map
                (insert_raw_block ~depth:0 ~collapse_large:true)
                cleaned_children
            in
            let p : page =
              {
                id = pid;
                title = Date.format_long d;
                kind = Daily iso;
                children = child_ids;
                pinned = false;
                created_at = rp.create_time;
              }
            in
            pages_map := StringMap.add pid p !pages_map;
            incr imported_daily_pages))
        (List.rev !daily_pages);

      (* 8. Import Non-Daily Pages (merging case-insensitive duplicates cleanly) *)
      let by_lc_title : (string, page_id) Hashtbl.t = Hashtbl.create 256 in
      Hashtbl.replace by_lc_title
        (String.lowercase_ascii (String.trim todos_display_title))
        todos_page.id;
      List.iter
        (fun (rp : raw_page) ->
          let key = String.lowercase_ascii (String.trim rp.title) in
          if Some key = template_src_key || Some key = todos_src_key then ()
          else if (not config.keep_empty_pages) && rp.children = [] then
            incr skipped_empty_pages
          else
            let cleaned_children =
              strip_redundant_todos_embed ~todos_uid:unwrapped_todos_uid
                rp.children
            in
            let child_ids =
              List.map
                (insert_raw_block ~depth:0 ~collapse_large:true)
                cleaned_children
            in
            match Hashtbl.find_opt by_lc_title key with
            | Some existing_pid -> (
                incr merged_duplicate_pages;
                match StringMap.find_opt existing_pid !pages_map with
                | Some ep ->
                    let better_title =
                      if (not (has_uppercase ep.title)) && has_uppercase rp.title
                      then rp.title
                      else ep.title
                    in
                    let merged =
                      {
                        ep with
                        title = better_title;
                        children = ep.children @ child_ids;
                      }
                    in
                    pages_map := StringMap.add existing_pid merged !pages_map
                | None -> ())
            | None ->
                let pid = Id.page_id_of_title rp.title in
                let pid =
                  if StringMap.mem pid !pages_map then
                    pid ^ "-" ^ Id.fresh ()
                  else pid
                in
                let p : page =
                  {
                    id = pid;
                    title = rp.title;
                    kind = Normal;
                    children = child_ids;
                    pinned = false;
                    created_at = rp.create_time;
                  }
                in
                pages_map := StringMap.add pid p !pages_map;
                Hashtbl.replace by_lc_title key pid;
                incr imported_normal_pages)
        non_daily_list;

      let settings =
        {
          default_settings with
          auto_apply_daily_template = false;
          daily_template_id = tmpl_page.id;
          backlog_page_id = todos_page.id;
        }
      in
      let doc : Doc.t =
        {
          pages = !pages_map;
          blocks = !blocks_map;
          settings;
          pomo = default_pomo_of_settings settings;
          schema_version = 1;
        }
      in
      let stats =
        {
          total_source_pages;
          imported_pages = StringMap.cardinal doc.pages;
          imported_daily_pages = !imported_daily_pages;
          imported_normal_pages = !imported_normal_pages;
          imported_blocks = StringMap.cardinal doc.blocks;
          skipped_old_dailies = !skipped_old_dailies;
          skipped_empty_pages = !skipped_empty_pages;
          merged_duplicate_pages = !merged_duplicate_pages;
          daily_template_source =
            Option.map (fun (p : raw_page) -> p.title) template_src;
          todos_page_source =
            Option.map (fun (p : raw_page) -> p.title) todos_src;
        }
      in
      Ok (doc, stats)
  | _ ->
      Error
        "Expected a top-level JSON array of Roam pages ([{ \"title\": ..., \"children\": [...] }, ...])"

let of_string ?(config = default_config) ?(now = 1795950000000.0) (raw : string) :
    (Doc.t * import_stats, string) result =
  try import_yojson ~config ~now (Yojson.Safe.from_string raw)
  with exn -> Error (Printexc.to_string exn)
