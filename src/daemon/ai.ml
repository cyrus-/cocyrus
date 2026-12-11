(* In-app AI enhancements for cocyrus (powered by Gemini Interactions API via
   sync/gemini_client.mjs + local hybrid Search_index + live Doc.t). *)

open Js_of_ocaml
open Cocyrus_core
open Node_ffi

let gemini_mod () = Js.Unsafe.get Js.Unsafe.global (Js.string "CocyrusGemini")

let is_configured () : bool =
  try Js.to_bool (Js.Unsafe.meth_call (gemini_mod ()) "isConfigured" [||])
  with _ -> false

let model_name () : string =
  try Js.to_string (Js.Unsafe.meth_call (gemini_mod ()) "getModel" [||])
  with _ -> ""

let call_gemini_json ~system_instruction ~input ~(schema : Yojson.Safe.t)
    (cb : (string * Yojson.Safe.t, string) result -> unit) : unit =
  let schema_js =
    Js._JSON##parse (Js.string (Yojson.Safe.to_string schema))
  in
  let opts =
    Js.Unsafe.obj
      [|
        ("systemInstruction", Js.Unsafe.inject (Js.string system_instruction));
        ("input", Js.Unsafe.inject (Js.string input));
        ("schema", Js.Unsafe.inject schema_js);
      |]
  in
  let prom = Js.Unsafe.meth_call (gemini_mod ()) "generateJson" [| opts |] in
  ignore
    (Js.Unsafe.meth_call prom "then"
       [|
         Js.Unsafe.inject
           (Js.wrap_callback (fun res ->
                let mdl =
                  try Js.to_string (Js.Unsafe.get res (Js.string "model"))
                  with _ -> model_name ()
                in
                let txt =
                  try Js.to_string (Js.Unsafe.get res (Js.string "text"))
                  with _ -> ""
                in
                match
                  try Ok (Yojson.Safe.from_string txt)
                  with exn -> Error (Printexc.to_string exn)
                with
                | Ok j -> cb (Ok (mdl, j))
                | Error e -> cb (Error ("Failed parsing Gemini JSON: " ^ e))));
         Js.Unsafe.inject
           (Js.wrap_callback (fun err ->
                let msg =
                  try Js.to_string (Js.Unsafe.get err (Js.string "message"))
                  with _ -> "Gemini API request failed"
                in
                cb (Error msg)));
       |])

type category_info = {
  block_id : Doc.block_id;
  level : int;
  heading : string;
  path : string;
  samples : string list;
}

let take n xs =
  let rec go k acc = function
    | [] -> List.rev acc
    | _ when k <= 0 -> List.rev acc
    | x :: r -> go (k - 1) (x :: acc) r
  in
  go n [] xs

let trunc s n =
  if String.length s <= n then s else String.sub s 0 n ^ "…"

let collect_backlog_categories ~now (doc : Doc.t) (page : Doc.page) :
    category_info list =
  let acc = ref [] in
  let rec walk depth path bid =
    match Doc.get_block doc bid with
    | None -> ()
    | Some blk ->
        if blk.archived then ()
        else
          let meta = Syntax.parse_block_meta blk.content in
          let next_path =
            if meta.heading >= 1 && meta.heading <= 3 then (
              let label = String.trim (Syntax.plain_label blk.content) in
              let full_path = String.concat " › " (List.rev (label :: path)) in
              let samples =
                blk.children
                |> List.filter_map (fun cid ->
                       match Doc.get_block doc cid with
                       | Some cb
                         when (not cb.archived)
                              && not (Doc.is_block_snoozed ~now_ms:now cb) ->
                           let cm = Syntax.parse_block_meta cb.content in
                           if cm.heading > 0 then None
                           else
                             let pl = String.trim (Syntax.plain_label cb.content) in
                             if pl = "" then None else Some (trunc pl 72)
                       | _ -> None)
                |> take 5
              in
              acc :=
                {
                  block_id = blk.id;
                  level = meta.heading;
                  heading = label;
                  path = full_path;
                  samples;
                }
                :: !acc;
              label :: path)
            else path
          in
          if depth < 4 then List.iter (walk (depth + 1) next_path) blk.children
  in
  List.iter (walk 0 []) page.children;
  List.rev !acc

let category_to_json (c : category_info) : Yojson.Safe.t =
  `Assoc
    [
      ("blockId", `String c.block_id);
      ("level", `Int c.level);
      ("heading", `String c.heading);
      ("path", `String c.path);
    ]

let smart_add_schema : Yojson.Safe.t =
  `Assoc
    [
      ("type", `String "object");
      ( "properties",
        `Assoc
          [
            ( "parent_block_id",
              `Assoc
                [
                  ("type", `String "string");
                  ( "description",
                    `String
                      "Exact block_id of the best heading (or existing project parent block) in Long-Term Todos."
                  );
                ] );
            ( "content",
              `Assoc
                [
                  ("type", `String "string");
                  ( "description",
                    `String
                      "Clean cocyrus todo line starting with 'TODO '. Preserve specific details/links; include '#today' only if the user explicitly asked for today/urgent; include '{{pomo:N}}' only if requested."
                  );
                ] );
            ( "position",
              `Assoc
                [
                  ("type", `String "string");
                  ("enum", `List [ `String "bottom"; `String "top" ]);
                  ( "description",
                    `String
                      "Insert position under parent: usually 'bottom', or 'top' if urgent/today."
                  );
                ] );
            ( "reason",
              `Assoc
                [
                  ("type", `String "string");
                  ( "description",
                    `String
                      "One concise sentence explaining why this category/parent was chosen."
                  );
                ] );
            ( "alternatives",
              `Assoc
                [
                  ("type", `String "array");
                  ("items", `Assoc [ ("type", `String "string") ]);
                  ( "description",
                    `String
                      "Up to 3 runner-up category block_ids from the provided list."
                  );
                ] );
            ( "duplicate_block_id",
              `Assoc
                [
                  ("type", `String "string");
                  ( "description",
                    `String
                      "Exact block_id of an existing open item if this appears to duplicate it, otherwise empty string."
                  );
                ] );
            ( "duplicate_note",
              `Assoc
                [
                  ("type", `String "string");
                  ( "description",
                    `String
                      "Short explanation if duplicate_block_id is non-empty, otherwise empty string."
                  );
                ] );
          ] );
      ( "required",
        `List
          [
            `String "parent_block_id";
            `String "content";
            `String "position";
            `String "reason";
            `String "alternatives";
            `String "duplicate_block_id";
            `String "duplicate_note";
          ] );
    ]

let system_instruction =
  {|You are the Smart Add assistant inside cocyrus, a personal outliner and todo manager.
Your job is to file a new user-entered item into the single best place in their "Long-Term Todos" outline and format it cleanly as a cocyrus task.

Rules:
1. Choose `parent_block_id` ONLY from the exact block_ids provided in the Categories list (preferred) or in the Related Existing Items list (only if the new task is unmistakably a sub-task of an existing project item).
2. Prefer the most specific matching subcategory (H2/H3) over a broad top-level category (H1) whenever a subcategory clearly fits.
3. Format `content` starting with `TODO ` (unless the user explicitly wrote `DOING ` or `DONE `). Keep it crisp, natural, and faithful to the user's wording — don't invent details.
4. Only append `#today` if the user explicitly mentions today, tonight, ASAP, or `#today`.
5. Only append `{{pomo:N}}` if the user explicitly mentions a timer/pomodoro duration.
6. Check the Related Existing Items list: if an open item already captures essentially the same task, set `duplicate_block_id` to its exact block_id and explain briefly in `duplicate_note`; otherwise set both to "".
7. Provide 1–3 runner-up category block_ids in `alternatives` (all valid IDs from the Categories list, excluding the chosen `parent_block_id`).|}

let path_of_target_block (doc : Doc.t) (cats_tbl : (string, category_info) Hashtbl.t)
    (bid : string) : string =
  match Hashtbl.find_opt cats_tbl bid with
  | Some c -> c.path
  | None -> (
      match Doc.get_block doc bid with
      | None -> ""
      | Some b ->
          let _, _, crumb = Mcp.breadcrumb_of_block doc bid in
          let lbl = trunc (String.trim (Syntax.plain_label b.content)) 64 in
          if crumb = "" then lbl else crumb ^ " › " ^ lbl)

let preview (ctx : Mcp.ctx) ~(text : string)
    (cb : (Yojson.Safe.t, string) result -> unit) : unit =
  let raw = String.trim text in
  if raw = "" then cb (Error "Enter an item to classify")
  else if not (is_configured ()) then
    cb
      (Error
         "GEMINI_API_KEY is not set on the daemon (~/.cocyrus/daemon.env).")
  else
    let now = now_ms () in
    let doc = ctx.get_doc () in
    match Mcp.resolve_page doc "long-term-todos" with
    | None -> cb (Error "Long-Term Todos page not found")
    | Some page ->
        let categories = collect_backlog_categories ~now doc page in
        let cats_tbl = Hashtbl.create 64 in
        List.iter (fun c -> Hashtbl.replace cats_tbl c.block_id c) categories;
        Search_index.sync_now ctx.search_index ~now doc;
        Search_index.search ctx.search_index ~query:raw ~page_id:page.id
          ~todo_status:"any" ~include_archived:false ~limit:10 ~mode:"hybrid"
          (fun search_json ->
            let related_hits =
              match Mcp.assoc_opt "results" search_json with
              | Some (`List xs) -> xs
              | _ -> []
            in
            let buf = Buffer.create 4096 in
            Buffer.add_string buf
              (Printf.sprintf "Today: %s\nUser wants to add: %S\n\n"
                 (Date.to_iso (today_date ()))
                 raw);
            Buffer.add_string buf "=== Long-Term Todos Categories ===\n";
            List.iter
              (fun (c : category_info) ->
                Buffer.add_string buf
                  (Printf.sprintf "- [%s] (H%d) %s\n" c.block_id c.level c.path);
                if c.samples <> [] then
                  Buffer.add_string buf
                    (Printf.sprintf "    examples: %s\n"
                       (String.concat " | " c.samples)))
              categories;
            if related_hits <> [] then (
              Buffer.add_string buf
                "\n=== Related Existing Items in Long-Term Todos ===\n";
              List.iter
                (fun h ->
                  let bid = Mcp.get_str h "blockId" "" in
                  let crumb = Mcp.get_str h "breadcrumb" "" in
                  let content = Mcp.get_str h "content" "" in
                  let st = Mcp.get_str h "todoStatus" "" in
                  Buffer.add_string buf
                    (Printf.sprintf "- [%s] (%s%s) %s\n" bid
                       (if crumb = "" then "root" else crumb)
                       (if st = "" then "" else ", " ^ st)
                       (trunc content 120)))
                related_hits);
            call_gemini_json ~system_instruction ~input:(Buffer.contents buf)
              ~schema:smart_add_schema (function
                | Error err -> cb (Error err)
                | Ok (mdl, j) ->
                    let raw_parent = String.trim (Mcp.get_str j "parent_block_id" "") in
                    let valid_parent =
                      if raw_parent <> "" && Option.is_some (Doc.get_block doc raw_parent)
                      then raw_parent
                      else
                        match categories with
                        | c :: _ -> c.block_id
                        | [] -> ""
                    in
                    let content0 = String.trim (Mcp.get_str j "content" "") in
                    let content =
                      if content0 = "" then "TODO " ^ raw else content0
                    in
                    let position = "below_hr" in
                    let reason = String.trim (Mcp.get_str j "reason" "") in
                    let raw_alts = Mcp.get_str_list j "alternatives" in
                    let alts =
                      raw_alts
                      |> List.filter (fun id ->
                             id <> "" && id <> valid_parent
                             && Option.is_some (Doc.get_block doc id))
                      |> take 3
                      |> List.map (fun id ->
                             `Assoc
                               [
                                 ("blockId", `String id);
                                 ( "path",
                                   `String (path_of_target_block doc cats_tbl id) );
                               ])
                    in
                    let dup_id =
                      let s = String.trim (Mcp.get_str j "duplicate_block_id" "") in
                      if s <> "" && Option.is_some (Doc.get_block doc s) then Some s
                      else None
                    in
                    let dup_json =
                      match dup_id with
                      | None -> `Null
                      | Some did ->
                          let dup_content =
                            match Doc.get_block doc did with
                            | Some b -> b.content
                            | None -> ""
                          in
                          `Assoc
                            [
                              ("blockId", `String did);
                              ("content", `String dup_content);
                              ("path", `String (path_of_target_block doc cats_tbl did));
                              ("note", `String (String.trim (Mcp.get_str j "duplicate_note" "")));
                            ]
                    in
                    let parent_path =
                      if valid_parent = "" then page.title
                      else path_of_target_block doc cats_tbl valid_parent
                    in
                    cb
                      (Ok
                         (`Assoc
                           [
                             ("ok", `Bool true);
                             ("model", `String mdl);
                             ("pageId", `String page.id);
                             ("pageTitle", `String page.title);
                             ("parentBlockId", `String valid_parent);
                             ("parentPath", `String parent_path);
                             ("content", `String content);
                             ("position", `String position);
                             ("reason", `String reason);
                             ("alternatives", `List alts);
                             ("duplicate", dup_json);
                             ( "categories",
                               `List (List.map category_to_json categories) );
                           ]))))

let insert_below_last_hr (doc : Doc.t) (children : Doc.block_id list)
    (new_id : Doc.block_id) : Doc.block_id list =
  let last_hr_idx = ref (-1) in
  List.iteri
    (fun i cid ->
      match Doc.get_block doc cid with
      | Some b when (not b.archived) && Syntax.is_horizontal_rule b.content ->
          last_hr_idx := i
      | _ -> ())
    children;
  Ops.list_insert_at (!last_hr_idx + 1) new_id children

let commit (ctx : Mcp.ctx) ~(parent_block_id : string) ~(content : string)
    ~(position : string) ~(reason : string) : (Yojson.Safe.t, string) result =
  let content = String.trim content in
  if content = "" then Error "Todo content cannot be empty"
  else
    let now = now_ms () in
    let doc = ctx.get_doc () in
    let parent_res =
      let pbid = String.trim parent_block_id in
      if pbid <> "" then
        match Doc.get_block doc pbid with
        | Some _ -> Ok (Doc.Block_parent pbid)
        | None -> Error ("Target parent block not found: " ^ pbid)
      else
        match Mcp.resolve_page doc "long-term-todos" with
        | Some p -> Ok (Doc.Page_root p.id)
        | None -> Error "Long-Term Todos page not found"
    in
    match parent_res with
    | Error e -> Error e
    | Ok parent_ref ->
        let (doc3, blk), dirty =
          Doc.track_mutations (fun () ->
              let blk = Ops.make_block ~now content in
              let doc1 = Ops.put_block doc blk in
              let existing = Ops.get_children doc1 parent_ref in
              let new_children =
                match position with
                | "top" -> blk.id :: existing
                | "bottom" -> existing @ [ blk.id ]
                | _ -> insert_below_last_hr doc1 existing blk.id
              in
              let doc2 = Ops.list_replace_children doc1 parent_ref new_children in
              let doc3 =
                match parent_ref with
                | Doc.Block_parent pbid -> (
                    match Doc.get_block doc2 pbid with
                    | Some pb when pb.collapsed ->
                        Ops.put_block doc2 { pb with collapsed = false }
                    | _ -> doc2)
                | Doc.Page_root _ -> doc2
              in
              (doc3, blk))
        in
        ctx.commit_doc ~dirty ~prev:doc ~next:doc3 ();
        let pid, ptitle, crumb = Mcp.breadcrumb_of_block doc3 blk.id in
        let summary =
          if String.trim reason <> "" then String.trim reason
          else "Smart Add under " ^ (if crumb = "" then ptitle else crumb)
        in
        let entry =
          Agent_log.record ctx.agent_log ~tool:"create_blocks"
            ~action:"Smart Added todo" ~summary ~page_id:pid ~page_title:ptitle
            ~block_id:blk.id ~breadcrumb:crumb ~after_content:content
            ~created_block_ids:[ blk.id ] ~seen:true ()
        in
        Ok
          (`Assoc
            [
              ("ok", `Bool true);
              ("editId", `String entry.id);
              ("blockId", `String blk.id);
              ("pageId", `String pid);
              ("pageTitle", `String ptitle);
              ("breadcrumb", `String crumb);
              ("content", `String content);
            ])
