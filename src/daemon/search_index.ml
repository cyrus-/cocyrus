(* OCaml bridge to the local hybrid search & vector index (sync/search_engine.mjs).
   Walks Doc.t to extract contextualized block records (page title + ancestor
   breadcrumb + content), incrementally syncs to SQLite FTS5 + off-thread ONNX
   embeddings, and exposes async hybrid search to both MCP and HTTP endpoints. *)

open Js_of_ocaml
open Cocyrus_core
open Node_ffi

type t = {
  engine : Js.Unsafe.any;
  mutable sync_timer : Js.Unsafe.any option;
  mutable last_synced_doc : Doc.t option;
}

let page_kind_str = function
  | Doc.Daily _ -> "daily"
  | Doc.Normal -> "normal"
  | Doc.Template -> "template"

let todo_status_str content =
  match (Syntax.parse_block_meta content).todo with
  | Some (Syntax.Todo, _) -> "TODO"
  | Some (Syntax.Doing, _) -> "DOING"
  | Some (Syntax.Done, _) -> "DONE"
  | None -> ""

let is_directive_only content =
  let trimmed = String.trim content in
  trimmed = ""
  || Syntax.is_toc_block trimmed
  || Query.is_query_block trimmed

let build_items ~now (doc : Doc.t) : Js.Unsafe.any =
  let arr = new%js Js.array_empty in
  let seen = Hashtbl.create (Doc.StringMap.cardinal doc.blocks) in
  let rec walk_block ~(page : Doc.page) ~page_kind ~ancestors ~in_archived
      ~in_snoozed bid =
    if Hashtbl.mem seen bid then ()
    else
      match Doc.get_block doc bid with
      | None -> ()
      | Some blk ->
          Hashtbl.add seen bid ();
          let archived = in_archived || blk.archived in
          let snoozed = in_snoozed || Doc.is_block_snoozed ~now_ms:now blk in
          let breadcrumb = String.concat " > " (List.rev ancestors) in
          let plain = String.trim (Syntax.plain_label blk.content) in
          let embed_text =
            if is_directive_only blk.content || plain = "" then ""
            else if breadcrumb = "" then page.title ^ ": " ^ plain
            else page.title ^ " > " ^ breadcrumb ^ ": " ^ plain
          in
          let hash_input =
            page.title ^ "\000" ^ breadcrumb ^ "\000" ^ blk.content
          in
          let content_hash = Digest.to_hex (Digest.string hash_input) in
          let obj =
            Js.Unsafe.obj
              [|
                ("blockId", Js.Unsafe.inject (Js.string blk.id));
                ("pageId", Js.Unsafe.inject (Js.string page.id));
                ("pageTitle", Js.Unsafe.inject (Js.string page.title));
                ("pageKind", Js.Unsafe.inject (Js.string page_kind));
                ("breadcrumb", Js.Unsafe.inject (Js.string breadcrumb));
                ("content", Js.Unsafe.inject (Js.string blk.content));
                ("embedText", Js.Unsafe.inject (Js.string embed_text));
                ("contentHash", Js.Unsafe.inject (Js.string content_hash));
                ( "todoStatus",
                  Js.Unsafe.inject (Js.string (todo_status_str blk.content)) );
                ("archived", Js.Unsafe.inject (Js.bool archived));
                ("snoozed", Js.Unsafe.inject (Js.bool snoozed));
                ("createdAt", Js.Unsafe.inject (Js.number_of_float blk.created_at));
                ("updatedAt", Js.Unsafe.inject (Js.number_of_float blk.updated_at));
              |]
          in
          ignore (arr##push obj);
          let next_ancestors =
            if plain = "" || is_directive_only blk.content then ancestors
            else
              let label =
                if String.length plain > 90 then String.sub plain 0 90
                else plain
              in
              label :: ancestors
          in
          List.iter
            (walk_block ~page ~page_kind ~ancestors:next_ancestors
               ~in_archived:archived ~in_snoozed:snoozed)
            blk.children
  in
  Doc.StringMap.iter
    (fun _ (page : Doc.page) ->
      let page_kind = page_kind_str page.kind in
      List.iter
        (walk_block ~page ~page_kind ~ancestors:[] ~in_archived:false
           ~in_snoozed:false)
        page.children)
    doc.pages;
  Js.Unsafe.inject arr

let create ~data_dir : t =
  let factory =
    Js.Unsafe.get Js.Unsafe.global (Js.string "CocyrusSearchEngine")
  in
  let opts =
    Js.Unsafe.obj
      [|
        ("dataDir", Js.Unsafe.inject (Js.string data_dir));
        ( "logInfo",
          Js.Unsafe.inject
            (Js.wrap_callback (fun s -> log_info (Js.to_string s))) );
        ( "logErr",
          Js.Unsafe.inject
            (Js.wrap_callback (fun s -> log_err (Js.to_string s))) );
      |]
  in
  let engine = Js.Unsafe.meth_call factory "createSearchEngine" [| opts |] in
  { engine; sync_timer = None; last_synced_doc = None }

let sync_now (t : t) ~now (doc : Doc.t) : unit =
  let unchanged =
    match t.last_synced_doc with
    | Some prev -> prev == doc
    | None -> false
  in
  if not unchanged then (
    t.last_synced_doc <- Some doc;
    let items = build_items ~now doc in
    ignore (Js.Unsafe.meth_call t.engine "syncBlocks" [| items |]))

let schedule_sync (t : t) ?(delay_ms = 600) ~(get_doc : unit -> Doc.t) () =
  (match t.sync_timer with
  | Some tid -> clear_timeout tid
  | None -> ());
  t.sync_timer <-
    Some
      (set_timeout delay_ms (fun () ->
           t.sync_timer <- None;
           sync_now t ~now:(now_ms ()) (get_doc ())))

let json_of_js (v : Js.Unsafe.any) : Yojson.Safe.t =
  let s = Js.to_string (Js._JSON##stringify v) in
  try Yojson.Safe.from_string s with _ -> `Null

let status_json (t : t) : Yojson.Safe.t =
  let st = Js.Unsafe.meth_call t.engine "status" [||] in
  json_of_js st

let search (t : t) ~query ?page_id ?under ?(todo_status = "any")
    ?(include_archived = false) ?(limit = 15) ?(mode = "hybrid")
    (cb : Yojson.Safe.t -> unit) : unit =
  let opt_str = function
    | Some s when String.trim s <> "" -> Js.Unsafe.inject (Js.string s)
    | _ -> Js.Unsafe.inject Js.null
  in
  let opts =
    Js.Unsafe.obj
      [|
        ("query", Js.Unsafe.inject (Js.string query));
        ("pageId", opt_str page_id);
        ("under", opt_str under);
        ("todoStatus", Js.Unsafe.inject (Js.string todo_status));
        ("includeArchived", Js.Unsafe.inject (Js.bool include_archived));
        ("limit", Js.Unsafe.inject limit);
        ("mode", Js.Unsafe.inject (Js.string mode));
      |]
  in
  let prom = Js.Unsafe.meth_call t.engine "searchHybrid" [| opts |] in
  ignore
    (Js.Unsafe.meth_call prom "then"
       [|
         Js.Unsafe.inject (Js.wrap_callback (fun res -> cb (json_of_js res)));
         Js.Unsafe.inject
           (Js.wrap_callback (fun err ->
                let msg =
                  try Js.to_string (Js.Unsafe.get err (Js.string "message"))
                  with _ -> "search error"
                in
                cb
                  (`Assoc
                    [
                      ("error", `String msg);
                      ("results", `List []);
                    ])));
       |])

let find_similar_by_block (t : t) ?block_id ~seed_text ?exclude_page_id
    ?(include_archived = false) ?(limit = 15) (cb : Yojson.Safe.t -> unit) :
    unit =
  let opt_str = function
    | Some s when String.trim s <> "" -> Js.Unsafe.inject (Js.string s)
    | _ -> Js.Unsafe.inject Js.null
  in
  let opts =
    Js.Unsafe.obj
      [|
        ("blockId", opt_str block_id);
        ("seedText", Js.Unsafe.inject (Js.string seed_text));
        ("excludePageId", opt_str exclude_page_id);
        ("includeArchived", Js.Unsafe.inject (Js.bool include_archived));
        ("limit", Js.Unsafe.inject limit);
      |]
  in
  let prom = Js.Unsafe.meth_call t.engine "searchSimilarByBlock" [| opts |] in
  ignore
    (Js.Unsafe.meth_call prom "then"
       [|
         Js.Unsafe.inject (Js.wrap_callback (fun res -> cb (json_of_js res)));
         Js.Unsafe.inject
           (Js.wrap_callback (fun err ->
                let msg =
                  try Js.to_string (Js.Unsafe.get err (Js.string "message"))
                  with _ -> "similarity search error"
                in
                cb
                  (`Assoc
                    [
                      ("modeUsed", `String "error");
                      ("fallbackReason", `String msg);
                      ("results", `List []);
                    ])));
       |])

let close (t : t) : unit =
  (match t.sync_timer with
  | Some tid ->
      clear_timeout tid;
      t.sync_timer <- None
  | None -> ());
  ignore (Js.Unsafe.meth_call t.engine "close" [||])
