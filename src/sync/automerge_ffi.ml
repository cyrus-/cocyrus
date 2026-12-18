(* cocyrus-specific Automerge glue: the Doc schema <-> Automerge document mapping
   (hydration, canonicalization, fine-grained diff commits). Used identically in
   the browser app (src/web/) and the Node daemon (src/daemon/). The generic
   Repo / handle / text & list-splice bindings live in cycommon
   (vendor/cycommon/src/automerge). *)

open Js_of_ocaml
open Cocyrus_core
include Cycommon_automerge

(* Deduplicate any block ID that might appear twice in children lists after
   a concurrent cross-parent move across two devices. *)
let canonicalize_doc (doc : Doc.t) : Doc.t =
  let seen = ref Doc.StringSet.empty in
  let filter_ids ids =
    List.filter
      (fun bid ->
        if Doc.StringSet.mem bid !seen || Option.is_none (Doc.get_block doc bid)
        then false
        else (
          seen := Doc.StringSet.add bid !seen;
          true))
      ids
  in
  let pages =
    Doc.StringMap.map
      (fun (p : Doc.page) -> { p with children = filter_ids p.children })
      doc.pages
  in
  let blocks =
    Doc.StringMap.map
      (fun (b : Doc.block) -> { b with children = filter_ids b.children })
      doc.blocks
  in
  { doc with pages; blocks }

(* Fast native JS object -> OCaml Doc.t decoder.
   Avoids Yojson.Safe.from_string (OCaml bytecode JSON lexer/AST) on the browser
   main thread — ~10-20x faster on mobile for 25k+ block docs, and transparently
   unwraps Automerge.RawString ({ val: "..." }) so incremental patches can read
   individual blocks directly from live Automerge proxies in <1ms! *)
let js_is_obj (v : Js.Unsafe.any) : bool =
  Js.to_string (Js.typeof v) = "object" && v != Js.Unsafe.inject Js.null

let js_str_of_any (v : Js.Unsafe.any) (default : string) : string =
  let ty = Js.to_string (Js.typeof v) in
  if ty = "string" then Js.to_string (Js.Unsafe.coerce v)
  else if ty = "object" && v != Js.Unsafe.inject Js.null then
    let inner = Js.Unsafe.get v (Js.string "val") in
    if Js.to_string (Js.typeof inner) = "string" then
      Js.to_string (Js.Unsafe.coerce inner)
    else default
  else default

let js_str_field (obj : Js.Unsafe.any) (key : string) (default : string) : string
    =
  js_str_of_any (Js.Unsafe.get obj (Js.string key)) default

let js_bool_field (obj : Js.Unsafe.any) (key : string) (default : bool) : bool =
  let v = Js.Unsafe.get obj (Js.string key) in
  if Js.to_string (Js.typeof v) = "boolean" then
    Js.to_bool (Js.Unsafe.coerce v)
  else default

let js_float_opt_any (v : Js.Unsafe.any) : float option =
  if Js.to_string (Js.typeof v) = "number" then
    let f = Js.float_of_number (Js.Unsafe.coerce v) in
    if Float.is_finite f then Some f else None
  else None

let js_float_field (obj : Js.Unsafe.any) (key : string) (default : float) : float
    =
  match js_float_opt_any (Js.Unsafe.get obj (Js.string key)) with
  | Some f -> f
  | None -> default

let js_int_field (obj : Js.Unsafe.any) (key : string) (default : int) : int =
  match js_float_opt_any (Js.Unsafe.get obj (Js.string key)) with
  | Some f -> int_of_float f
  | None -> default

let js_float_opt_field (obj : Js.Unsafe.any) (key : string) : float option =
  match js_float_opt_any (Js.Unsafe.get obj (Js.string key)) with
  | Some f when f > 0.0 -> Some f
  | _ -> None

let js_string_list_field (obj : Js.Unsafe.any) (key : string) : string list =
  let arr = Js.Unsafe.get obj (Js.string key) in
  if
    js_is_obj arr
    && Js.to_bool
         (Js.Unsafe.meth_call
            (Js.Unsafe.get Js.Unsafe.global (Js.string "Array"))
            "isArray" [| arr |])
  then (
    let len : int = Js.Unsafe.get arr (Js.string "length") in
    let rec loop i acc =
      if i < 0 then acc
      else
        let s = js_str_of_any (Js.Unsafe.get arr i) "" in
        let acc' = if s <> "" then s :: acc else acc in
        loop (i - 1) acc'
    in
    loop (len - 1) [])
  else []

let mail_att_of_js (obj : Js.Unsafe.any) : Doc.mail_attachment option =
  if not (js_is_obj obj) then None
  else
    let att_id = js_str_field obj "att_id" "" in
    if att_id = "" then None
    else
      Some
        {
          Doc.att_id;
          filename = js_str_field obj "filename" "attachment";
          mime_type = js_str_field obj "mime_type" "application/octet-stream";
          size = js_int_field obj "size" 0;
        }

let mail_meta_of_js (obj : Js.Unsafe.any) : Doc.mail_meta option =
  if not (js_is_obj obj) then None
  else
    let kind_opt =
      match js_str_field obj "kind" "" with
      | "thread" -> Some Doc.Mail_thread
      | "message" -> Some Doc.Mail_message
      | "draft" -> Some Doc.Mail_draft
      | _ -> None
    in
    match kind_opt with
    | None -> None
    | Some kind ->
        let attachments =
          let arr = Js.Unsafe.get obj (Js.string "attachments") in
          if
            js_is_obj arr
            && Js.to_bool
                 (Js.Unsafe.meth_call
                    (Js.Unsafe.get Js.Unsafe.global (Js.string "Array"))
                    "isArray" [| arr |])
          then (
            let len : int = Js.Unsafe.get arr (Js.string "length") in
            let rec loop i acc =
              if i < 0 then acc
              else
                match mail_att_of_js (Js.Unsafe.get arr i) with
                | Some a -> loop (i - 1) (a :: acc)
                | None -> loop (i - 1) acc
            in
            loop (len - 1) [])
          else []
        in
        Some
          {
            Doc.kind;
            thread_id = js_str_field obj "thread_id" "";
            message_id = js_str_field obj "message_id" "";
            rfc_message_id = js_str_field obj "rfc_message_id" "";
            subject = js_str_field obj "subject" "";
            from_addr = js_str_field obj "from_addr" "";
            to_addrs = js_str_field obj "to_addrs" "";
            cc_addrs = js_str_field obj "cc_addrs" "";
            delivered_to = js_str_field obj "delivered_to" "";
            date_ms = js_float_field obj "date_ms" 0.0;
            unread = js_bool_field obj "unread" false;
            in_inbox = js_bool_field obj "in_inbox" false;
            has_html = js_bool_field obj "has_html" false;
            message_count = js_int_field obj "message_count" 1;
            attachments;
          }

let block_of_js_obj (obj : Js.Unsafe.any) : Doc.block option =
  if not (js_is_obj obj) then None
  else
    let id = js_str_field obj "id" "" in
    if id = "" then None
    else
      let mail = mail_meta_of_js (Js.Unsafe.get obj (Js.string "mail")) in
      Some
        {
          Doc.id;
          content = js_str_field obj "content" "";
          children = js_string_list_field obj "children";
          collapsed = js_bool_field obj "collapsed" false;
          archived = js_bool_field obj "archived" false;
          archived_at = js_float_opt_field obj "archived_at";
          completed_at = js_float_opt_field obj "completed_at";
          snoozed_until = js_float_opt_field obj "snoozed_until";
          pomo_done = js_int_field obj "pomo_done" 0;
          created_at = js_float_field obj "created_at" 0.0;
          updated_at = js_float_field obj "updated_at" 0.0;
          mail;
        }

let page_of_js_obj (obj : Js.Unsafe.any) : Doc.page option =
  if not (js_is_obj obj) then None
  else
    let id = js_str_field obj "id" "" in
    if id = "" then None
    else
      let kind_v = Js.Unsafe.get obj (Js.string "kind") in
      let kind =
        if
          js_is_obj kind_v
          && Js.to_bool
               (Js.Unsafe.meth_call
                  (Js.Unsafe.get Js.Unsafe.global (Js.string "Array"))
                  "isArray" [| kind_v |])
        then
          let len : int = Js.Unsafe.get kind_v (Js.string "length") in
          if len >= 2 && js_str_of_any (Js.Unsafe.get kind_v 0) "" = "daily" then
            Doc.Daily (js_str_of_any (Js.Unsafe.get kind_v 1) "")
          else Doc.Normal
        else if js_str_of_any kind_v "" = "template" then Doc.Template
        else Doc.Normal
      in
      Some
        {
          Doc.id;
          title = js_str_field obj "title" "Untitled";
          kind;
          children = js_string_list_field obj "children";
          pinned = js_bool_field obj "pinned" false;
          created_at = js_float_field obj "created_at" 0.0;
        }

let settings_of_js_obj (obj : Js.Unsafe.any) : Doc.settings =
  let d = Doc.default_settings in
  if not (js_is_obj obj) then d
  else
    {
      Doc.daily_template_id =
        js_str_field obj "daily_template_id" d.daily_template_id;
      backlog_page_id = js_str_field obj "backlog_page_id" d.backlog_page_id;
      auto_apply_daily_template =
        js_bool_field obj "auto_apply_daily_template" d.auto_apply_daily_template;
      default_pomo_minutes =
        js_int_field obj "default_pomo_minutes" d.default_pomo_minutes;
      short_break_minutes =
        js_int_field obj "short_break_minutes" d.short_break_minutes;
      long_break_minutes =
        js_int_field obj "long_break_minutes" d.long_break_minutes;
      morning_hour =
        max 0 (min 23 (js_int_field obj "morning_hour" d.morning_hour));
    }

let pomo_state_of_js_obj ~(settings : Doc.settings) (obj : Js.Unsafe.any) :
    Doc.pomo_state =
  let d = Doc.default_pomo_of_settings settings in
  if not (js_is_obj obj) then d
  else
    let active_s = js_str_field obj "active_block_id" "" in
    let active_block_id = if active_s <> "" then Some active_s else None in
    let mode =
      match js_str_field obj "mode" "" with
      | "short_break" -> Doc.Short_break
      | "long_break" -> Doc.Long_break
      | _ -> Doc.Focus
    in
    let block_remaining =
      let br = Js.Unsafe.get obj (Js.string "block_remaining") in
      if not (js_is_obj br) then []
      else
        let keys =
          Js.Unsafe.meth_call
            (Js.Unsafe.get Js.Unsafe.global (Js.string "Object"))
            "keys" [| br |]
        in
        let len : int = Js.Unsafe.get keys (Js.string "length") in
        let acc = ref [] in
        for i = 0 to len - 1 do
          let k_js : Js.js_string Js.t = Js.Unsafe.get keys i in
          let v = Js.Unsafe.get br k_js in
          match js_float_opt_any v with
          | Some f when f > 0.0 ->
              acc := (Js.to_string k_js, int_of_float f) :: !acc
          | _ -> ()
        done;
        List.sort (fun (a, _) (b, _) -> String.compare a b) !acc
    in
    {
      Doc.active_block_id;
      mode;
      total_secs = max 1 (js_int_field obj "total_secs" d.total_secs);
      remaining_secs = max 0 (js_int_field obj "remaining_secs" d.remaining_secs);
      running = js_bool_field obj "running" d.running;
      started_at_ms = js_float_field obj "started_at_ms" d.started_at_ms;
      block_remaining;
      session_id = js_str_field obj "session_id" "";
      last_completed_session_id = js_str_field obj "last_completed_session_id" "";
      updated_at = js_float_field obj "updated_at" 0.0;
    }

let doc_of_js_obj (raw : Js.Unsafe.any) : Doc.t option =
  if not (js_is_obj raw) then None
  else
    let pages_js = Js.Unsafe.get raw (Js.string "pages") in
    let blocks_js = Js.Unsafe.get raw (Js.string "blocks") in
    if not (js_is_obj pages_js && js_is_obj blocks_js) then None
    else
      let object_cls = Js.Unsafe.get Js.Unsafe.global (Js.string "Object") in
      let pkeys = Js.Unsafe.meth_call object_cls "keys" [| pages_js |] in
      let plen : int = Js.Unsafe.get pkeys (Js.string "length") in
      let pages = ref Doc.StringMap.empty in
      for i = 0 to plen - 1 do
        let k_js : Js.js_string Js.t = Js.Unsafe.get pkeys i in
        match page_of_js_obj (Js.Unsafe.get pages_js k_js) with
        | Some p -> pages := Doc.StringMap.add p.id p !pages
        | None -> ()
      done;
      let bkeys = Js.Unsafe.meth_call object_cls "keys" [| blocks_js |] in
      let blen : int = Js.Unsafe.get bkeys (Js.string "length") in
      let blocks = ref Doc.StringMap.empty in
      for i = 0 to blen - 1 do
        let k_js : Js.js_string Js.t = Js.Unsafe.get bkeys i in
        match block_of_js_obj (Js.Unsafe.get blocks_js k_js) with
        | Some b -> blocks := Doc.StringMap.add b.id b !blocks
        | None -> ()
      done;
      let settings = settings_of_js_obj (Js.Unsafe.get raw (Js.string "settings")) in
      let pomo =
        pomo_state_of_js_obj ~settings (Js.Unsafe.get raw (Js.string "pomo"))
      in
      let schema_version =
        js_int_field raw "schema_version" Doc.empty.schema_version
      in
      Some
        {
          Doc.schema_version;
          pages = !pages;
          blocks = !blocks;
          settings;
          pomo;
        }

let doc_of_json_string (s : string) : Doc.t option =
  try
    let raw = json_parse s in
    match doc_of_js_obj raw with
    | Some d when not (Doc.StringMap.is_empty d.pages) -> Some d
    | _ -> None
  with _ -> None

let doc_of_js_json_string (js_s : Js.Unsafe.any) : Doc.t option =
  try
    let json_obj = Js.Unsafe.get Js.Unsafe.global (Js.string "JSON") in
    let raw = Js.Unsafe.meth_call json_obj "parse" [| js_s |] in
    match doc_of_js_obj raw with
    | Some d when not (Doc.StringMap.is_empty d.pages) -> Some d
    | _ -> None
  with _ -> None

let doc_of_handle (h : doc_handle) : Doc.t option =
  match raw_doc_sync h with
  | None -> None
  | Some d -> (
      try
        let pages_prop = Js.Unsafe.get d (Js.string "pages") in
        if not (Js.Optdef.test pages_prop) then None
        else
          (* JSON.parse(JSON.stringify(d)) runs natively in V8/JSC, flattening
             Automerge WASM proxies in one pass with zero Yojson bytecode work. *)
          let json_obj = Js.Unsafe.get Js.Unsafe.global (Js.string "JSON") in
          let s_js = Js.Unsafe.meth_call json_obj "stringify" [| d |] in
          let plain = Js.Unsafe.meth_call json_obj "parse" [| s_js |] in
          match doc_of_js_obj plain with
          | Some doc -> Some (canonicalize_doc doc)
          | None -> None
      with _ -> None)

(* Subscribe to Automerge handle changes with access to the incremental patches
   array ({ doc, patches }) so remote edits (e.g. Gmail sync or MCP updates)
   apply in O(k) (<2ms) instead of re-parsing all 25k+ blocks on the main thread. *)
let on_handle_change_patches (h : doc_handle)
    (cb : Js.Unsafe.any -> Js.Unsafe.any -> unit) =
  let f =
    Js.wrap_callback (fun payload ->
        let doc = Js.Unsafe.get payload (Js.string "doc") in
        let patches = Js.Unsafe.get payload (Js.string "patches") in
        cb doc patches)
  in
  ignore
    (Js.Unsafe.meth_call h "on"
       [| Js.Unsafe.inject (Js.string "change"); Js.Unsafe.inject f |])

let apply_patches_to_doc ~(prev : Doc.t) ~(raw_doc : Js.Unsafe.any)
    ~(patches : Js.Unsafe.any) : Doc.t option =
  if not (js_is_obj raw_doc && js_is_obj patches) then None
  else
    let arr_cls = Js.Unsafe.get Js.Unsafe.global (Js.string "Array") in
    if not (Js.to_bool (Js.Unsafe.meth_call arr_cls "isArray" [| patches |])) then
      None
    else
      let n : int = Js.Unsafe.get patches (Js.string "length") in
      if n = 0 then Some prev
      else
        let touched_blocks = Hashtbl.create 16 in
        let touched_pages = Hashtbl.create 8 in
        let touched_settings = ref false in
        let touched_pomo = ref false in
        let touched_schema = ref false in
        let need_full = ref false in
        let i = ref 0 in
        while !i < n && not !need_full do
          let p = Js.Unsafe.get patches !i in
          let path = Js.Unsafe.get p (Js.string "path") in
          if
            js_is_obj path
            && Js.to_bool (Js.Unsafe.meth_call arr_cls "isArray" [| path |])
          then (
            let plen : int = Js.Unsafe.get path (Js.string "length") in
            if plen = 0 then need_full := true
            else
              match js_str_of_any (Js.Unsafe.get path 0) "" with
              | "blocks" ->
                  if plen >= 2 then
                    let bid = js_str_of_any (Js.Unsafe.get path 1) "" in
                    if bid <> "" then Hashtbl.replace touched_blocks bid ()
                    else need_full := true
                  else need_full := true
              | "pages" ->
                  if plen >= 2 then
                    let pid = js_str_of_any (Js.Unsafe.get path 1) "" in
                    if pid <> "" then Hashtbl.replace touched_pages pid ()
                    else need_full := true
                  else need_full := true
              | "settings" -> touched_settings := true
              | "pomo" -> touched_pomo := true
              | "schema_version" -> touched_schema := true
              | _ -> ())
          else need_full := true;
          incr i
        done;
        if
          !need_full
          || Hashtbl.length touched_blocks > 200
          || Hashtbl.length touched_pages > 50
        then None
        else
          try
            let blocks_js = Js.Unsafe.get raw_doc (Js.string "blocks") in
            let pages_js = Js.Unsafe.get raw_doc (Js.string "pages") in
            if not (js_is_obj blocks_js && js_is_obj pages_js) then None
            else
              let blocks = ref prev.blocks in
              Hashtbl.iter
                (fun bid () ->
                  let bv = Js.Unsafe.get blocks_js (Js.string bid) in
                  match block_of_js_obj bv with
                  | Some b -> blocks := Doc.StringMap.add bid b !blocks
                  | None -> blocks := Doc.StringMap.remove bid !blocks)
                touched_blocks;
              let pages = ref prev.pages in
              Hashtbl.iter
                (fun pid () ->
                  let pv = Js.Unsafe.get pages_js (Js.string pid) in
                  match page_of_js_obj pv with
                  | Some p ->
                      (* Filter out any dangling block IDs on the touched page *)
                      let ch =
                        List.filter
                          (fun cid -> Doc.StringMap.mem cid !blocks)
                          p.children
                      in
                      pages := Doc.StringMap.add pid { p with children = ch } !pages
                  | None -> pages := Doc.StringMap.remove pid !pages)
                touched_pages;
              let settings =
                if !touched_settings then
                  settings_of_js_obj (Js.Unsafe.get raw_doc (Js.string "settings"))
                else prev.settings
              in
              let pomo =
                if !touched_pomo || !touched_settings then
                  pomo_state_of_js_obj ~settings
                    (Js.Unsafe.get raw_doc (Js.string "pomo"))
                else prev.pomo
              in
              let schema_version =
                if !touched_schema then
                  js_int_field raw_doc "schema_version" prev.schema_version
                else prev.schema_version
              in
              Some { Doc.schema_version; pages = !pages; blocks = !blocks; settings; pomo }
          with _ -> None

(* Wrap immutable string values in Automerge.RawString (single scalar CRDT op
   instead of one op per UTF-8 character). JSON.stringify unwraps RawString
   transparently back to plain strings, keeping Codec.of_string 100% compatible
   while cutting Automerge WASM memory by ~5-10x for email bodies & metadata. *)
let raw_string am (s : string) : Js.Unsafe.any =
  let ctor = Js.Unsafe.get am (Js.string "RawString") in
  if Js.Optdef.test ctor then
    Js.Unsafe.new_obj ctor [| Js.Unsafe.inject (Js.string s) |]
  else Js.Unsafe.inject (Js.string s)

let is_raw_string am (v : Js.Unsafe.any) : bool =
  let fn = Js.Unsafe.get am (Js.string "isRawString") in
  if Js.Optdef.test fn then
    Js.to_bool (Js.Unsafe.meth_call am "isRawString" [| v |])
  else false

let rec wrap_strings_as_raw am (v : Js.Unsafe.any) : Js.Unsafe.any =
  let ty = Js.to_string (Js.typeof v) in
  if ty = "string" then
    let ctor = Js.Unsafe.get am (Js.string "RawString") in
    if Js.Optdef.test ctor then Js.Unsafe.new_obj ctor [| v |] else v
  else if ty = "object" && Js.Opt.test (Js.Opt.return v) && v != Js.Unsafe.inject Js.null
  then
    let is_arr =
      Js.to_bool
        (Js.Unsafe.meth_call
           (Js.Unsafe.get Js.Unsafe.global (Js.string "Array"))
           "isArray" [| v |])
    in
    if is_arr then (
      let len : int = Js.Unsafe.get v (Js.string "length") in
      for i = 0 to len - 1 do
        Js.Unsafe.set v i (wrap_strings_as_raw am (Js.Unsafe.get v i))
      done;
      v)
    else (
      let keys =
        Js.Unsafe.meth_call
          (Js.Unsafe.get Js.Unsafe.global (Js.string "Object"))
          "keys" [| v |]
      in
      let len : int = Js.Unsafe.get keys (Js.string "length") in
      for i = 0 to len - 1 do
        let k : Js.js_string Js.t = Js.Unsafe.get keys i in
        Js.Unsafe.set v k (wrap_strings_as_raw am (Js.Unsafe.get v k))
      done;
      v)
  else v

let prepare_page_js am (page_js : Js.Unsafe.any) : Js.Unsafe.any =
  let id_v = Js.Unsafe.get page_js (Js.string "id") in
  if Js.to_string (Js.typeof id_v) = "string" then
    Js.Unsafe.set page_js (Js.string "id") (wrap_strings_as_raw am id_v);
  page_js

let prepare_block_js am (blk_js : Js.Unsafe.any) : Js.Unsafe.any =
  let id_v = Js.Unsafe.get blk_js (Js.string "id") in
  if Js.to_string (Js.typeof id_v) = "string" then
    Js.Unsafe.set blk_js (Js.string "id") (wrap_strings_as_raw am id_v);
  let mail_v = Js.Unsafe.get blk_js (Js.string "mail") in
  if Js.Optdef.test mail_v && mail_v != Js.Unsafe.inject Js.null then (
    let kind_v = Js.Unsafe.get mail_v (Js.string "kind") in
    let is_msg =
      Js.to_string (Js.typeof kind_v) = "string"
      && Js.to_string (Js.Unsafe.coerce kind_v) = "message"
    in
    ignore (wrap_strings_as_raw am mail_v);
    if is_msg then
      let content_v = Js.Unsafe.get blk_js (Js.string "content") in
      if Js.to_string (Js.typeof content_v) = "string" then
        Js.Unsafe.set blk_js (Js.string "content")
          (wrap_strings_as_raw am content_v));
  blk_js

let hydrate_in_change d (doc : Doc.t) =
  let am = automerge_api () in
  let raw = json_parse (Codec.to_string doc) in
  let pages_raw = Js.Unsafe.get raw (Js.string "pages") in
  if Js.Optdef.test pages_raw then (
    let keys =
      Js.Unsafe.meth_call
        (Js.Unsafe.get Js.Unsafe.global (Js.string "Object"))
        "keys" [| pages_raw |]
    in
    let len : int = Js.Unsafe.get keys (Js.string "length") in
    for i = 0 to len - 1 do
      let k : Js.js_string Js.t = Js.Unsafe.get keys i in
      ignore (prepare_page_js am (Js.Unsafe.get pages_raw k))
    done);
  let blocks_raw = Js.Unsafe.get raw (Js.string "blocks") in
  if Js.Optdef.test blocks_raw then (
    let keys =
      Js.Unsafe.meth_call
        (Js.Unsafe.get Js.Unsafe.global (Js.string "Object"))
        "keys" [| blocks_raw |]
    in
    let len : int = Js.Unsafe.get keys (Js.string "length") in
    for i = 0 to len - 1 do
      let k : Js.js_string Js.t = Js.Unsafe.get keys i in
      ignore (prepare_block_js am (Js.Unsafe.get blocks_raw k))
    done);
  Js.Unsafe.set d (Js.string "schema_version")
    (Js.Unsafe.get raw (Js.string "schema_version"));
  Js.Unsafe.set d (Js.string "settings")
    (Js.Unsafe.get raw (Js.string "settings"));
  Js.Unsafe.set d (Js.string "pomo")
    (Js.Unsafe.get raw (Js.string "pomo"));
  Js.Unsafe.set d (Js.string "pages") pages_raw;
  Js.Unsafe.set d (Js.string "blocks") blocks_raw

let hydrate_handle (h : doc_handle) (doc : Doc.t) =
  let cb = Js.wrap_callback (fun d -> hydrate_in_change d doc) in
  ignore (Js.Unsafe.meth_call h "change" [| Js.Unsafe.inject cb |])

(* O(1) fast path for live text editing: updates ONLY the single edited block
   in Automerge without iterating the 20k-block map! *)
let commit_block_content_update ~(block_id : string) ~(content : string)
    ?(completed_at : float option option) ~(updated_at : float) (h : doc_handle)
    =
  let am = automerge_api () in
  let cb =
    Js.wrap_callback (fun d ->
        let blocks_js = Js.Unsafe.get d (Js.string "blocks") in
        if Js.Optdef.test blocks_js then
          let blk_js = Js.Unsafe.get blocks_js (Js.string block_id) in
          if Js.Optdef.test blk_js then (
            let cur_content = Js.Unsafe.get blk_js (Js.string "content") in
            if is_raw_string am cur_content then
              Js.Unsafe.set blk_js (Js.string "content") (raw_string am content)
            else update_text_path am d [| "blocks"; block_id; "content" |] content;
            (match completed_at with
            | Some (Some ts) ->
                Js.Unsafe.set blk_js (Js.string "completed_at")
                  (Js.Unsafe.inject ts)
            | Some None ->
                Js.Unsafe.set blk_js (Js.string "completed_at")
                  (Js.Unsafe.inject Js.null)
            | None -> ());
            Js.Unsafe.set blk_js (Js.string "updated_at")
              (Js.Unsafe.inject updated_at)))
  in
  ignore (Js.Unsafe.meth_call h "change" [| Js.Unsafe.inject cb |])

(* O(1) fast path for synced Pomodoro timer state transitions (play/pause/reset/etc.) *)
let commit_pomo_update ~(pomo : Doc.pomo_state) (h : doc_handle) =
  let raw_pomo = json_parse (Yojson.Safe.to_string (Codec.json_of_pomo_state pomo)) in
  let cb =
    Js.wrap_callback (fun d ->
        Js.Unsafe.set d (Js.string "pomo") raw_pomo)
  in
  ignore (Js.Unsafe.meth_call h "change" [| Js.Unsafe.inject cb |])

let apply_page_diff am d pages_js pid (pp_opt : Doc.page option)
    (np_opt : Doc.page option) =
  match (pp_opt, np_opt) with
  | Some pp, Some np when pp == np -> ()
  | Some _, None -> Js.Unsafe.delete pages_js (Js.string pid)
  | Some pp, Some np ->
      let existing_js = Js.Unsafe.get pages_js (Js.string pid) in
      if Js.Optdef.test existing_js then (
        if pp.title <> np.title then
          update_text_path am d [| "pages"; pid; "title" |] np.title;
        if pp.pinned <> np.pinned then
          Js.Unsafe.set existing_js (Js.string "pinned")
            (Js.Unsafe.inject (Js.bool np.pinned));
        if pp.kind <> np.kind then
          Js.Unsafe.set existing_js (Js.string "kind")
            (json_parse (Yojson.Safe.to_string (Codec.json_of_page_kind np.kind)));
        if pp.children <> np.children then
          let ch_js = Js.Unsafe.get existing_js (Js.string "children") in
          splice_string_list ch_js np.children)
      else
        Js.Unsafe.set pages_js (Js.string pid)
          (prepare_page_js am
             (json_parse (Yojson.Safe.to_string (Codec.json_of_page np))))
  | None, Some np ->
      Js.Unsafe.set pages_js (Js.string pid)
        (prepare_page_js am
           (json_parse (Yojson.Safe.to_string (Codec.json_of_page np))))
  | None, None -> ()

let apply_block_diff am d blocks_js bid (pb_opt : Doc.block option)
    (nb_opt : Doc.block option) =
  match (pb_opt, nb_opt) with
  | Some pb, Some nb when pb == nb -> ()
  | Some _, None -> Js.Unsafe.delete blocks_js (Js.string bid)
  | Some pb, Some nb ->
      let existing_js = Js.Unsafe.get blocks_js (Js.string bid) in
      if Js.Optdef.test existing_js then (
        if pb.content <> nb.content then (
          let cur_content = Js.Unsafe.get existing_js (Js.string "content") in
          let use_raw =
            is_raw_string am cur_content
            ||
            match nb.mail with
            | Some { kind = Doc.Mail_message; _ } -> true
            | _ -> false
          in
          if use_raw then
            Js.Unsafe.set existing_js (Js.string "content")
              (raw_string am nb.content)
          else update_text_path am d [| "blocks"; bid; "content" |] nb.content);
        if pb.children <> nb.children then (
          let ch_js = Js.Unsafe.get existing_js (Js.string "children") in
          splice_string_list ch_js nb.children);
        if pb.collapsed <> nb.collapsed then
          Js.Unsafe.set existing_js (Js.string "collapsed")
            (Js.Unsafe.inject (Js.bool nb.collapsed));
        if pb.archived <> nb.archived then
          Js.Unsafe.set existing_js (Js.string "archived")
            (Js.Unsafe.inject (Js.bool nb.archived));
        if pb.archived_at <> nb.archived_at then
          Js.Unsafe.set existing_js (Js.string "archived_at")
            (match nb.archived_at with
            | Some ts -> Js.Unsafe.inject ts
            | None -> Js.Unsafe.inject Js.null);
        if pb.completed_at <> nb.completed_at then
          Js.Unsafe.set existing_js (Js.string "completed_at")
            (match nb.completed_at with
            | Some ts -> Js.Unsafe.inject ts
            | None -> Js.Unsafe.inject Js.null);
        if pb.snoozed_until <> nb.snoozed_until then
          Js.Unsafe.set existing_js (Js.string "snoozed_until")
            (match nb.snoozed_until with
            | Some ts -> Js.Unsafe.inject ts
            | None -> Js.Unsafe.inject Js.null);
        if pb.pomo_done <> nb.pomo_done then
          Js.Unsafe.set existing_js (Js.string "pomo_done")
            (Js.Unsafe.inject nb.pomo_done);
        if pb.created_at <> nb.created_at then
          Js.Unsafe.set existing_js (Js.string "created_at")
            (Js.Unsafe.inject nb.created_at);
        if pb.updated_at <> nb.updated_at then
          Js.Unsafe.set existing_js (Js.string "updated_at")
            (Js.Unsafe.inject nb.updated_at);
        if pb.mail <> nb.mail then (
          match nb.mail with
          | Some m ->
              Js.Unsafe.set existing_js (Js.string "mail")
                (wrap_strings_as_raw am
                   (json_parse (Yojson.Safe.to_string (Codec.json_of_mail_meta m))))
          | None -> Js.Unsafe.delete existing_js (Js.string "mail")))
      else
        Js.Unsafe.set blocks_js (Js.string bid)
          (prepare_block_js am
             (json_parse (Yojson.Safe.to_string (Codec.json_of_block nb))))
  | None, Some nb ->
      Js.Unsafe.set blocks_js (Js.string bid)
        (prepare_block_js am
           (json_parse (Yojson.Safe.to_string (Codec.json_of_block nb))))
  | None, None -> ()

(* O(1) targeted CRDT diff for single structural edits (Enter / Split / Toggle /
   Archive): diffs ONLY the 1-3 known touched page/block IDs without scanning
   the 20k-block map! *)
let commit_targeted_diff ~(prev : Doc.t) ~(next : Doc.t)
    ~(page_ids : string list) ~(block_ids : string list) (h : doc_handle) =
  if prev == next then ()
  else
    let am = automerge_api () in
    let cb =
      Js.wrap_callback (fun d ->
          let pages_js = Js.Unsafe.get d (Js.string "pages") in
          let blocks_js = Js.Unsafe.get d (Js.string "blocks") in
          if not (Js.Optdef.test pages_js && Js.Optdef.test blocks_js) then
            hydrate_in_change d next
          else (
            let seen_p = Hashtbl.create 4 in
            List.iter
              (fun pid ->
                if not (Hashtbl.mem seen_p pid) then (
                  Hashtbl.replace seen_p pid ();
                  apply_page_diff am d pages_js pid
                    (Doc.StringMap.find_opt pid prev.pages)
                    (Doc.StringMap.find_opt pid next.pages)))
              page_ids;
            let seen_b = Hashtbl.create 8 in
            List.iter
              (fun bid ->
                if not (Hashtbl.mem seen_b bid) then (
                  Hashtbl.replace seen_b bid ();
                  apply_block_diff am d blocks_js bid
                    (Doc.StringMap.find_opt bid prev.blocks)
                    (Doc.StringMap.find_opt bid next.blocks)))
              block_ids))
    in
    ignore (Js.Unsafe.meth_call h "change" [| Js.Unsafe.inject cb |])

(* Apply fine-grained CRDT mutations from [prev] -> [next] inside one atomic
   Automerge change transaction. Uses single-pass StringMap.merge (O(N)) rather
   than nested iter+find_opt (O(N log N)). *)
let commit_doc_diff ~(prev : Doc.t) ~(next : Doc.t) (h : doc_handle) =
  if prev == next then ()
  else
    let am = automerge_api () in
    let cb =
      Js.wrap_callback (fun d ->
          let pages_js = Js.Unsafe.get d (Js.string "pages") in
          let blocks_js = Js.Unsafe.get d (Js.string "blocks") in
          if not (Js.Optdef.test pages_js && Js.Optdef.test blocks_js) then
            hydrate_in_change d next
          else (
            (* 1. Schema version, settings & synced Pomodoro timer *)
            if prev.schema_version <> next.schema_version then
              Js.Unsafe.set d (Js.string "schema_version")
                (Js.Unsafe.inject next.schema_version);
            if prev.settings <> next.settings then
              Js.Unsafe.set d (Js.string "settings")
                (json_parse
                   (Yojson.Safe.to_string (Codec.json_of_settings next.settings)));
            if prev.pomo <> next.pomo then
              Js.Unsafe.set d (Js.string "pomo")
                (json_parse
                   (Yojson.Safe.to_string (Codec.json_of_pomo_state next.pomo)));

            (* 2. Pages diff — single linear pass, physical-eq short-circuit *)
            if prev.pages != next.pages then
              ignore
                (Doc.StringMap.merge
                   (fun pid pp np ->
                     apply_page_diff am d pages_js pid pp np;
                     None)
                   prev.pages next.pages);

            (* 3. Blocks diff — single linear pass, physical-eq short-circuit *)
            if prev.blocks != next.blocks then
              ignore
                (Doc.StringMap.merge
                   (fun bid pb nb ->
                     apply_block_diff am d blocks_js bid pb nb;
                     None)
                   prev.blocks next.blocks)))
    in
    ignore (Js.Unsafe.meth_call h "change" [| Js.Unsafe.inject cb |])

(* Flush all pending throttled Automerge document saves to storage before exit. *)
let repo_flush (r : repo) ~(on_done : unit -> unit) ~(on_err : string -> unit) :
    unit =
  let fn = Js.Unsafe.get r (Js.string "flush") in
  if Js.Optdef.test fn then
    let p = Js.Unsafe.meth_call r "flush" [||] in
    promise_then p ~on_ok:(fun _ -> on_done ()) ~on_err
  else on_done ()
