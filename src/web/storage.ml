(* Persistence & Automerge CRDT sync layer.
   - Dev sandbox (e.g. plain static server on :8765): uses isolated localStorage
     so ongoing development can never touch your real ~/cocyrus-data/.
   - Daily-driver Prod mode (served by cocyrus daemon on :4242, exposing /api/config):
     connects via Automerge (IndexedDB offline cache + WebSocket live sync to daemon)
     and mirrors bidirectionally to ~/cocyrus-data/pages/**/*.md + GitHub backups. *)

open Js_of_ocaml
open Cocyrus_core
open Cocyrus_sync

let doc_key = "cocyrus:doc:v1"
let prefs_key = "cocyrus:prefs:v1"
let sync_config_key = "cocyrus:sync-config:v1"

type sync_mode =
  | Dev_local
  | Prod_connecting
  | Prod_auth_required
  | Prod_synced
  | Prod_offline of string

type ui_prefs = {
  theme : [ `Light | `Dark ];
  right_open : bool;
  right_width : int;
  left_open : bool;
  muted : bool;
  last_page_id : Doc.page_id option;
}

let current_mode : sync_mode ref = ref Dev_local
let active_handle : Automerge_ffi.doc_handle option ref = ref None
let last_synced_doc : Doc.t option ref = ref None
let fast_boot_base_doc : Doc.t option ref = ref None
let fast_boot_dirty_doc : Doc.t option ref = ref None
let fast_cache_db : Js.Unsafe.any option ref = ref None
let fast_cache_timer : Dom_html.timeout_id option ref = ref None
let fast_cache_idle_id : int option ref = ref None
let fast_cache_pending : Doc.t option ref = ref None
let is_local_commit : bool ref = ref false
let pending_text_edit : (Doc.block_id * Doc.t) option ref = ref None
let pending_save_timer : Dom_html.timeout_id option ref = ref None
let pending_targeted_save :
    (Doc.page_id list * Doc.block_id list * Doc.t) option ref =
  ref None
let pending_full_save : Doc.t option ref = ref None
let pending_targeted_timer : Dom_html.timeout_id option ref = ref None

(* Lightweight IndexedDB fast-boot snapshot store ("cocyrus-fast-cache") so
   mobile/desktop reopen directly into your task list in <200ms while
   automerge.wasm + cocyrus-automerge IndexedDB + WebSocket sync warm up in
   the background. Reuses one open IDBDatabase handle to avoid open overhead. *)
let with_fast_cache_db (cb : Js.Unsafe.any option -> unit) =
  match !fast_cache_db with
  | Some db -> cb (Some db)
  | None -> (
      try
        let idb = Js.Unsafe.get Dom_html.window (Js.string "indexedDB") in
        if not (Js.Optdef.test idb) then cb None
        else
          let req =
            Js.Unsafe.meth_call idb "open"
              [| Js.Unsafe.inject (Js.string "cocyrus-fast-cache"); Js.Unsafe.inject 1 |]
          in
          Js.Unsafe.set req (Js.string "onupgradeneeded")
            (Js.wrap_callback (fun _ ->
                 try
                   let db = Js.Unsafe.get req (Js.string "result") in
                   let names = Js.Unsafe.get db (Js.string "objectStoreNames") in
                   let has =
                     Js.to_bool
                       (Js.Unsafe.meth_call names "contains"
                          [| Js.Unsafe.inject (Js.string "kv") |])
                   in
                   if not has then
                     ignore
                       (Js.Unsafe.meth_call db "createObjectStore"
                          [| Js.Unsafe.inject (Js.string "kv") |])
                 with _ -> ()));
          Js.Unsafe.set req (Js.string "onsuccess")
            (Js.wrap_callback (fun _ ->
                 try
                   let db = Js.Unsafe.get req (Js.string "result") in
                   Js.Unsafe.set db (Js.string "onclose")
                     (Js.wrap_callback (fun _ -> fast_cache_db := None));
                   Js.Unsafe.set db (Js.string "onversionchange")
                     (Js.wrap_callback (fun _ ->
                          fast_cache_db := None;
                          try ignore (Js.Unsafe.meth_call db "close" [||])
                          with _ -> ()));
                   fast_cache_db := Some db;
                   cb (Some db)
                 with _ -> cb None));
          Js.Unsafe.set req (Js.string "onerror")
            (Js.wrap_callback (fun _ -> cb None))
      with _ -> cb None)

let cancel_fast_cache_timers () =
  (match !fast_cache_timer with
  | Some tid ->
      Dom_html.window##clearTimeout tid;
      fast_cache_timer := None
  | None -> ());
  match !fast_cache_idle_id with
  | Some iid ->
      fast_cache_idle_id := None;
      (try
         let cancel_fn =
           Js.Unsafe.get Dom_html.window (Js.string "cancelIdleCallback")
         in
         if Js.Optdef.test cancel_fn then
           ignore
             (Js.Unsafe.meth_call Dom_html.window "cancelIdleCallback"
                [| Js.Unsafe.inject iid |])
       with _ -> ())
  | None -> ()

let idb_read_fast_doc (cb : Doc.t option -> unit) =
  with_fast_cache_db (function
    | None -> cb None
    | Some db -> (
        try
          let tx =
            Js.Unsafe.meth_call db "transaction"
              [|
                Js.Unsafe.inject (Js.string "kv");
                Js.Unsafe.inject (Js.string "readonly");
              |]
          in
          let store =
            Js.Unsafe.meth_call tx "objectStore"
              [| Js.Unsafe.inject (Js.string "kv") |]
          in
          let get_req =
            Js.Unsafe.meth_call store "get"
              [| Js.Unsafe.inject (Js.string "doc:v1") |]
          in
          Js.Unsafe.set get_req (Js.string "onsuccess")
            (Js.wrap_callback (fun _ ->
                 try
                   let res = Js.Unsafe.get get_req (Js.string "result") in
                   if Js.Optdef.test res && Js.Opt.test res then
                     match Automerge_ffi.doc_of_js_json_string res with
                     | Some d when not (Doc.StringMap.is_empty d.pages) ->
                         cb (Some d)
                     | _ -> cb None
                   else cb None
                 with _ -> cb None));
          Js.Unsafe.set get_req (Js.string "onerror")
            (Js.wrap_callback (fun _ -> cb None))
        with _ -> cb None))

(* Fast JSON payload for the IndexedDB fast-boot snapshot: when Automerge is
   ready and caught up, stringify handle.docSync() directly in native JS/V8
   (zero OCaml Yojson AST allocation, ~20x faster than Codec.to_string). *)
let fast_cache_js_payload (doc : Doc.t) : Js.Unsafe.any =
  let native_opt =
    match (!active_handle, !pending_text_edit) with
    | Some h, None -> (
        match Automerge_ffi.raw_doc_sync h with
        | Some raw -> (
            try
              let json_obj =
                Js.Unsafe.get Js.Unsafe.global (Js.string "JSON")
              in
              Some
                (Js.Unsafe.meth_call json_obj "stringify"
                   [| Js.Unsafe.inject raw |])
            with _ -> None)
        | None -> None)
    | _ -> None
  in
  match native_opt with
  | Some js_str -> js_str
  | None -> Js.Unsafe.inject (Js.string (Codec.to_string doc))

let idb_write_fast_doc_now (doc : Doc.t) =
  if not (Doc.StringMap.is_empty doc.pages) then
    with_fast_cache_db (function
      | None -> ()
      | Some db -> (
          try
            let payload_js = fast_cache_js_payload doc in
            let tx =
              Js.Unsafe.meth_call db "transaction"
                [|
                  Js.Unsafe.inject (Js.string "kv");
                  Js.Unsafe.inject (Js.string "readwrite");
                |]
            in
            let store =
              Js.Unsafe.meth_call tx "objectStore"
                [| Js.Unsafe.inject (Js.string "kv") |]
            in
            ignore
              (Js.Unsafe.meth_call store "put"
                 [| payload_js; Js.Unsafe.inject (Js.string "doc:v1") |])
          with _ -> fast_cache_db := None))

let idb_clear_fast_doc () =
  cancel_fast_cache_timers ();
  fast_cache_pending := None;
  with_fast_cache_db (function
    | None -> ()
    | Some db -> (
        try
          let tx =
            Js.Unsafe.meth_call db "transaction"
              [|
                Js.Unsafe.inject (Js.string "kv");
                Js.Unsafe.inject (Js.string "readwrite");
              |]
          in
          let store =
            Js.Unsafe.meth_call tx "objectStore"
              [| Js.Unsafe.inject (Js.string "kv") |]
          in
          ignore
            (Js.Unsafe.meth_call store "delete"
               [| Js.Unsafe.inject (Js.string "doc:v1") |])
        with _ -> ()))

let run_pending_fast_cache_write () =
  match !fast_cache_pending with
  | Some d ->
      fast_cache_pending := None;
      idb_write_fast_doc_now d
  | None -> ()

let schedule_fast_cache_write ?(immediate = false) (doc : Doc.t) =
  fast_cache_pending := Some doc;
  cancel_fast_cache_timers ();
  if immediate then run_pending_fast_cache_write ()
  else
    fast_cache_timer :=
      Some
        (Dom_html.window##setTimeout
           (Js.wrap_callback (fun () ->
                fast_cache_timer := None;
                let ric =
                  Js.Unsafe.get Dom_html.window
                    (Js.string "requestIdleCallback")
                in
                if Js.Optdef.test ric then (
                  let opts =
                    Js.Unsafe.obj
                      [| ("timeout", Js.Unsafe.inject 3000) |]
                  in
                  let iid : int =
                    Js.Unsafe.meth_call Dom_html.window "requestIdleCallback"
                      [|
                        Js.Unsafe.inject
                          (Js.wrap_callback (fun _ ->
                               fast_cache_idle_id := None;
                               run_pending_fast_cache_write ()));
                        Js.Unsafe.inject opts;
                      |]
                  in
                  fast_cache_idle_id := Some iid)
                else run_pending_fast_cache_write ()))
           (Js.number_of_float 4000.0))

let flush_fast_cache () =
  match !fast_cache_pending with
  | Some d -> schedule_fast_cache_write ~immediate:true d
  | None -> ()

let clear_shell_caches_then (cb : unit -> unit) =
  try
    let caches = Js.Unsafe.get Dom_html.window (Js.string "caches") in
    if not (Js.Optdef.test caches) then cb ()
    else
      let kp = Js.Unsafe.meth_call caches "keys" [||] in
      let p2 =
        Js.Unsafe.meth_call kp "then"
          [|
            Js.Unsafe.inject
              (Js.wrap_callback (fun keys_arr ->
                   let n : int = Js.Unsafe.get keys_arr (Js.string "length") in
                   let del_ps = new%js Js.array_empty in
                   for i = 0 to n - 1 do
                     let k = Js.to_string (Js.Unsafe.get keys_arr i) in
                     if String.length k >= 14 && String.sub k 0 14 = "cocyrus-shell-"
                     then
                       let dp =
                         Js.Unsafe.meth_call caches "delete"
                           [| Js.Unsafe.inject (Js.string k) |]
                       in
                       ignore (del_ps##push dp)
                   done;
                   let promise_ctor =
                     Js.Unsafe.get Js.Unsafe.global (Js.string "Promise")
                   in
                   let all_p =
                     Js.Unsafe.meth_call promise_ctor "all"
                       [| Js.Unsafe.inject del_ps |]
                   in
                   ignore
                     (Js.Unsafe.meth_call all_p "then"
                        [| Js.Unsafe.inject (Js.wrap_callback (fun _ -> cb ())) |])));
          |]
      in
      ignore
        (Js.Unsafe.meth_call p2 "catch"
           [| Js.Unsafe.inject (Js.wrap_callback (fun _ -> cb ())) |])
  with _ -> cb ()

let default_prefs () =
  let vw = Dom_html.window##.innerWidth in
  let left_open = vw > 960 in
  let right_open = vw > 680 in
  let right_width = if vw < 900 then 260 else 300 in
  {
    theme = `Light;
    right_open;
    right_width;
    left_open;
    muted = false;
    last_page_id = None;
  }

let get_storage () = Js.Optdef.to_option Dom_html.window##.localStorage

let cancel_pending_timer () =
  (match !pending_save_timer with
  | Some tid ->
      Dom_html.window##clearTimeout tid;
      pending_save_timer := None
  | None -> ());
  match !pending_targeted_timer with
  | Some tid ->
      Dom_html.window##clearTimeout tid;
      pending_targeted_timer := None
  | None -> ()

let save_local_storage_doc (doc : Doc.t) =
  match get_storage () with
  | None -> ()
  | Some ls -> (
      try
        let payload = Codec.to_string doc in
        ls##setItem (Js.string doc_key) (Js.string payload)
      with _ -> ())

let flush_pending_save () =
  cancel_pending_timer ();
  match (!pending_full_save, !pending_targeted_save, !pending_text_edit) with
  | Some fdoc, _, text_opt -> (
      pending_full_save := None;
      pending_targeted_save := None;
      pending_text_edit := None;
      let doc = match text_opt with Some (_, tdoc) -> tdoc | None -> fdoc in
      match (!current_mode, !active_handle) with
      | (Prod_synced | Prod_offline _ | Prod_connecting), Some h ->
          let prev = Option.value !last_synced_doc ~default:Doc.empty in
          if doc != prev then (
            is_local_commit := true;
            Fun.protect
              ~finally:(fun () -> is_local_commit := false)
              (fun () ->
                Automerge_ffi.commit_doc_diff ~prev ~next:doc h;
                last_synced_doc := Some doc;
                schedule_fast_cache_write doc))
      | (Prod_synced | Prod_offline _ | Prod_connecting), None ->
          fast_boot_dirty_doc := Some doc;
          schedule_fast_cache_write doc
      | Dev_local, _ -> save_local_storage_doc doc
      | Prod_auth_required, _ -> ())
  | None, None, None -> ()
  | None, Some (page_ids, block_ids, doc), text_opt -> (
      pending_targeted_save := None;
      pending_text_edit := None;
      let block_ids =
        match text_opt with
        | Some (tbid, _) -> tbid :: block_ids
        | None -> block_ids
      in
      let doc = match text_opt with Some (_, tdoc) -> tdoc | None -> doc in
      match (!current_mode, !active_handle) with
      | (Prod_synced | Prod_offline _ | Prod_connecting), Some h ->
          let prev = Option.value !last_synced_doc ~default:Doc.empty in
          if doc != prev then (
            is_local_commit := true;
            Fun.protect
              ~finally:(fun () -> is_local_commit := false)
              (fun () ->
                Automerge_ffi.commit_targeted_diff ~prev ~next:doc ~page_ids
                  ~block_ids h;
                last_synced_doc := Some doc;
                schedule_fast_cache_write doc))
      | (Prod_synced | Prod_offline _ | Prod_connecting), None ->
          fast_boot_dirty_doc := Some doc;
          schedule_fast_cache_write doc
      | Dev_local, _ -> save_local_storage_doc doc
      | Prod_auth_required, _ -> ())
  | None, None, Some (block_id, doc) -> (
      pending_text_edit := None;
      match (!current_mode, !active_handle) with
      | (Prod_synced | Prod_offline _ | Prod_connecting), Some h -> (
          match Doc.get_block doc block_id with
          | Some blk ->
              let prev_same =
                match !last_synced_doc with
                | Some p -> p == doc
                | None -> false
              in
              if not prev_same then (
                is_local_commit := true;
                Fun.protect
                  ~finally:(fun () -> is_local_commit := false)
                  (fun () ->
                    Automerge_ffi.commit_block_content_update ~block_id
                      ~content:blk.content ~completed_at:blk.completed_at
                      ~updated_at:blk.updated_at h;
                    last_synced_doc := Some doc;
                    schedule_fast_cache_write doc))
          | None -> ())
      | (Prod_synced | Prod_offline _ | Prod_connecting), None ->
          fast_boot_dirty_doc := Some doc;
          schedule_fast_cache_write doc
      | Dev_local, _ -> save_local_storage_doc doc
      | Prod_auth_required, _ -> ())

let flush_all_for_lifecycle () =
  flush_pending_save ();
  flush_fast_cache ()

let flush_pending_save_async () =
  if
    Option.is_some !pending_text_edit
    || Option.is_some !pending_targeted_save
    || Option.is_some !pending_full_save
  then
    ignore
      (Dom_html.window##setTimeout
         (Js.wrap_callback (fun () -> flush_pending_save ()))
         (Js.number_of_float 0.0))

(* Full-diff save scheduled asynchronously right AFTER the browser paints
   (used for Undo/Redo, bulk ops, or overflowed dirty sets). *)
let save_doc_async (doc : Doc.t) =
  pending_text_edit := None;
  pending_targeted_save := None;
  pending_full_save := Some doc;
  if Option.is_some !fast_cache_pending then schedule_fast_cache_write doc;
  cancel_pending_timer ();
  pending_targeted_timer :=
    Some
      (Dom_html.window##setTimeout
         (Js.wrap_callback (fun () -> flush_pending_save ()))
         (Js.number_of_float 0.0))

(* O(1) targeted structural save scheduled right after the browser paints the
   new DOM (e.g. Enter / Backspace / Indent / Outdent / Toggle), coalescing any
   preceding pending text edit into ONE single atomic Automerge transaction! *)
let save_doc_targeted_async ~(page_ids : Doc.page_id list)
    ~(block_ids : Doc.block_id list) (doc : Doc.t) =
  if Option.is_some !pending_full_save then save_doc_async doc
  else (
    let extra_bids =
      match !pending_text_edit with
      | Some (prev_bid, _) -> [ prev_bid ]
      | None -> []
    in
    pending_text_edit := None;
    let merged_pids, merged_bids =
      match !pending_targeted_save with
      | Some (prev_pids, prev_bids, _) ->
          (page_ids @ prev_pids, block_ids @ extra_bids @ prev_bids)
      | None -> (page_ids, block_ids @ extra_bids)
    in
    pending_targeted_save := Some (merged_pids, merged_bids, doc);
    if Option.is_some !fast_cache_pending then schedule_fast_cache_write doc;
    cancel_pending_timer ();
    pending_targeted_timer :=
      Some
        (Dom_html.window##setTimeout
           (Js.wrap_callback (fun () -> flush_pending_save ()))
           (Js.number_of_float 0.0)))

(* Unified post-paint persistence entry point for ANY tracked Ops mutation. *)
let save_doc_with_dirty_async ~(dirty : Doc.dirty_set) (doc : Doc.t) =
  if
    dirty.dirty_overflow
    || Option.is_some !pending_full_save
    || (dirty.dirty_pages = [] && dirty.dirty_blocks = [])
  then save_doc_async doc
  else
    save_doc_targeted_async ~page_ids:dirty.dirty_pages
      ~block_ids:dirty.dirty_blocks doc

let save_block_edit_debounced ~(block_id : Doc.block_id) (doc : Doc.t) =
  if Option.is_some !pending_full_save then (
    pending_full_save := Some doc;
    if Option.is_some !fast_cache_pending then schedule_fast_cache_write doc)
  else
    match !pending_targeted_save with
    | Some (pids, bids, _) ->
        (* Fold keystrokes arriving right after a structural edit into the pending
           setTimeout(0) targeted commit instead of forcing a synchronous commit! *)
        pending_targeted_save := Some (pids, block_id :: bids, doc);
        if Option.is_some !fast_cache_pending then schedule_fast_cache_write doc
    | None ->
        (* If switching edited block while a previous block's edit is still queued,
           flush the previous block immediately before queuing the new one. *)
        (match !pending_text_edit with
        | Some (prev_bid, _) when prev_bid <> block_id -> flush_pending_save ()
        | _ -> ());
        pending_text_edit := Some (block_id, doc);
        (* Also push back any pending fast-cache write while actively typing *)
        if Option.is_some !fast_cache_pending then schedule_fast_cache_write doc;
        cancel_pending_timer ();
        pending_save_timer :=
          Some
            (Dom_html.window##setTimeout
               (Js.wrap_callback (fun () -> flush_pending_save ()))
               (Js.number_of_float 450.0))

let save_pomo_only (doc : Doc.t) =
  flush_pending_save ();
  match (!current_mode, !active_handle) with
  | (Prod_synced | Prod_offline _ | Prod_connecting), Some h ->
      let prev = Option.value !last_synced_doc ~default:Doc.empty in
      if doc.pomo <> prev.pomo then (
        is_local_commit := true;
        Fun.protect
          ~finally:(fun () -> is_local_commit := false)
          (fun () ->
            Automerge_ffi.commit_pomo_update ~pomo:doc.pomo h;
            last_synced_doc := Some doc;
            schedule_fast_cache_write doc))
  | (Prod_synced | Prod_offline _ | Prod_connecting), None ->
      fast_boot_dirty_doc := Some doc;
      schedule_fast_cache_write doc
  | Prod_auth_required, _ -> ()
  | Dev_local, _ -> save_local_storage_doc doc

let save_doc (doc : Doc.t) =
  (* Discard queued debounced/targeted saves without firing an extra Automerge
     transaction: commit_doc_diff from last_synced_doc -> doc includes everything
     atomically in ONE transaction! *)
  cancel_pending_timer ();
  pending_text_edit := None;
  pending_targeted_save := None;
  pending_full_save := None;
  match (!current_mode, !active_handle) with
  | (Prod_synced | Prod_offline _ | Prod_connecting), Some h ->
      let prev = Option.value !last_synced_doc ~default:Doc.empty in
      if doc != prev then (
        is_local_commit := true;
        Fun.protect
          ~finally:(fun () -> is_local_commit := false)
          (fun () ->
            Automerge_ffi.commit_doc_diff ~prev ~next:doc h;
            last_synced_doc := Some doc;
            schedule_fast_cache_write doc))
  | (Prod_synced | Prod_offline _ | Prod_connecting), None ->
      fast_boot_dirty_doc := Some doc;
      schedule_fast_cache_write doc
  | Prod_auth_required, _ ->
      (* Wait for authentication before committing any writes *)
      ()
  | Dev_local, _ -> save_local_storage_doc doc

let load_doc () : Doc.t option =
  match get_storage () with
  | None -> None
  | Some ls -> (
      match Js.Opt.to_option (ls##getItem (Js.string doc_key)) with
      | None -> None
      | Some raw -> (
          match Codec.of_string (Js.to_string raw) with
          | Ok doc -> Some doc
          | Error _ -> None))

(* All daemon URLs are relative to the page ("api/...", "sync"), so the same
   build works at http://localhost:4242/ and behind a reverse proxy at
   https://host/cocyrus/ (see deploy/nginx-purkinje.conf). *)
let fetch_text = Cycommon_web.Fetch.text

(* The WebSocket lives at <app base>/sync. Derived from the page URL rather than
   the daemon-reported wsPath so a cached offline config from an older
   deployment (e.g. wsPath "/sync" before the move under /cocyrus/) can't point
   at the wrong place. *)
let sync_ws_url () = Cycommon_web.App_base.ws_url "sync"

let save_cached_sync_config ~doc_url ~ws_path ~build_version =
  match get_storage () with
  | None -> ()
  | Some ls -> (
      try
        let json =
          `Assoc
            [
              ("docUrl", `String doc_url);
              ("wsPath", `String ws_path);
              ("buildVersion", `String build_version);
            ]
        in
        ls##setItem (Js.string sync_config_key)
          (Js.string (Yojson.Safe.to_string json))
      with _ -> ())

let load_cached_sync_config () : (string * string * string) option =
  match get_storage () with
  | None -> None
  | Some ls -> (
      match Js.Opt.to_option (ls##getItem (Js.string sync_config_key)) with
      | None -> None
      | Some raw -> (
          try
            match Yojson.Safe.from_string (Js.to_string raw) with
            | `Assoc fields -> (
                let str k d =
                  match List.assoc_opt k fields with
                  | Some (`String s) -> s
                  | _ -> d
                in
                let doc_url = str "docUrl" "" in
                let ws_path = str "wsPath" "/sync" in
                let bv = str "buildVersion" "" in
                if doc_url <> "" then Some (doc_url, ws_path, bv) else None)
            | _ -> None
          with _ -> None))

let clear_cached_sync_config () =
  match get_storage () with
  | None -> ()
  | Some ls -> ( try ls##removeItem (Js.string sync_config_key) with _ -> ())

let login_with_token (token : string) (cb : (unit, string) result -> unit) =
  let body = Yojson.Safe.to_string (`Assoc [ ("token", `String token) ]) in
  fetch_text ~method_:"POST" ~body "api/login" (function
    | Error e -> cb (Error e)
    | Ok (200, _) -> cb (Ok ())
    | Ok (429, _) ->
        cb (Error "Too many failed attempts — wait 15 minutes and try again.")
    | Ok (401, _) -> cb (Error "Invalid access token.")
    | Ok (code, _) -> cb (Error (Printf.sprintf "Login failed (HTTP %d)" code)))

let register_service_worker () = Cycommon_web.Service_worker.register ()

let parse_build_version_from_json (body : string) : string option =
  try
    match Yojson.Safe.from_string body with
    | `Assoc fields -> (
        match List.assoc_opt "buildVersion" fields with
        | Some (`String s) when s <> "" -> Some s
        | _ -> None)
    | _ -> None
  with _ -> None

let init_sync ~(on_doc : Doc.t -> unit) ~(on_status : sync_mode -> unit)
    ~(on_update_available : unit -> unit) =
  let set_mode m =
    current_mode := m;
    on_status m
  in
  let start_prod ~doc_url ~ws_path ~initial_bv ~started_offline =
    register_service_worker ();
    let build_version = Cycommon_pure.Build_version.create ~initial:initial_bv () in
    set_mode
      (if started_offline then
         Prod_offline "Offline (using local IndexedDB cache)"
       else Prod_connecting);
    let check_daemon_status () =
      fetch_text "api/status" (function
        | Ok (401, _) ->
            clear_cached_sync_config ();
            idb_clear_fast_doc ();
            set_mode Prod_auth_required
        | Ok (200, body) ->
            if !current_mode <> Prod_synced then set_mode Prod_synced;
            (match parse_build_version_from_json body with
            | Some server_bv -> (
                match Cycommon_pure.Build_version.observe build_version server_bv with
                | `Baseline ->
                    save_cached_sync_config ~doc_url ~ws_path
                      ~build_version:server_bv
                | `Changed ->
                    save_cached_sync_config ~doc_url ~ws_path
                      ~build_version:server_bv;
                    on_update_available ()
                | `Unchanged -> ())
            | None -> ())
        | _ ->
            if !current_mode = Prod_synced then
              set_mode (Prod_offline "Offline (saved locally in IndexedDB)"))
    in
    Automerge_ffi.init_browser_wasm ~wasm_url:"automerge.wasm"
      ~on_err:(fun err -> set_mode (Prod_offline err))
      ~on_ready:(fun () ->
        let ws_url = sync_ws_url () in
        let storage = Automerge_ffi.create_browser_idb_storage "cocyrus-automerge" in
        let ws_adapter = Automerge_ffi.create_browser_ws_adapter ws_url in
        let repo =
          Automerge_ffi.create_repo ~storage ~network:[ ws_adapter ]
        in
        let handle = Automerge_ffi.repo_find repo doc_url in
        Automerge_ffi.when_ready handle
          ~on_err:(fun err -> set_mode (Prod_offline err))
          ~on_ready:(fun () ->
            active_handle := Some handle;
            (* If the user already made edits during fast-boot before Automerge
               finished warming up, replay that exact CRDT diff now! *)
            (match (!fast_boot_base_doc, !fast_boot_dirty_doc) with
            | Some base, Some edited ->
                fast_boot_base_doc := None;
                fast_boot_dirty_doc := None;
                is_local_commit := true;
                Fun.protect
                  ~finally:(fun () -> is_local_commit := false)
                  (fun () ->
                    Automerge_ffi.commit_doc_diff ~prev:base ~next:edited handle)
            | _ ->
                fast_boot_base_doc := None;
                fast_boot_dirty_doc := None);
            (match Automerge_ffi.doc_of_handle handle with
            | Some d ->
                let changed =
                  match !last_synced_doc with
                  | Some prev -> prev <> d
                  | None -> true
                in
                last_synced_doc := Some d;
                schedule_fast_cache_write d;
                if changed then on_doc d
            | None -> ());
            if !current_mode = Prod_connecting then check_daemon_status ();
            Automerge_ffi.on_handle_change_patches handle (fun raw_doc patches ->
                if not !is_local_commit then
                  let inc_opt =
                    match !last_synced_doc with
                    | Some prev ->
                        Automerge_ffi.apply_patches_to_doc ~prev ~raw_doc ~patches
                    | None -> None
                  in
                  match inc_opt with
                  | Some d ->
                      let changed =
                        match !last_synced_doc with
                        | Some prev -> prev != d
                        | None -> true
                      in
                      if changed then (
                        last_synced_doc := Some d;
                        schedule_fast_cache_write d;
                        on_doc d)
                  | None -> (
                      match Automerge_ffi.doc_of_handle handle with
                      | Some d ->
                          let changed =
                            match !last_synced_doc with
                            | Some prev -> prev <> d
                            | None -> true
                          in
                          if changed then (
                            last_synced_doc := Some d;
                            schedule_fast_cache_write d;
                            on_doc d)
                      | None -> ()));
            (* Lightweight periodic health + live-reload version check *)
            ignore
              (Dom_html.window##setInterval
                 (Js.wrap_callback (fun () -> check_daemon_status ()))
                 (Js.number_of_float 4000.0));
            (* Also check immediately when returning to tab or coming back online *)
            ignore
              (Dom_html.addEventListener Dom_html.document
                 (Dom.Event.make "visibilitychange")
                 (Dom_html.handler (fun _ ->
                      let hidden : bool =
                        Js.to_bool
                          (Js.Unsafe.get Dom_html.document (Js.string "hidden"))
                      in
                      if not hidden then check_daemon_status ();
                      Js._true))
                 Js._false);
            ignore
              (Dom_html.addEventListener Dom_html.window
                 (Dom.Event.make "online")
                 (Dom_html.handler (fun _ ->
                      check_daemon_status ();
                      Js._true))
                 Js._false);
            if started_offline then check_daemon_status ()))
      ()
  in
  match load_cached_sync_config () with
  | Some (cached_doc_url, cached_ws_path, cached_bv) ->
      (* Fast-boot path:
         1. Immediately paint from local IndexedDB fast-cache using native JSON.parse (<200ms).
         2. Revalidate api/config in parallel so if the server rotated docUrl (e.g. compaction),
            we NEVER waste time loading the stale old CRDT doc from IndexedDB!
         3. Start Automerge WASM + WebSocket sync right after fast-boot has painted (1 frame + 120ms)
            so the user can tap & type immediately on mobile. *)
      let prod_started = ref false in
      let start_once ~doc_url ~ws_path ~initial_bv =
        if not !prod_started then (
          prod_started := true;
          start_prod ~doc_url ~ws_path ~initial_bv ~started_offline:false)
      in
      let schedule_cached_start () =
        ignore
          (Dom_html.window##requestAnimationFrame
             (Js.wrap_callback (fun _ ->
                  ignore
                    (Dom_html.window##setTimeout
                       (Js.wrap_callback (fun () ->
                            start_once ~doc_url:cached_doc_url
                              ~ws_path:cached_ws_path ~initial_bv:cached_bv))
                       (Js.number_of_float 120.0)))))
      in
      idb_read_fast_doc (function
        | Some cached_doc
          when Option.is_none !active_handle
               && !current_mode <> Prod_auth_required ->
            fast_boot_base_doc := Some cached_doc;
            last_synced_doc := Some cached_doc;
            on_doc cached_doc;
            schedule_cached_start ()
        | _ -> schedule_cached_start ());
      fetch_text "api/config" (function
        | Error _ ->
            if !current_mode = Prod_connecting || !current_mode = Prod_synced then
              set_mode (Prod_offline "Offline (saved locally in IndexedDB)");
            start_once ~doc_url:cached_doc_url ~ws_path:cached_ws_path
              ~initial_bv:cached_bv
        | Ok (401, _) ->
            prod_started := true;
            clear_cached_sync_config ();
            idb_clear_fast_doc ();
            set_mode Prod_auth_required
        | Ok (200, body) -> (
            try
              match Yojson.Safe.from_string body with
              | `Assoc fields ->
                  let str k d =
                    match List.assoc_opt k fields with
                    | Some (`String s) -> s
                    | _ -> d
                  in
                  let doc_url = str "docUrl" "" in
                  let ws_path = str "wsPath" cached_ws_path in
                  let bv = str "buildVersion" "" in
                  if doc_url <> "" && doc_url <> cached_doc_url then (
                    save_cached_sync_config ~doc_url ~ws_path ~build_version:bv;
                    idb_clear_fast_doc ();
                    if !prod_started then
                      Dom_html.window##.location##reload
                    else
                      start_once ~doc_url ~ws_path ~initial_bv:bv)
                  else (
                    if bv <> "" then (
                      save_cached_sync_config ~doc_url:cached_doc_url ~ws_path
                        ~build_version:bv;
                      if cached_bv <> "" && bv <> cached_bv then
                        on_update_available ()
                      else if Option.is_some !active_handle && !current_mode = Prod_connecting
                      then set_mode Prod_synced);
                    start_once ~doc_url:cached_doc_url ~ws_path
                      ~initial_bv:(if bv <> "" then bv else cached_bv))
              | _ -> ()
            with _ -> ())
        | _ -> ())
  | None ->
      fetch_text "api/config" (function
        | Error _ -> set_mode Dev_local
        | Ok (401, _) ->
            clear_cached_sync_config ();
            idb_clear_fast_doc ();
            set_mode Prod_auth_required
        | Ok (status, body) ->
            if status <> 200 then set_mode Dev_local
            else (
              try
                match Yojson.Safe.from_string body with
                | `Assoc fields ->
                    let str k d =
                      match List.assoc_opt k fields with
                      | Some (`String s) -> s
                      | _ -> d
                    in
                    let mode_s = str "mode" "" in
                    let doc_url = str "docUrl" "" in
                    let ws_path = str "wsPath" "/sync" in
                    let bv = str "buildVersion" "" in
                    if mode_s <> "prod" || doc_url = "" then set_mode Dev_local
                    else (
                      save_cached_sync_config ~doc_url ~ws_path
                        ~build_version:bv;
                      start_prod ~doc_url ~ws_path ~initial_bv:bv
                        ~started_offline:false)
                | _ -> set_mode Dev_local
              with _ -> set_mode Dev_local))

let trigger_backup_now (cb : (string, string) result -> unit) =
  match !current_mode with
  | Dev_local -> cb (Error "Backup daemon only runs in daily-driver mode (:4242)")
  | _ ->
      fetch_text ~method_:"POST" "api/backup" (function
        | Error e -> cb (Error e)
        | Ok (200, body) -> (
            try
              match Yojson.Safe.from_string body with
              | `Assoc fields ->
                  let pushed =
                    match List.assoc_opt "pushed" fields with
                    | Some (`Bool b) -> b
                    | _ -> false
                  in
                  let err =
                    match List.assoc_opt "lastGitError" fields with
                    | Some (`String s) -> Some s
                    | _ -> None
                  in
                  if pushed then cb (Ok "Backed up to ~/cocyrus-data & pushed to GitHub")
                  else
                    (match err with
                    | Some e -> cb (Ok ("Saved locally (git push: " ^ e ^ ")"))
                    | None -> cb (Ok "Saved & committed to ~/cocyrus-data"))
              | _ -> cb (Ok "Backed up to ~/cocyrus-data")
            with _ -> cb (Ok "Backed up to ~/cocyrus-data"))
        | Ok (code, _) -> cb (Error (Printf.sprintf "Backup HTTP %d" code)))

type agent_edit = {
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

type agent_edits_state = {
  unseen_count : int;
  edits : agent_edit list;
}

let parse_agent_edit_json = function
  | `Assoc fields ->
      let str k d =
        match List.assoc_opt k fields with Some (`String s) -> s | _ -> d
      in
      let str_opt k =
        match List.assoc_opt k fields with Some (`String s) -> Some s | _ -> None
      in
      let bool k d =
        match List.assoc_opt k fields with Some (`Bool b) -> b | _ -> d
      in
      let bool_opt k =
        match List.assoc_opt k fields with Some (`Bool b) -> Some b | _ -> None
      in
      let flt k d =
        match List.assoc_opt k fields with
        | Some (`Float f) -> f
        | Some (`Int i) -> float_of_int i
        | _ -> d
      in
      let str_list k =
        match List.assoc_opt k fields with
        | Some (`List xs) ->
            List.filter_map (function `String s -> Some s | _ -> None) xs
        | _ -> []
      in
      let id = str "id" "" in
      if id = "" then None
      else
        Some
          {
            id;
            timestamp = flt "timestamp" 0.0;
            tool = str "tool" "";
            action = str "action" "";
            summary = str "summary" "";
            page_id = str "pageId" "";
            page_title = str "pageTitle" "";
            block_id = str "blockId" "";
            breadcrumb = str "breadcrumb" "";
            before_content = str_opt "beforeContent";
            after_content = str_opt "afterContent";
            before_archived = bool_opt "beforeArchived";
            after_archived = bool_opt "afterArchived";
            created_block_ids = str_list "createdBlockIds";
            seen = bool "seen" false;
            reverted = bool "reverted" false;
          }
  | _ -> None

let parse_agent_edits_state_json = function
  | `Assoc fields ->
      let unseen_count =
        match List.assoc_opt "unseenCount" fields with
        | Some (`Int i) -> i
        | _ -> 0
      in
      let edits =
        match List.assoc_opt "edits" fields with
        | Some (`List xs) -> List.filter_map parse_agent_edit_json xs
        | _ -> []
      in
      Some { unseen_count; edits }
  | _ -> None

let fetch_agent_edits (cb : agent_edits_state option -> unit) =
  match !current_mode with
  | Dev_local -> cb None
  | _ ->
      fetch_text "api/agent-edits" (function
        | Ok (200, body) -> (
            try cb (parse_agent_edits_state_json (Yojson.Safe.from_string body))
            with _ -> cb None)
        | _ -> cb None)

let mark_agent_edits_seen ?id (cb : int option -> unit) =
  match !current_mode with
  | Dev_local -> cb None
  | _ ->
      let payload =
        match id with
        | Some s -> Yojson.Safe.to_string (`Assoc [ ("id", `String s) ])
        | None -> "{}"
      in
      fetch_text ~method_:"POST" ~body:payload "api/agent-edits/seen" (function
        | Ok (200, body) -> (
            try
              match Yojson.Safe.from_string body with
              | `Assoc fields -> (
                  match List.assoc_opt "unseenCount" fields with
                  | Some (`Int i) -> cb (Some i)
                  | _ -> cb (Some 0))
              | _ -> cb (Some 0)
            with _ -> cb (Some 0))
        | _ -> cb None)

let revert_agent_edit ~id
    (cb : (string * agent_edits_state option, string) result -> unit) =
  match !current_mode with
  | Dev_local -> cb (Error "Agent edits require the sync daemon")
  | _ ->
      let payload = Yojson.Safe.to_string (`Assoc [ ("id", `String id) ]) in
      fetch_text ~method_:"POST" ~body:payload "api/agent-edits/revert" (function
        | Error e -> cb (Error e)
        | Ok (200, body) -> (
            try
              match Yojson.Safe.from_string body with
              | `Assoc fields ->
                  let msg =
                    match List.assoc_opt "message" fields with
                    | Some (`String s) -> s
                    | _ -> "Reverted edit"
                  in
                  let st_opt =
                    match List.assoc_opt "edits" fields with
                    | Some j -> parse_agent_edits_state_json j
                    | None -> None
                  in
                  cb (Ok (msg, st_opt))
              | _ -> cb (Ok ("Reverted edit", None))
            with _ -> cb (Ok ("Reverted edit", None)))
        | Ok (_, body) -> (
            let err =
              try
                match Yojson.Safe.from_string body with
                | `Assoc fields -> (
                    match List.assoc_opt "message" fields with
                    | Some (`String s) when String.trim s <> "" -> s
                    | _ -> (
                        match List.assoc_opt "error" fields with
                        | Some (`String s) -> s
                        | _ -> "Failed to revert edit"))
                | _ -> "Failed to revert edit"
              with _ -> "Failed to revert edit"
            in
            cb (Error err)))

type smart_add_category = {
  cat_block_id : string;
  cat_level : int;
  cat_heading : string;
  cat_path : string;
}

type smart_add_alt = {
  alt_block_id : string;
  alt_path : string;
}

type smart_add_duplicate = {
  dup_block_id : string;
  dup_content : string;
  dup_path : string;
  dup_note : string;
}

type smart_add_preview = {
  sa_model : string;
  sa_page_id : string;
  sa_page_title : string;
  sa_parent_block_id : string;
  sa_parent_path : string;
  sa_content : string;
  sa_position : string;
  sa_reason : string;
  sa_alternatives : smart_add_alt list;
  sa_duplicate : smart_add_duplicate option;
  sa_categories : smart_add_category list;
}

type smart_add_commit_result = {
  sac_block_id : string;
  sac_page_id : string;
  sac_page_title : string;
  sac_breadcrumb : string;
  sac_content : string;
}

let json_str fields k d =
  match List.assoc_opt k fields with Some (`String s) -> s | _ -> d

let json_int fields k d =
  match List.assoc_opt k fields with Some (`Int i) -> i | _ -> d

let parse_smart_add_preview = function
  | `Assoc fields ->
      let alts =
        match List.assoc_opt "alternatives" fields with
        | Some (`List xs) ->
            List.filter_map
              (function
                | `Assoc fs ->
                    let id = json_str fs "blockId" "" in
                    if id = "" then None
                    else
                      Some
                        {
                          alt_block_id = id;
                          alt_path = json_str fs "path" id;
                        }
                | _ -> None)
              xs
        | _ -> []
      in
      let dup =
        match List.assoc_opt "duplicate" fields with
        | Some (`Assoc fs) ->
            let id = json_str fs "blockId" "" in
            if id = "" then None
            else
              Some
                {
                  dup_block_id = id;
                  dup_content = json_str fs "content" "";
                  dup_path = json_str fs "path" "";
                  dup_note = json_str fs "note" "";
                }
        | _ -> None
      in
      let cats =
        match List.assoc_opt "categories" fields with
        | Some (`List xs) ->
            List.filter_map
              (function
                | `Assoc fs ->
                    let id = json_str fs "blockId" "" in
                    if id = "" then None
                    else
                      Some
                        {
                          cat_block_id = id;
                          cat_level = json_int fs "level" 1;
                          cat_heading = json_str fs "heading" "";
                          cat_path = json_str fs "path" "";
                        }
                | _ -> None)
              xs
        | _ -> []
      in
      Some
        {
          sa_model = json_str fields "model" "";
          sa_page_id = json_str fields "pageId" "";
          sa_page_title = json_str fields "pageTitle" "Long-Term Todos";
          sa_parent_block_id = json_str fields "parentBlockId" "";
          sa_parent_path = json_str fields "parentPath" "";
          sa_content = json_str fields "content" "";
          sa_position = json_str fields "position" "bottom";
          sa_reason = json_str fields "reason" "";
          sa_alternatives = alts;
          sa_duplicate = dup;
          sa_categories = cats;
        }
  | _ -> None

let extract_error_msg body fallback =
  try
    match Yojson.Safe.from_string body with
    | `Assoc fields -> json_str fields "error" fallback
    | _ -> fallback
  with _ -> fallback

let smart_add_preview ~text (cb : (smart_add_preview, string) result -> unit) =
  match !current_mode with
  | Dev_local -> cb (Error "Smart Add requires the cocyrus sync daemon")
  | _ ->
      let payload = Yojson.Safe.to_string (`Assoc [ ("text", `String text) ]) in
      fetch_text ~method_:"POST" ~body:payload "api/ai/smart-add/preview"
        (function
          | Error e -> cb (Error e)
          | Ok (200, body) -> (
              try
                match parse_smart_add_preview (Yojson.Safe.from_string body) with
                | Some p -> cb (Ok p)
                | None -> cb (Error "Invalid preview response from daemon")
              with _ -> cb (Error "Failed parsing preview response"))
          | Ok (code, body) ->
              cb
                (Error
                   (extract_error_msg body
                      (Printf.sprintf "Smart Add HTTP %d" code))))

let smart_add_commit ~parent_block_id ~content ~position ~reason
    (cb : (smart_add_commit_result, string) result -> unit) =
  match !current_mode with
  | Dev_local -> cb (Error "Smart Add requires the cocyrus sync daemon")
  | _ ->
      let payload =
        Yojson.Safe.to_string
          (`Assoc
            [
              ("parentBlockId", `String parent_block_id);
              ("content", `String content);
              ("position", `String position);
              ("reason", `String reason);
            ])
      in
      fetch_text ~method_:"POST" ~body:payload "api/ai/smart-add/commit"
        (function
          | Error e -> cb (Error e)
          | Ok (200, body) -> (
              try
                match Yojson.Safe.from_string body with
                | `Assoc fields ->
                    cb
                      (Ok
                         {
                           sac_block_id = json_str fields "blockId" "";
                           sac_page_id = json_str fields "pageId" "";
                           sac_page_title =
                             json_str fields "pageTitle" "Long-Term Todos";
                           sac_breadcrumb = json_str fields "breadcrumb" "";
                           sac_content = json_str fields "content" content;
                         })
                | _ -> cb (Error "Invalid commit response")
              with _ -> cb (Error "Failed parsing commit response"))
          | Ok (code, body) ->
              cb
                (Error
                   (extract_error_msg body
                      (Printf.sprintf "Smart Add commit HTTP %d" code))))

type mcp_connected_app = {
  mca_token_id : string;
  mca_client_id : string;
  mca_client_name : string;
  mca_created_at : float;
}

type mcp_info = {
  mcp_token : string;
  mcp_auth_required : bool;
  mcp_has_separate_token : bool;
  mcp_ai_configured : bool;
  mcp_ai_model : string;
  mcp_connected_apps : mcp_connected_app list;
}

let parse_connected_apps fields =
  match List.assoc_opt "connectedApps" fields with
  | Some (`List xs) ->
      List.filter_map
        (function
          | `Assoc fs ->
              let tid = json_str fs "tokenId" "" in
              if tid = "" then None
              else
                let flt k =
                  match List.assoc_opt k fs with
                  | Some (`Float f) -> f
                  | Some (`Int i) -> float_of_int i
                  | _ -> 0.0
                in
                Some
                  {
                    mca_token_id = tid;
                    mca_client_id = json_str fs "clientId" "";
                    mca_client_name = json_str fs "clientName" "MCP App";
                    mca_created_at = flt "createdAt";
                  }
          | _ -> None)
        xs
  | _ -> []

let fetch_mcp_info (cb : mcp_info option -> unit) =
  match !current_mode with
  | Dev_local -> cb None
  | _ ->
      fetch_text "api/mcp-info" (function
        | Ok (200, body) -> (
            try
              match Yojson.Safe.from_string body with
              | `Assoc fields ->
                  let bool k d =
                    match List.assoc_opt k fields with
                    | Some (`Bool b) -> b
                    | _ -> d
                  in
                  cb
                    (Some
                       {
                         mcp_token = json_str fields "token" "";
                         mcp_auth_required = bool "authRequired" false;
                         mcp_has_separate_token =
                           bool "hasSeparateMcpToken" false;
                         mcp_ai_configured = bool "aiConfigured" false;
                         mcp_ai_model = json_str fields "aiModel" "";
                         mcp_connected_apps = parse_connected_apps fields;
                       })
              | _ -> cb None
            with _ -> cb None)
        | _ -> cb None)

let revoke_mcp_app ~token_id (cb : (mcp_connected_app list, string) result -> unit) =
  match !current_mode with
  | Dev_local -> cb (Error "Requires sync daemon")
  | _ ->
      let payload =
        Yojson.Safe.to_string (`Assoc [ ("tokenId", `String token_id) ])
      in
      fetch_text ~method_:"POST" ~body:payload "api/mcp-clients/revoke"
        (function
          | Error e -> cb (Error e)
          | Ok (200, body) -> (
              try
                match Yojson.Safe.from_string body with
                | `Assoc fields -> cb (Ok (parse_connected_apps fields))
                | _ -> cb (Ok [])
              with _ -> cb (Ok []))
          | Ok (code, _) -> cb (Error (Printf.sprintf "HTTP %d" code)))

let clear_local_doc_cache () =
  match get_storage () with
  | None -> ()
  | Some ls -> ( try ls##removeItem (Js.string doc_key) with _ -> ())

(* Dev-sandbox helper: if a local gitignored web/.dev-snapshot.json file exists
   and hasn't been loaded into this browser yet (tracked by its byte length),
   load it into localStorage so localhost:8765 can mirror your real graph safely. *)
let load_dev_snapshot_if_needed (cb : Doc.t option -> unit) =
  fetch_text ".dev-snapshot.json" (function
    | Ok (200, body) when String.length body > 20 ->
        let sig_key = "cocyrus:dev-snapshot-sig:v1" in
        let sig_val = Printf.sprintf "%d:%s" (String.length body) (String.sub body 0 20) in
        let already =
          match get_storage () with
          | Some ls -> (
              match Js.Opt.to_option (ls##getItem (Js.string sig_key)) with
              | Some s -> Js.to_string s = sig_val
              | None -> false)
          | None -> false
        in
        if already then cb None
        else (
          match Codec.of_string body with
          | Ok doc ->
              (match get_storage () with
              | Some ls -> (
                  try
                    ls##setItem (Js.string doc_key) (Js.string (Codec.to_string doc));
                    ls##setItem (Js.string sig_key) (Js.string sig_val)
                  with _ -> ())
              | None -> ());
              cb (Some doc)
          | Error _ -> cb None)
    | _ -> cb None)

let save_prefs (p : ui_prefs) =
  match get_storage () with
  | None -> ()
  | Some ls -> (
      try
        let json =
          `Assoc
            [
              ("theme", `String (match p.theme with `Dark -> "dark" | `Light -> "light"));
              ("right_open", `Bool p.right_open);
              ("right_width", `Int p.right_width);
              ("left_open", `Bool p.left_open);
              ("muted", `Bool p.muted);
              ( "last_page_id",
                match p.last_page_id with Some id -> `String id | None -> `Null );
            ]
        in
        ls##setItem (Js.string prefs_key) (Js.string (Yojson.Safe.to_string json))
      with _ -> ())

let load_prefs () : ui_prefs =
  let defaults = default_prefs () in
  match get_storage () with
  | None -> defaults
  | Some ls -> (
      match Js.Opt.to_option (ls##getItem (Js.string prefs_key)) with
      | None -> defaults
      | Some raw -> (
          try
            match Yojson.Safe.from_string (Js.to_string raw) with
            | `Assoc fields ->
                let theme =
                  match List.assoc_opt "theme" fields with
                  | Some (`String "dark") -> `Dark
                  | _ -> `Light
                in
                let bool_f k d =
                  match List.assoc_opt k fields with Some (`Bool b) -> b | _ -> d
                in
                let int_f k d =
                  match List.assoc_opt k fields with Some (`Int i) -> i | _ -> d
                in
                let last_page_id =
                  match List.assoc_opt "last_page_id" fields with
                  | Some (`String s) when s <> "" -> Some s
                  | _ -> None
                in
                {
                  theme;
                  right_open = bool_f "right_open" defaults.right_open;
                  right_width = max 180 (min 3000 (int_f "right_width" defaults.right_width));
                  left_open = bool_f "left_open" defaults.left_open;
                  muted = bool_f "muted" defaults.muted;
                  last_page_id;
                }
            | _ -> defaults
          with _ -> defaults))

(* Upload a clipboard/pasted image File/Blob:
   - In Prod mode: POST binary bytes to relative "api/media" (stored content-addressed
     in ~/cocyrus-data/media/ and backed up to git; returns "api/media/<hash>.<ext>").
   - In Dev sandbox (no daemon): encode as inline data URL so local testing works too. *)
let upload_image (file : Js.Unsafe.any) (cb : (string, string) result -> unit) =
  let mime =
    try
      let t = Js.to_string (Js.Unsafe.get file (Js.string "type")) in
      if String.trim t <> "" then t else "image/png"
    with _ -> "image/png"
  in
  let read_as_data_url () =
    try
      let fr_ctor = Js.Unsafe.get Js.Unsafe.global (Js.string "FileReader") in
      let fr = Js.Unsafe.new_obj fr_ctor [||] in
      Js.Unsafe.set fr (Js.string "onload")
        (Js.wrap_callback (fun _ ->
             try
               let res = Js.to_string (Js.Unsafe.get fr (Js.string "result")) in
               if res <> "" then cb (Ok res)
               else cb (Error "Could not read image")
             with _ -> cb (Error "Could not read image")));
      Js.Unsafe.set fr (Js.string "onerror")
        (Js.wrap_callback (fun _ -> cb (Error "Failed to read image")));
      ignore (Js.Unsafe.meth_call fr "readAsDataURL" [| file |])
    with _ -> cb (Error "FileReader unavailable")
  in
  match !current_mode with
  | Dev_local -> read_as_data_url ()
  | Prod_auth_required -> cb (Error "Sign in to upload images")
  | _ -> (
      try
        let opts =
          Js.Unsafe.obj
            [|
              ("method", Js.Unsafe.inject (Js.string "POST"));
              ("credentials", Js.Unsafe.inject (Js.string "same-origin"));
              ( "headers",
                Js.Unsafe.inject
                  (Js.Unsafe.obj
                     [| ("Content-Type", Js.Unsafe.inject (Js.string mime)) |]) );
              ("body", file);
            |]
        in
        let p =
          Js.Unsafe.meth_call Dom_html.window "fetch"
            [| Js.Unsafe.inject (Js.string "api/media"); Js.Unsafe.inject opts |]
        in
        let p2 =
          Js.Unsafe.meth_call p "then"
            [|
              Js.Unsafe.inject
                (Js.wrap_callback (fun resp ->
                     let status : int =
                       Js.Unsafe.get resp (Js.string "status")
                     in
                     let tp = Js.Unsafe.meth_call resp "text" [||] in
                     ignore
                       (Js.Unsafe.meth_call tp "then"
                          [|
                            Js.Unsafe.inject
                              (Js.wrap_callback (fun body_js ->
                                   let body = Js.to_string body_js in
                                   if status = 200 then (
                                     try
                                       match Yojson.Safe.from_string body with
                                       | `Assoc fields -> (
                                           match List.assoc_opt "url" fields with
                                           | Some (`String u) when u <> "" ->
                                               cb (Ok u)
                                           | _ ->
                                               cb (Error "Invalid media response"))
                                       | _ -> cb (Error "Invalid media response")
                                     with _ -> cb (Error "Invalid media response"))
                                   else if status = 401 then
                                     cb (Error "Sign in required to upload image")
                                   else if status = 413 then
                                     cb (Error "Image exceeds 20 MB limit")
                                   else if status = 415 then
                                     cb (Error "Unsupported image format")
                                   else
                                     cb
                                       (Error
                                          (Printf.sprintf
                                             "Image upload failed (HTTP %d)"
                                             status))));
                          |])));
            |]
        in
        ignore
          (Js.Unsafe.meth_call p2 "catch"
             [|
               Js.Unsafe.inject
                 (Js.wrap_callback (fun _ ->
                      cb (Error "Image upload failed (offline?)")));
             |])
      with _ -> cb (Error "Image upload unavailable"))

(* ---------- Gmail Integration Client API ---------- *)

type mail_send_as = {
  sa_email : string;
  sa_display_name : string;
  sa_is_default : bool;
  sa_is_primary : bool;
}

type mail_status = {
  ms_configured : bool;
  ms_connected : bool;
  ms_client_id_preview : string;
  ms_email : string;
  ms_send_as : mail_send_as list;
  ms_last_sync_at : float;
  ms_total_inbox_estimate : int;
  ms_redirect_uri : string;
  ms_syncing : bool;
  ms_sync_phase : string;
  ms_synced_count : int;
  ms_total_count : int;
  ms_last_error : string option;
  ms_pubsub_topic : string;
  ms_push_webhook_url : string;
  ms_watch_expiration : float;
  ms_watch_active : bool;
  ms_last_push_at : float;
  ms_watch_error : string option;
}

let parse_mail_send_as_json = function
  | `Assoc fs ->
      let s k = match List.assoc_opt k fs with Some (`String v) -> v | _ -> "" in
      let b k = match List.assoc_opt k fs with Some (`Bool v) -> v | _ -> false in
      let email = s "email" in
      if email = "" then None
      else
        Some
          {
            sa_email = email;
            sa_display_name = s "displayName";
            sa_is_default = b "isDefault";
            sa_is_primary = b "isPrimary";
          }
  | _ -> None

let parse_mail_status_json = function
  | `Assoc fs ->
      let s k = match List.assoc_opt k fs with Some (`String v) -> v | _ -> "" in
      let b k = match List.assoc_opt k fs with Some (`Bool v) -> v | _ -> false in
      let i k =
        match List.assoc_opt k fs with
        | Some (`Int v) -> v
        | Some (`Float f) -> int_of_float f
        | _ -> 0
      in
      let f k =
        match List.assoc_opt k fs with
        | Some (`Float v) -> v
        | Some (`Int v) -> float_of_int v
        | Some (`Intlit str) -> (try float_of_string str with _ -> 0.0)
        | _ -> 0.0
      in
      let sa =
        match List.assoc_opt "sendAs" fs with
        | Some (`List xs) -> List.filter_map parse_mail_send_as_json xs
        | _ -> []
      in
      let last_err =
        match List.assoc_opt "lastError" fs with
        | Some (`String e) when String.trim e <> "" -> Some e
        | _ -> None
      in
      let watch_err =
        match List.assoc_opt "watchError" fs with
        | Some (`String e) when String.trim e <> "" -> Some e
        | _ -> None
      in
      Some
        {
          ms_configured = b "configured";
          ms_connected = b "connected";
          ms_client_id_preview = s "clientIdPreview";
          ms_email = s "email";
          ms_send_as = sa;
          ms_last_sync_at = f "lastSyncAt";
          ms_total_inbox_estimate = i "totalInboxEstimate";
          ms_redirect_uri = s "redirectUri";
          ms_syncing = b "syncing";
          ms_sync_phase = s "syncPhase";
          ms_synced_count = i "syncedCount";
          ms_total_count = i "totalCount";
          ms_last_error = last_err;
          ms_pubsub_topic = s "pubsubTopic";
          ms_push_webhook_url = s "pushWebhookUrl";
          ms_watch_expiration = f "watchExpiration";
          ms_watch_active = b "watchActive";
          ms_last_push_at = f "lastPushAt";
          ms_watch_error = watch_err;
        }
  | _ -> None

let extract_api_err body fallback =
  try
    match Yojson.Safe.from_string body with
    | `Assoc fs -> (
        match List.assoc_opt "error" fs with
        | Some (`String e) when String.trim e <> "" -> e
        | _ -> fallback)
    | _ -> fallback
  with _ -> fallback

let fetch_mail_status (cb : mail_status option -> unit) =
  match !current_mode with
  | Dev_local -> cb None
  | _ ->
      fetch_text "api/mail/status" (function
        | Ok (200, body) -> (
            try cb (parse_mail_status_json (Yojson.Safe.from_string body))
            with _ -> cb None)
        | _ -> cb None)

let save_mail_config ~client_id ~client_secret
    (cb : (mail_status, string) result -> unit) =
  let payload =
    Yojson.Safe.to_string
      (`Assoc
        [
          ("clientId", `String client_id);
          ("clientSecret", `String client_secret);
        ])
  in
  fetch_text ~method_:"POST" ~body:payload "api/mail/config" (function
    | Error e -> cb (Error e)
    | Ok (200, body) -> (
        try
          match parse_mail_status_json (Yojson.Safe.from_string body) with
          | Some st -> cb (Ok st)
          | None -> cb (Error "Invalid mail config response")
        with _ -> cb (Error "Invalid mail config response"))
    | Ok (_, body) -> cb (Error (extract_api_err body "Failed saving Gmail config")))

let save_mail_push_config ~pubsub_topic
    (cb : (mail_status, string * mail_status option) result -> unit) =
  let payload =
    Yojson.Safe.to_string (`Assoc [ ("pubsubTopic", `String pubsub_topic) ])
  in
  fetch_text ~method_:"POST" ~body:payload "api/mail/push/config" (function
    | Error e -> cb (Error (e, None))
    | Ok (200, body) -> (
        try
          match parse_mail_status_json (Yojson.Safe.from_string body) with
          | Some st -> cb (Ok st)
          | None -> cb (Error ("Invalid push config response", None))
        with _ -> cb (Error ("Invalid push config response", None)))
    | Ok (_, body) ->
        let st_opt =
          try
            match Yojson.Safe.from_string body with
            | `Assoc fs -> (
                match List.assoc_opt "status" fs with
                | Some sj -> parse_mail_status_json sj
                | None -> None)
            | _ -> None
          with _ -> None
        in
        cb (Error (extract_api_err body "Failed saving Push config", st_opt)))

let start_mail_oauth (cb : (string, string) result -> unit) =
  fetch_text ~method_:"POST" ~body:"{}" "api/mail/oauth/start" (function
    | Error e -> cb (Error e)
    | Ok (200, body) -> (
        try
          match Yojson.Safe.from_string body with
          | `Assoc fs -> (
              match List.assoc_opt "authUrl" fs with
              | Some (`String u) when u <> "" -> cb (Ok u)
              | _ -> cb (Error "Missing authUrl"))
          | _ -> cb (Error "Invalid OAuth start response")
        with _ -> cb (Error "Invalid OAuth start response"))
    | Ok (_, body) -> cb (Error (extract_api_err body "Could not start Gmail OAuth")))

let disconnect_mail ~clear_credentials
    (cb : (mail_status, string) result -> unit) =
  let payload =
    Yojson.Safe.to_string
      (`Assoc [ ("clearCredentials", `Bool clear_credentials) ])
  in
  fetch_text ~method_:"POST" ~body:payload "api/mail/disconnect" (function
    | Error e -> cb (Error e)
    | Ok (200, body) -> (
        try
          match parse_mail_status_json (Yojson.Safe.from_string body) with
          | Some st -> cb (Ok st)
          | None -> cb (Error "Invalid disconnect response")
        with _ -> cb (Error "Invalid disconnect response"))
    | Ok (_, body) -> cb (Error (extract_api_err body "Failed to disconnect Gmail")))

let trigger_mail_sync ~full (cb : (mail_status, string) result -> unit) =
  let payload = Yojson.Safe.to_string (`Assoc [ ("full", `Bool full) ]) in
  fetch_text ~method_:"POST" ~body:payload "api/mail/sync" (function
    | Error e -> cb (Error e)
    | Ok ((200 | 202), body) -> (
        try
          match parse_mail_status_json (Yojson.Safe.from_string body) with
          | Some st -> cb (Ok st)
          | None -> cb (Error "Invalid sync response")
        with _ -> cb (Error "Invalid sync response"))
    | Ok (_, body) -> cb (Error (extract_api_err body "Failed to trigger sync")))

let send_mail_draft ~draft_block_id ~from_addr ~to_addrs ~cc_addrs ~subject
    ~body ~thread_id ~in_reply_to ~references
    (cb : (string, string) result -> unit) =
  let payload =
    Yojson.Safe.to_string
      (`Assoc
        [
          ("draftBlockId", `String draft_block_id);
          ("from", `String from_addr);
          ("to", `String to_addrs);
          ("cc", `String cc_addrs);
          ("subject", `String subject);
          ("body", `String body);
          ("threadId", `String thread_id);
          ("inReplyTo", `String in_reply_to);
          ("references", `String references);
        ])
  in
  fetch_text ~method_:"POST" ~body:payload "api/mail/send" (function
    | Error e -> cb (Error e)
    | Ok (200, _) -> cb (Ok "Email sent")
    | Ok (_, body) -> cb (Error (extract_api_err body "Failed to send email")))
