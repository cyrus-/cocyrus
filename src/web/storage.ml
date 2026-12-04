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
let is_local_commit : bool ref = ref false
let pending_text_edit : (Doc.block_id * Doc.t) option ref = ref None
let pending_save_timer : Dom_html.timeout_id option ref = ref None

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
  match !pending_save_timer with
  | Some tid ->
      Dom_html.window##clearTimeout tid;
      pending_save_timer := None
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
  match !pending_text_edit with
  | None -> ()
  | Some (block_id, doc) -> (
      pending_text_edit := None;
      match (!current_mode, !active_handle) with
      | (Prod_synced | Prod_offline _), Some h -> (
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
                      ~content:blk.content ~updated_at:blk.updated_at h;
                    last_synced_doc := Some doc))
          | None -> ())
      | Dev_local, _ -> save_local_storage_doc doc
      | _ -> ())

let flush_pending_save_async () =
  if Option.is_some !pending_text_edit then
    ignore
      (Dom_html.window##setTimeout
         (Js.wrap_callback (fun () -> flush_pending_save ()))
         (Js.number_of_float 0.0))

let save_block_edit_debounced ~(block_id : Doc.block_id) (doc : Doc.t) =
  (* If switching edited block while a previous block's edit is still queued,
     flush the previous block immediately before queuing the new one. *)
  (match !pending_text_edit with
  | Some (prev_bid, _) when prev_bid <> block_id -> flush_pending_save ()
  | _ -> ());
  pending_text_edit := Some (block_id, doc);
  cancel_pending_timer ();
  pending_save_timer :=
    Some
      (Dom_html.window##setTimeout
         (Js.wrap_callback (fun () -> flush_pending_save ()))
         (Js.number_of_float 250.0))

let save_pomo_only (doc : Doc.t) =
  flush_pending_save ();
  match (!current_mode, !active_handle) with
  | (Prod_synced | Prod_offline _), Some h ->
      let prev = Option.value !last_synced_doc ~default:Doc.empty in
      if doc.pomo <> prev.pomo then (
        is_local_commit := true;
        Fun.protect
          ~finally:(fun () -> is_local_commit := false)
          (fun () ->
            Automerge_ffi.commit_pomo_update ~pomo:doc.pomo h;
            last_synced_doc := Some doc))
  | (Prod_connecting | Prod_auth_required), _ -> ()
  | Dev_local, _ | _, None -> save_local_storage_doc doc

let save_doc (doc : Doc.t) =
  flush_pending_save ();
  match (!current_mode, !active_handle) with
  | (Prod_synced | Prod_offline _), Some h ->
      let prev = Option.value !last_synced_doc ~default:Doc.empty in
      if doc != prev then (
        is_local_commit := true;
        Fun.protect
          ~finally:(fun () -> is_local_commit := false)
          (fun () ->
            Automerge_ffi.commit_doc_diff ~prev ~next:doc h;
            last_synced_doc := Some doc))
  | (Prod_connecting | Prod_auth_required), _ ->
      (* Wait for canonical Automerge doc before committing any writes *)
      ()
  | Dev_local, _ | _, None -> save_local_storage_doc doc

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
            (match Automerge_ffi.doc_of_handle handle with
            | Some d ->
                last_synced_doc := Some d;
                on_doc d
            | None -> ());
            if not started_offline then set_mode Prod_synced;
            Automerge_ffi.on_handle_change handle (fun () ->
                if not !is_local_commit then
                  match Automerge_ffi.doc_of_handle handle with
                  | Some d ->
                      let changed =
                        match !last_synced_doc with
                        | Some prev -> prev <> d
                        | None -> true
                      in
                      if changed then (
                        last_synced_doc := Some d;
                        on_doc d)
                  | None -> ());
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
  fetch_text "api/config" (function
    | Error _ -> (
        (* Network unavailable (e.g. Android offline or Mac asleep):
           if we previously connected to a Prod daemon, boot from IndexedDB! *)
        match load_cached_sync_config () with
        | Some (doc_url, ws_path, cached_bv) ->
            start_prod ~doc_url ~ws_path ~initial_bv:cached_bv
              ~started_offline:true
        | None -> set_mode Dev_local)
    | Ok (401, _) ->
        clear_cached_sync_config ();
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
                  save_cached_sync_config ~doc_url ~ws_path ~build_version:bv;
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
