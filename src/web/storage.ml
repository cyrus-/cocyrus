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

type sync_mode =
  | Dev_local
  | Prod_connecting
  | Prod_synced
  | Prod_offline of string

type ui_prefs = {
  theme : [ `Light | `Dark ];
  right_open : bool;
  right_width : int;
  left_open : bool;
  muted : bool;
}

let current_mode : sync_mode ref = ref Dev_local
let active_handle : Automerge_ffi.doc_handle option ref = ref None
let last_synced_doc : Doc.t option ref = ref None
let is_local_commit : bool ref = ref false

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
  }

let get_storage () = Js.Optdef.to_option Dom_html.window##.localStorage

let save_doc (doc : Doc.t) =
  match (!current_mode, !active_handle) with
  | (Prod_synced | Prod_offline _), Some h ->
      let prev = Option.value !last_synced_doc ~default:Doc.empty in
      if doc <> prev then (
        is_local_commit := true;
        Fun.protect
          ~finally:(fun () -> is_local_commit := false)
          (fun () ->
            Automerge_ffi.commit_doc_diff ~prev ~next:doc h;
            last_synced_doc := Some doc))
  | Prod_connecting, _ ->
      (* Wait for canonical Automerge doc before committing any writes *)
      ()
  | Dev_local, _ | _, None -> (
      match get_storage () with
      | None -> ()
      | Some ls -> (
          try
            let payload = Codec.to_string doc in
            ls##setItem (Js.string doc_key) (Js.string payload)
          with _ -> ()))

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

let fetch_text ?(method_ = "GET") ?body (url : string)
    (cb : (int * string, string) result -> unit) =
  try
    let opts_fields =
      [ ("method", Js.Unsafe.inject (Js.string method_)) ]
      @
      match body with
      | Some b ->
          let hdrs =
            Js.Unsafe.obj
              [| ("Content-Type", Js.Unsafe.inject (Js.string "application/json")) |]
          in
          [
            ("headers", Js.Unsafe.inject hdrs);
            ("body", Js.Unsafe.inject (Js.string b));
          ]
      | None -> []
    in
    let opts = Js.Unsafe.obj (Array.of_list opts_fields) in
    let p =
      Js.Unsafe.fun_call
        (Js.Unsafe.get Js.Unsafe.global (Js.string "fetch"))
        [| Js.Unsafe.inject (Js.string url); Js.Unsafe.inject opts |]
    in
    Automerge_ffi.promise_then p
      ~on_ok:(fun resp ->
        let status : int = Js.Unsafe.get resp (Js.string "status") in
        let tp = Js.Unsafe.meth_call resp "text" [||] in
        Automerge_ffi.promise_then tp
          ~on_ok:(fun txt -> cb (Ok (status, Js.to_string (Js.Unsafe.coerce txt))))
          ~on_err:(fun e -> cb (Error e)))
      ~on_err:(fun e -> cb (Error e))
  with _ -> cb (Error "fetch unavailable")

let build_ws_url (ws_path : string) =
  let loc = Dom_html.window##.location in
  let proto = Js.to_string loc##.protocol in
  let host = Js.to_string loc##.host in
  let ws_proto = if proto = "https:" then "wss:" else "ws:" in
  ws_proto ^ "//" ^ host ^ ws_path

let init_sync ~(on_doc : Doc.t -> unit) ~(on_status : sync_mode -> unit) =
  let set_mode m =
    current_mode := m;
    on_status m
  in
  fetch_text "/api/config" (function
    | Error _ -> set_mode Dev_local
    | Ok (status, body) ->
        if status <> 200 then set_mode Dev_local
        else (
          try
            match Yojson.Safe.from_string body with
            | `Assoc fields -> (
                let mode_s =
                  match List.assoc_opt "mode" fields with
                  | Some (`String s) -> s
                  | _ -> ""
                in
                let doc_url =
                  match List.assoc_opt "docUrl" fields with
                  | Some (`String s) -> s
                  | _ -> ""
                in
                let ws_path =
                  match List.assoc_opt "wsPath" fields with
                  | Some (`String s) -> s
                  | _ -> "/sync"
                in
                if mode_s <> "prod" || doc_url = "" then set_mode Dev_local
                else (
                  set_mode Prod_connecting;
                  Automerge_ffi.init_browser_wasm ~wasm_url:"automerge.wasm"
                    ~on_err:(fun err -> set_mode (Prod_offline err))
                    ~on_ready:(fun () ->
                      let ws_url = build_ws_url ws_path in
                      let storage = Automerge_ffi.create_browser_idb_storage () in
                      let ws_adapter =
                        Automerge_ffi.create_browser_ws_adapter ws_url
                      in
                      let repo =
                        Automerge_ffi.create_repo ~storage
                          ~network:[ ws_adapter ]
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
                          set_mode Prod_synced;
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
                          (* Periodic lightweight daemon health check *)
                          ignore
                            (Dom_html.window##setInterval
                               (Js.wrap_callback (fun () ->
                                    fetch_text "/api/status" (function
                                      | Ok (200, _) ->
                                          if !current_mode <> Prod_synced then
                                            set_mode Prod_synced
                                      | _ ->
                                          set_mode
                                            (Prod_offline
                                               "Daemon disconnected (saved in IndexedDB)"))))
                               (Js.number_of_float 12000.0))))
                    ()))
            | _ -> set_mode Dev_local
          with _ -> set_mode Dev_local))

let trigger_backup_now (cb : (string, string) result -> unit) =
  match !current_mode with
  | Dev_local -> cb (Error "Backup daemon only runs in daily-driver mode (:4242)")
  | _ ->
      fetch_text ~method_:"POST" "/api/backup" (function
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
                {
                  theme;
                  right_open = bool_f "right_open" defaults.right_open;
                  right_width = max 210 (min 3000 (int_f "right_width" defaults.right_width));
                  left_open = bool_f "left_open" defaults.left_open;
                  muted = bool_f "muted" defaults.muted;
                }
            | _ -> defaults
          with _ -> defaults))
