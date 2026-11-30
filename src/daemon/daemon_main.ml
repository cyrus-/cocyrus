(* cocyrus local Automerge CRDT sync daemon, static app server, bidirectional
   Markdown mirror, and automatic git/GitHub backup engine — written in OCaml
   and compiled to Node.js via js_of_ocaml. *)

open Js_of_ocaml
open Cocyrus_core
open Cocyrus_sync
open Node_ffi

let default_gitignore =
  {|# Automerge local binary chunk storage (rebuilt from snapshot.json on new machines)
crdt/
# Rolling daily binary/json local snapshots
backups/
# Machine-local Automerge document URL pointer
.cocyrus-meta.json
# Raw Roam exports (large, not tracked in backup repo)
roam-*.json
roam-*.zip
.DS_Store
*.tmp
*.swp
|}

let default_agents_md =
  {|# cocyrus Data Directory — Guide for AI Agents & Editors

This folder is the live bidirectional filesystem mirror of **cocyrus** (synced via Automerge CRDT).

## Structure

- `pages/Long-Term Todos.md` — Categorized long-term todo list (`## Professional Popcorn`, `## Deep Work`, `## Personal Projects`, `## Personal & Errands`, etc.).
- `pages/daily/YYYY-MM-DD.md` — Daily note dashboards.
- `pages/templates/Daily Template.md` — Template automatically applied to new days.
- `pages/<Page Title>.md` — Normal wiki pages.
- `snapshot.json` — Full lossless JSON snapshot (used for disaster recovery and bootstrapping new machines).

## Editing Guidelines

- Every page is a 2-space indented Markdown bullet outline (`- ...`).
- **Any edit you save to `pages/**/*.md` is automatically reconciled into Automerge within ~300ms and live-synced to open cocyrus browser tabs.**
- Supported inline syntax:
  - Tasks: `TODO ...`, `DOING ...`, `DONE ...`
  - Mark for Today's dashboard: append `#today`
  - Pomodoro timer: append `{{pomo:25}}` (or `15`, `50`, etc.)
  - Headings: `## Category Name`
  - Wiki links & tags: `[[Page Title]]`, `#tag`
  - Live filtered transclusion: `{{query: under:"Deep Work" #today}}`
- Preserve existing wording where possible when toggling `TODO` <-> `DONE` or adding `#today` so block IDs and completed Pomodoro counts remain intact.
|}

let mime_type_of_path p =
  let lc = String.lowercase_ascii p in
  let ends suf =
    let sl = String.length lc and pl = String.length suf in
    sl >= pl && String.sub lc (sl - pl) pl = suf
  in
  if ends ".html" then "text/html; charset=utf-8"
  else if ends ".js" || ends ".mjs" then "application/javascript; charset=utf-8"
  else if ends ".css" then "text/css; charset=utf-8"
  else if ends ".wasm" then "application/wasm"
  else if ends ".json" then "application/json; charset=utf-8"
  else if ends ".webmanifest" then "application/manifest+json; charset=utf-8"
  else if ends ".svg" then "image/svg+xml"
  else if ends ".png" then "image/png"
  else if ends ".ico" then "image/x-icon"
  else "application/octet-stream"

let send_json ?(extra_headers = []) res status (json : Yojson.Safe.t) =
  let body = Yojson.Safe.to_string json in
  let base =
    [
      ("Content-Type", Js.Unsafe.inject (Js.string "application/json; charset=utf-8"));
      ("Cache-Control", Js.Unsafe.inject (Js.string "no-store"));
    ]
  in
  let extra =
    List.map (fun (k, v) -> (k, Js.Unsafe.inject (Js.string v))) extra_headers
  in
  let hdrs = Js.Unsafe.obj (Array.of_list (base @ extra)) in
  ignore (Js.Unsafe.meth_call res "writeHead" [| Js.Unsafe.inject status; Js.Unsafe.inject hdrs |]);
  ignore (Js.Unsafe.meth_call res "end" [| Js.Unsafe.inject (Js.string body) |])

let get_req_header req (name_lc : string) : string =
  try
    let hdrs = Js.Unsafe.get req (Js.string "headers") in
    let v = Js.Unsafe.get hdrs (Js.string name_lc) in
    if Js.Optdef.test v && Js.Opt.test v then
      Js.to_string (Js.Unsafe.coerce v)
    else ""
  with _ -> ""

let parse_cookie_value (cookie_hdr : string) (name : string) : string option =
  let parts = String.split_on_char ';' cookie_hdr in
  let prefix = name ^ "=" in
  let plen = String.length prefix in
  List.find_map
    (fun part ->
      let t = String.trim part in
      if String.length t >= plen && String.sub t 0 plen = prefix then
        Some (String.trim (String.sub t plen (String.length t - plen)))
      else None)
    parts

let client_ip_of_req req : string =
  let xri = String.trim (get_req_header req "x-real-ip") in
  if xri <> "" then xri
  else
    let xff = String.trim (get_req_header req "x-forwarded-for") in
    if xff <> "" then
      match String.split_on_char ',' xff with
      | first :: _ -> String.trim first
      | [] -> "unknown"
    else
      try
        let sock = Js.Unsafe.get req (Js.string "socket") in
        let addr = Js.Unsafe.get sock (Js.string "remoteAddress") in
        if Js.Optdef.test addr && Js.Opt.test addr then
          Js.to_string (Js.Unsafe.coerce addr)
        else "unknown"
      with _ -> "unknown"

let send_text res status content_type body =
  let hdrs =
    Js.Unsafe.obj
      [|
        ("Content-Type", Js.Unsafe.inject (Js.string content_type));
        ("Cache-Control", Js.Unsafe.inject (Js.string "no-cache"));
      |]
  in
  ignore (Js.Unsafe.meth_call res "writeHead" [| Js.Unsafe.inject status; Js.Unsafe.inject hdrs |]);
  ignore (Js.Unsafe.meth_call res "end" [| Js.Unsafe.inject (Js.string body) |])

let send_buffer res status content_type buf =
  let hdrs =
    Js.Unsafe.obj
      [|
        ("Content-Type", Js.Unsafe.inject (Js.string content_type));
        ("Cache-Control", Js.Unsafe.inject (Js.string "no-store"));
      |]
  in
  ignore (Js.Unsafe.meth_call res "writeHead" [| Js.Unsafe.inject status; Js.Unsafe.inject hdrs |]);
  ignore (Js.Unsafe.meth_call res "end" [| buf |])

let read_request_body req (cb : string -> unit) =
  let chunks : string list ref = ref [] in
  ignore
    (Js.Unsafe.meth_call req "on"
       [|
         Js.Unsafe.inject (Js.string "data");
         Js.Unsafe.inject
           (Js.wrap_callback (fun chunk ->
                let s : Js.js_string Js.t =
                  Js.Unsafe.meth_call chunk "toString"
                    [| Js.Unsafe.inject (Js.string "utf8") |]
                in
                chunks := Js.to_string s :: !chunks));
       |]);
  ignore
    (Js.Unsafe.meth_call req "on"
       [|
         Js.Unsafe.inject (Js.string "end");
         Js.Unsafe.inject
           (Js.wrap_callback (fun () ->
                cb (String.concat "" (List.rev !chunks))));
       |])

let read_meta_doc_url meta_path : string option =
  match read_file_utf8 meta_path with
  | None -> None
  | Some raw -> (
      try
        match Yojson.Safe.from_string raw with
        | `Assoc fields -> (
            match List.assoc_opt "docUrl" fields with
            | Some (`String s) when s <> "" -> Some s
            | _ -> None)
        | _ -> None
      with _ -> None)

let write_meta_doc_url meta_path doc_url =
  let json = `Assoc [ ("docUrl", `String doc_url) ] in
  write_file_atomic_utf8 meta_path (Yojson.Safe.pretty_to_string json ^ "\n")

let resolve_app_dir () =
  let configured =
    match env_opt "COCYRUS_APP_DIR" with
    | Some d -> d
    | None -> path_join [ homedir (); ".cocyrus"; "app" ]
  in
  if exists_sync (path_join [ configured; "index.html" ]) then configured
  else path_join [ repo_root (); "web" ]

let main () =
  let host = env_default "COCYRUS_HOST" "127.0.0.1" in
  let port = env_int "COCYRUS_PORT" 4242 in
  let data_dir =
    match env_opt "COCYRUS_DATA_DIR" with
    | Some d -> d
    | None -> path_join [ homedir (); "cocyrus-data" ]
  in
  let app_dir = resolve_app_dir () in
  let git_commit_secs = max 15 (env_int "COCYRUS_GIT_COMMIT_SECS" 300) in
  let git_push_secs = max 30 (env_int "COCYRUS_GIT_PUSH_SECS" 900) in
  let git_enabled =
    String.lowercase_ascii (env_default "COCYRUS_GIT_ENABLED" "true") <> "false"
  in
  let auth_token = String.trim (env_default "COCYRUS_AUTH_TOKEN" "") in
  let auth_enabled = auth_token <> "" in
  let expected_token_hash =
    if auth_enabled then sha256_hex auth_token else ""
  in
  let expected_cookie_val =
    if auth_enabled then
      hmac_sha256_hex ~key:auth_token ~msg:"cocyrus-session-v1"
    else ""
  in
  let force_secure_cookie =
    String.lowercase_ascii (env_default "COCYRUS_COOKIE_SECURE" "false") = "true"
  in
  let login_failures : (string, int * float) Hashtbl.t = Hashtbl.create 32 in
  let is_rate_limited ip =
    let now = now_ms () in
    match Hashtbl.find_opt login_failures ip with
    | Some (cnt, started) when now -. started < 900_000.0 && cnt >= 8 -> true
    | Some (_, started) when now -. started >= 900_000.0 ->
        Hashtbl.remove login_failures ip;
        false
    | _ -> false
  in
  let record_login_failure ip =
    let now = now_ms () in
    match Hashtbl.find_opt login_failures ip with
    | Some (cnt, started) when now -. started < 900_000.0 ->
        Hashtbl.replace login_failures ip (cnt + 1, started)
    | _ -> Hashtbl.replace login_failures ip (1, now)
  in
  let is_authorized req =
    if not auth_enabled then true
    else
      let cookie_ok =
        match parse_cookie_value (get_req_header req "cookie") "cocyrus_auth" with
        | Some v -> timing_safe_equal_hex v expected_cookie_val
        | None -> false
      in
      if cookie_ok then true
      else
        let auth_hdr = String.trim (get_req_header req "authorization") in
        let alen = String.length auth_hdr in
        if alen > 7 && String.lowercase_ascii (String.sub auth_hdr 0 7) = "bearer "
        then
          let cand = String.trim (String.sub auth_hdr 7 (alen - 7)) in
          timing_safe_equal_hex (sha256_hex cand) expected_token_hash
        else false
  in
  let send_unauth res =
    send_json res 401
      (`Assoc [ ("ok", `Bool false); ("authRequired", `Bool true) ])
  in

  let crdt_dir = path_join [ data_dir; "crdt" ] in
  let pages_dir = path_join [ data_dir; "pages" ] in
  let backups_dir = path_join [ data_dir; "backups" ] in
  let meta_path = path_join [ data_dir; ".cocyrus-meta.json" ] in
  let snapshot_path = path_join [ data_dir; "snapshot.json" ] in

  (* 1. Ensure data directory structure & helper docs exist *)
  mkdir_p crdt_dir;
  mkdir_p (path_join [ pages_dir; "daily" ]);
  mkdir_p (path_join [ pages_dir; "templates" ]);
  mkdir_p backups_dir;
  let gi_path = path_join [ data_dir; ".gitignore" ] in
  if not (exists_sync gi_path) then
    write_file_atomic_utf8 gi_path default_gitignore;
  let agents_path = path_join [ data_dir; "AGENTS.md" ] in
  if not (exists_sync agents_path) then
    write_file_atomic_utf8 agents_path default_agents_md;

  (* 2. Start Automerge Repo + WebSocket server adapter *)
  let wss = create_wss () in
  let ws_adapter = create_ws_server_adapter wss in
  let storage = create_nodefs_storage crdt_dir in
  let repo = Automerge_ffi.create_repo ~storage ~network:[ ws_adapter ] in

  (* Runtime telemetry & loop-suppression state *)
  let last_doc : Doc.t ref = ref Doc.empty in
  let last_written_md : (string, string) Hashtbl.t = Hashtbl.create 32 in
  let suppress_watch_until : (string, float) Hashtbl.t = Hashtbl.create 32 in
  let dirty_for_git = ref false in
  let needs_git_push = ref false in
  let git_busy = ref false in
  let last_daily_backup_iso = ref "" in
  let last_sync_at = ref 0.0 in
  let last_git_commit_at = ref 0.0 in
  let last_git_push_at = ref 0.0 in
  let last_git_error : string option ref = ref None in
  let flush_timer : Js.Unsafe.any option ref = ref None in

  let write_daily_backup (h : Automerge_ffi.doc_handle) (doc : Doc.t) ~force =
    let iso = Date.to_iso (today_date ()) in
    if force || !last_daily_backup_iso <> iso then (
      last_daily_backup_iso := iso;
      let jpath = path_join [ backups_dir; Printf.sprintf "cocyrus-%s.json" iso ] in
      write_file_atomic_utf8 jpath (Codec.to_pretty_string doc ^ "\n");
      match Automerge_ffi.save_binary h with
      | Some bin ->
          let bpath =
            path_join [ backups_dir; Printf.sprintf "cocyrus-%s.automerge" iso ]
          in
          write_file_atomic_bytes bpath bin
      | None -> ())
  in

  let flush_to_disk (h : Automerge_ffi.doc_handle) ~force_backup =
    match Automerge_ffi.doc_of_handle h with
    | None -> ()
    | Some doc ->
        let prev = !last_doc in
        let content_unchanged =
          (not force_backup)
          && (not (Doc.StringMap.is_empty prev.pages))
          && prev.pages = doc.pages
          && prev.blocks = doc.blocks
          && prev.settings = doc.settings
          && exists_sync snapshot_path
        in
        last_doc := doc;
        last_sync_at := now_ms ();
        if not content_unchanged then (
          (* Atomic snapshot.json *)
          write_file_atomic_utf8 snapshot_path (Codec.to_pretty_string doc ^ "\n");
          (* Export clean Markdown mirror, writing only changed pages *)
          let exported = Markdown.export_all_pages doc in
          let current_rels = Hashtbl.create 32 in
          let now = now_ms () in
          List.iter
            (fun (rel, md) ->
              Hashtbl.replace current_rels rel ();
              let full = path_join [ pages_dir; rel ] in
              let changed =
                match Hashtbl.find_opt last_written_md rel with
                | Some prev_md -> prev_md <> md || not (exists_sync full)
                | None -> (
                    match read_file_utf8 full with
                    | Some disk -> disk <> md
                    | None -> true)
              in
              if changed then (
                Hashtbl.replace last_written_md rel md;
                Hashtbl.replace suppress_watch_until rel (now +. 1200.0);
                write_file_atomic_utf8 full md)
              else Hashtbl.replace last_written_md rel md)
            exported;
          (* Remove stale mirrored files for deleted pages *)
          let to_remove = ref [] in
          Hashtbl.iter
            (fun rel _ ->
              if not (Hashtbl.mem current_rels rel) then to_remove := rel :: !to_remove)
            last_written_md;
          List.iter
            (fun rel ->
              Hashtbl.remove last_written_md rel;
              unlink_if_exists (path_join [ pages_dir; rel ]))
            !to_remove;
          write_daily_backup h doc ~force:force_backup;
          dirty_for_git := true)
  in

  let schedule_flush (h : Automerge_ffi.doc_handle) =
    (match !flush_timer with
    | Some t -> clear_timeout t
    | None -> ());
    flush_timer :=
      Some
        (set_timeout 180 (fun () ->
             flush_timer := None;
             flush_to_disk h ~force_backup:false))
  in

  (* Git helpers: init, commit, push — completely non-blocking & offline-safe *)
  let ensure_git_repo cb =
    if not git_enabled then cb ()
    else if exists_sync (path_join [ data_dir; ".git" ]) then cb ()
    else
      exec_file ~cwd:data_dir "git" [ "init"; "-b"; "main" ] (fun res ->
          (match res with
          | Ok _ -> log_info ("Initialized git backup repo in " ^ data_dir)
          | Error e -> log_err ("git init failed: " ^ e));
          cb ())
  in

  let run_git_push cb =
    if (not git_enabled) || !git_busy then cb false
    else (
      git_busy := true;
      exec_file ~cwd:data_dir "git" [ "remote"; "get-url"; "origin" ] (function
        | Error _ ->
            git_busy := false;
            cb false
        | Ok _ ->
            exec_file ~cwd:data_dir "git" [ "push"; "-u"; "origin"; "main" ]
              (function
                | Ok _ ->
                    git_busy := false;
                    needs_git_push := false;
                    last_git_push_at := now_ms ();
                    last_git_error := None;
                    log_info "Pushed backup commit(s) to GitHub origin/main";
                    cb true
                | Error e ->
                    git_busy := false;
                    last_git_error := Some ("git push: " ^ e);
                    log_err ("git push failed (will retry): " ^ e);
                    cb false)))
  in

  let run_git_commit ~and_push cb =
    if (not git_enabled) || !git_busy then cb false
    else (
      git_busy := true;
      exec_file ~cwd:data_dir "git"
        [ "add"; "-A"; "pages"; "snapshot.json"; "AGENTS.md"; ".gitignore" ]
        (function
          | Error e ->
              git_busy := false;
              last_git_error := Some ("git add: " ^ e);
              cb false
          | Ok _ ->
              exec_file ~cwd:data_dir "git" [ "status"; "--porcelain" ]
                (function
                  | Error e ->
                      git_busy := false;
                      last_git_error := Some ("git status: " ^ e);
                      cb false
                  | Ok out when String.trim out = "" ->
                      git_busy := false;
                      dirty_for_git := false;
                      if and_push then run_git_push cb else cb false
                  | Ok _ ->
                      let msg =
                        "cocyrus auto-backup " ^ format_timestamp_hm ()
                      in
                      exec_file ~cwd:data_dir "git" [ "commit"; "-m"; msg ]
                        (function
                          | Ok _ ->
                              git_busy := false;
                              dirty_for_git := false;
                              needs_git_push := true;
                              last_git_commit_at := now_ms ();
                              last_git_error := None;
                              log_info ("Committed backup: " ^ msg);
                              if and_push then run_git_push cb else cb true
                          | Error e ->
                              git_busy := false;
                              last_git_error := Some ("git commit: " ^ e);
                              log_err ("git commit failed: " ^ e);
                              cb false))))
  in

  (* Hydrate from snapshot.json / pages/*.md on a brand-new machine, or seed *)
  let build_bootstrap_doc () : Doc.t =
    let from_snap =
      match read_file_utf8 snapshot_path with
      | Some raw -> (
          match Codec.of_string raw with
          | Ok d when not (Doc.StringMap.is_empty d.pages) ->
              log_info "Hydrating Automerge doc from existing snapshot.json";
              Some d
          | _ -> None)
      | None -> None
    in
    match from_snap with
    | Some d -> d
    | None ->
        let md_files = list_files_recursive pages_dir in
        if md_files <> [] then (
          log_info "Hydrating Automerge doc from existing pages/*.md";
          let now = now_ms () in
          List.fold_left
            (fun acc full ->
              let rel =
                Markdown.normalize_rel_path
                  (path_relative ~from:pages_dir ~to_:full)
              in
              match read_file_utf8 full with
              | Some md -> Markdown.reconcile_page_md ~now acc ~rel_path:rel ~md
              | None -> acc)
            Doc.empty md_files)
        else (
          log_info "Initializing fresh seeded cocyrus workspace";
          Seed.create_initial_doc ~today:(today_date ()) ~now:(now_ms ()))
  in

  let finish_startup (h : Automerge_ffi.doc_handle) =
    let doc_url = Automerge_ffi.handle_url h in
    write_meta_doc_url meta_path doc_url;
    (* Ensure Automerge doc has valid schema (hydrate if newly created) *)
    (match Automerge_ffi.doc_of_handle h with
    | Some d when not (Doc.StringMap.is_empty d.pages) ->
        last_doc := d;
        log_info
          (Printf.sprintf "Loaded Automerge doc %s (%d pages, %d blocks)" doc_url
             (Doc.StringMap.cardinal d.pages)
             (Doc.StringMap.cardinal d.blocks))
    | _ ->
        let initial = build_bootstrap_doc () in
        Automerge_ffi.hydrate_handle h initial;
        last_doc := initial;
        log_info
          (Printf.sprintf "Created & hydrated Automerge doc %s (%d pages, %d blocks)"
             doc_url
             (Doc.StringMap.cardinal initial.pages)
             (Doc.StringMap.cardinal initial.blocks)));

    flush_to_disk h ~force_backup:false;

    (* Listen for Automerge changes (from browser tabs or other peers) *)
    Automerge_ffi.on_handle_change h (fun () -> schedule_flush h);

    (* Watch pages/**/*.md for external edits by AI agents or text editors *)
    ignore
      (watch_dir pages_dir ~on_change:(fun full_path ->
           let rel =
             Markdown.normalize_rel_path
               (path_relative ~from:pages_dir ~to_:full_path)
           in
           match Markdown.kind_and_title_of_rel_path rel with
           | None -> ()
           | Some _ ->
               let now = now_ms () in
               let suppressed =
                 match Hashtbl.find_opt suppress_watch_until rel with
                 | Some until_ts -> now < until_ts
                 | None -> false
               in
               if not suppressed then
                 match read_file_utf8 full_path with
                 | None -> ()
                 | Some md ->
                     let unchanged =
                       match Hashtbl.find_opt last_written_md rel with
                       | Some prev -> prev = md
                       | None -> false
                     in
                     if not unchanged then (
                       let cur =
                         Option.value (Automerge_ffi.doc_of_handle h)
                           ~default:!last_doc
                       in
                       let next =
                         Markdown.reconcile_page_md ~now cur ~rel_path:rel ~md
                       in
                       if next <> cur then (
                         Hashtbl.replace last_written_md rel md;
                         Hashtbl.replace suppress_watch_until rel (now +. 1200.0);
                         Automerge_ffi.commit_doc_diff ~prev:cur ~next h;
                         log_info
                           (Printf.sprintf
                              "Synced external Markdown edit (%s) -> Automerge"
                              rel)))));

    (* Initialize git repo + periodic auto-commit & auto-push *)
    ensure_git_repo (fun () ->
        if git_enabled then (
          run_git_commit ~and_push:false (fun _ -> ());
          ignore
            (set_interval (git_commit_secs * 1000) (fun () ->
                 if !dirty_for_git then
                   run_git_commit ~and_push:false (fun _ -> ())));
          ignore
            (set_interval (git_push_secs * 1000) (fun () ->
                 if !dirty_for_git then
                   run_git_commit ~and_push:true (fun _ -> ())
                 else if !needs_git_push then run_git_push (fun _ -> ())))));

    let compute_build_version () =
      let m f = int_of_float (file_mtime_ms (path_join [ app_dir; f ])) in
      Printf.sprintf "%d-%d-%d" (m "cocyrus.js") (m "styles.css") (m "index.html")
    in

    (* Start HTTP + WebSocket server *)
    let server =
      Js.Unsafe.meth_call (http_mod ()) "createServer"
        [|
          Js.Unsafe.inject
            (Js.wrap_callback (fun req res ->
                 let method_ =
                   String.uppercase_ascii
                     (Js.to_string (Js.Unsafe.get req (Js.string "method")))
                 in
                 let raw_url =
                   Js.to_string (Js.Unsafe.get req (Js.string "url"))
                 in
                 let pathname =
                   match String.index_opt raw_url '?' with
                   | Some i -> String.sub raw_url 0 i
                   | None -> raw_url
                 in
                 match (method_, pathname) with
                 | "POST", "/api/login" ->
                     if not auth_enabled then
                       send_json res 200 (`Assoc [ ("ok", `Bool true) ])
                     else
                       let ip = client_ip_of_req req in
                       if is_rate_limited ip then
                         send_json res 429
                           (`Assoc
                             [
                               ("ok", `Bool false);
                               ("error", `String "Too many failed login attempts. Try again in 15 minutes.");
                             ])
                       else
                         read_request_body req (fun body ->
                             let cand =
                               try
                                 match Yojson.Safe.from_string body with
                                 | `Assoc fields -> (
                                     match List.assoc_opt "token" fields with
                                     | Some (`String s) -> String.trim s
                                     | _ -> "")
                                 | _ -> ""
                               with _ -> ""
                             in
                             if
                               cand <> ""
                               && timing_safe_equal_hex (sha256_hex cand)
                                    expected_token_hash
                             then (
                               Hashtbl.remove login_failures ip;
                               let is_https =
                                 force_secure_cookie
                                 || String.lowercase_ascii
                                      (get_req_header req "x-forwarded-proto")
                                    = "https"
                               in
                               let cookie =
                                 Printf.sprintf
                                   "cocyrus_auth=%s; HttpOnly; SameSite=Strict; Path=/; Max-Age=31536000%s"
                                   expected_cookie_val
                                   (if is_https then "; Secure" else "")
                               in
                               send_json ~extra_headers:[ ("Set-Cookie", cookie) ]
                                 res 200 (`Assoc [ ("ok", `Bool true) ]))
                             else (
                               record_login_failure ip;
                               send_json res 401
                                 (`Assoc
                                   [
                                     ("ok", `Bool false);
                                     ("error", `String "Invalid access token");
                                   ])))
                 | "POST", "/api/logout" ->
                     send_json
                       ~extra_headers:
                         [
                           ( "Set-Cookie",
                             "cocyrus_auth=; HttpOnly; SameSite=Strict; Path=/; Max-Age=0"
                           );
                         ]
                       res 200 (`Assoc [ ("ok", `Bool true) ])
                 | "GET", "/api/config" ->
                     if not (is_authorized req) then send_unauth res
                     else
                       send_json res 200
                         (`Assoc
                           [
                             ("mode", `String "prod");
                             ("docUrl", `String doc_url);
                             ("wsPath", `String "/sync");
                             ("dataDir", `String data_dir);
                             ("buildVersion", `String (compute_build_version ()));
                           ])
                 | "GET", "/api/status" ->
                     if not (is_authorized req) then send_unauth res
                     else
                       let d = !last_doc in
                       send_json res 200
                         (`Assoc
                           [
                             ("ok", `Bool true);
                             ("mode", `String "prod");
                             ("docUrl", `String doc_url);
                             ("buildVersion", `String (compute_build_version ()));
                             ("dataDir", `String data_dir);
                             ("appDir", `String app_dir);
                             ("pages", `Int (Doc.StringMap.cardinal d.pages));
                             ("blocks", `Int (Doc.StringMap.cardinal d.blocks));
                             ("wsClients", `Int (wss_client_count wss));
                             ("lastSyncAt", `Float !last_sync_at);
                             ("lastGitCommitAt", `Float !last_git_commit_at);
                             ("lastGitPushAt", `Float !last_git_push_at);
                             ( "lastGitError",
                               match !last_git_error with
                               | Some e -> `String e
                               | None -> `Null );
                           ])
                 | "POST", "/api/backup" ->
                     if not (is_authorized req) then send_unauth res
                     else (
                       flush_to_disk h ~force_backup:true;
                       run_git_commit ~and_push:true (fun pushed ->
                           send_json res 200
                             (`Assoc
                               [
                                 ("ok", `Bool true);
                                 ("pushed", `Bool pushed);
                                 ("lastGitCommitAt", `Float !last_git_commit_at);
                                 ("lastGitPushAt", `Float !last_git_push_at);
                                 ( "lastGitError",
                                   match !last_git_error with
                                   | Some e -> `String e
                                   | None -> `Null );
                               ])))
                 | "POST", "/api/import" ->
                     if not (is_authorized req) then send_unauth res
                     else
                       read_request_body req (fun body ->
                           let parsed_res =
                             if Roam.is_roam_json_string body then
                               Result.map fst
                                 (Roam.of_string ~now:(now_ms ()) body)
                             else Codec.of_string body
                           in
                           match parsed_res with
                           | Error err ->
                               send_json res 400
                                 (`Assoc [ ("ok", `Bool false); ("error", `String err) ])
                           | Ok imported ->
                               let cur =
                                 Option.value (Automerge_ffi.doc_of_handle h)
                                   ~default:!last_doc
                               in
                               (* Always save a pre-import safety backup first! *)
                               let ts = int_of_float (now_ms () /. 1000.0) in
                               let safe_path =
                                 path_join
                                   [
                                     backups_dir;
                                     Printf.sprintf "pre-import-%d.json" ts;
                                   ]
                               in
                               write_file_atomic_utf8 safe_path
                                 (Codec.to_pretty_string cur ^ "\n");
                               (* Full-graph replace in a single Automerge transaction (fast even for 20k+ blocks!) *)
                               Automerge_ffi.hydrate_handle h imported;
                               flush_to_disk h ~force_backup:true;
                               log_info
                                 (Printf.sprintf
                                    "Imported snapshot (%d pages, %d blocks); pre-import backup saved"
                                    (Doc.StringMap.cardinal imported.pages)
                                    (Doc.StringMap.cardinal imported.blocks));
                               send_json res 200
                                 (`Assoc
                                   [
                                     ("ok", `Bool true);
                                     ("pages", `Int (Doc.StringMap.cardinal imported.pages));
                                     ("blocks", `Int (Doc.StringMap.cardinal imported.blocks));
                                   ]))
                 | ("GET" | "HEAD"), p ->
                     let clean =
                       if p = "/" || p = "" then "index.html"
                       else Markdown.normalize_rel_path p
                     in
                     if String.contains clean '\\' || Doc.contains_ci ~needle:".." clean
                     then send_text res 403 "text/plain" "Forbidden"
                     else
                       let target = path_resolve [ app_dir; clean ] in
                       let root_prefix = path_resolve [ app_dir ] in
                       if
                         not
                           (String.length target >= String.length root_prefix
                           && String.sub target 0 (String.length root_prefix)
                              = root_prefix)
                       then send_text res 403 "text/plain" "Forbidden"
                       else (
                         match read_file_buffer target with
                         | Some buf ->
                             if method_ = "HEAD" then
                               send_text res 200 (mime_type_of_path target) ""
                             else send_buffer res 200 (mime_type_of_path target) buf
                         | None -> send_text res 404 "text/plain" "Not found")
                 | _ -> send_text res 405 "text/plain" "Method not allowed"));
        |]
    in

    (* Handle WebSocket upgrades on /sync — enforce auth BEFORE upgrading! *)
    ignore
      (Js.Unsafe.meth_call server "on"
         [|
           Js.Unsafe.inject (Js.string "upgrade");
           Js.Unsafe.inject
             (Js.wrap_callback (fun req socket head ->
                  let url = Js.to_string (Js.Unsafe.get req (Js.string "url")) in
                  if
                    url = "/sync"
                    || (String.length url >= 6 && String.sub url 0 6 = "/sync?")
                  then (
                    if not (is_authorized req) then (
                      ignore
                        (Js.Unsafe.meth_call socket "write"
                           [|
                             Js.Unsafe.inject
                               (Js.string
                                  "HTTP/1.1 401 Unauthorized\r\nConnection: close\r\n\r\n");
                           |]);
                      ignore (Js.Unsafe.meth_call socket "destroy" [||]))
                    else
                      ignore
                        (Js.Unsafe.meth_call wss "handleUpgrade"
                           [|
                             req;
                             socket;
                             head;
                             Js.Unsafe.inject
                               (Js.wrap_callback (fun ws ->
                                    ignore
                                      (Js.Unsafe.meth_call wss "emit"
                                         [|
                                           Js.Unsafe.inject (Js.string "connection");
                                           ws;
                                           req;
                                         |])));
                           |]))
                  else ignore (Js.Unsafe.meth_call socket "destroy" [||])));
         |]);

    ignore
      (Js.Unsafe.meth_call server "listen"
         [|
           Js.Unsafe.inject port;
           Js.Unsafe.inject (Js.string host);
           Js.Unsafe.inject
             (Js.wrap_callback (fun () ->
                  log_info
                    (Printf.sprintf "Serving cocyrus at http://%s:%d (app: %s, auth: %s)"
                       host port app_dir
                       (if auth_enabled then "enabled" else "localhost-open"));
                  log_info
                    (Printf.sprintf "Data dir: %s | Automerge doc: %s" data_dir
                       doc_url)));
         |]);

    let shutdown sig_name () =
      log_info ("Received " ^ sig_name ^ ", flushing data before exit...");
      flush_to_disk h ~force_backup:false;
      process_exit 0
    in
    on_process_signal "SIGINT" (shutdown "SIGINT");
    on_process_signal "SIGTERM" (shutdown "SIGTERM")
  in

  (* Load existing Automerge doc or create & hydrate a fresh one *)
  match read_meta_doc_url meta_path with
  | Some existing_url ->
      let h = Automerge_ffi.repo_find repo existing_url in
      Automerge_ffi.when_ready h
        ~on_ready:(fun () -> finish_startup h)
        ~on_err:(fun err ->
          log_err
            ("Saved docUrl unavailable (" ^ err
           ^ "); bootstrapping fresh Automerge doc from snapshot.json");
          let h2 = Automerge_ffi.repo_create repo in
          finish_startup h2)
  | None ->
      let h = Automerge_ffi.repo_create repo in
      finish_startup h

let () = main ()
