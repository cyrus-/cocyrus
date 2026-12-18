(* cocyrus local Automerge CRDT sync daemon, static app server, bidirectional
   Markdown mirror, and automatic git/GitHub backup engine — written in OCaml
   and compiled to Node.js via js_of_ocaml. *)

open Js_of_ocaml
open Cocyrus_core
open Cocyrus_sync
open Node_ffi
module Http = Cycommon_node.Http
module Auth = Cycommon_node.Auth
module Static = Cycommon_node.Static
module Sync_server = Cycommon_node.Sync_server

let default_gitignore =
  {|# Automerge local binary chunk storage (rebuilt from snapshot.json on new machines)
crdt/
# Rolling daily binary/json local snapshots
backups/
# Machine-local Automerge document URL pointer
.cocyrus-meta.json
# Local hybrid search index, cached ONNX embedding models, agent edit log & OAuth tokens
search.db
search.db-wal
search.db-shm
models/
agent-edits.json
mcp-oauth.json
mcp-idempotency.json
mcp-ui-secret
mcp-tools-fingerprint
gmail-oauth.json
mail-cache/
# Raw Roam exports (large, not tracked in backup repo)
roam-*.json
roam-*.zip
.DS_Store
*.tmp
*.swp
|}

let ensure_gitignore_entries gi_path entries =
  let cur = Option.value (read_file_utf8 gi_path) ~default:"" in
  let lines =
    String.split_on_char '\n' cur |> List.map String.trim
  in
  let missing =
    List.filter (fun e -> not (List.mem e lines)) entries
  in
  if missing <> [] then (
    let sep =
      if cur = "" || cur.[String.length cur - 1] = '\n' then "" else "\n"
    in
    let extra =
      "# Local search index, embedding models & agent edit log\n"
      ^ String.concat "\n" missing ^ "\n"
    in
    write_file_atomic_utf8 gi_path (cur ^ sep ^ extra))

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

let max_media_bytes = 20 * 1024 * 1024

let ext_of_image_mime (raw_ct : string) : (string * string) option =
  let base =
    match String.split_on_char ';' raw_ct with
    | h :: _ -> String.lowercase_ascii (String.trim h)
    | [] -> ""
  in
  match base with
  | "image/png" -> Some (".png", "image/png")
  | "image/jpeg" | "image/jpg" -> Some (".jpg", "image/jpeg")
  | "image/webp" -> Some (".webp", "image/webp")
  | "image/gif" -> Some (".gif", "image/gif")
  | "image/avif" -> Some (".avif", "image/avif")
  | _ -> None

let mime_of_media_filename (name : string) : string option =
  let len = String.length name in
  let ok_chars =
    len >= 5 && len <= 128
    && not (String.contains name '/' || String.contains name '\\')
    && name.[0] <> '.'
    && String.for_all
         (fun c ->
           (c >= 'a' && c <= 'z')
           || (c >= '0' && c <= '9')
           || c = '.' || c = '-' || c = '_')
         name
  in
  if not ok_chars then None
  else
    let ends_with suf =
      let sl = String.length suf in
      len > sl && String.sub name (len - sl) sl = suf
    in
    if ends_with ".png" then Some "image/png"
    else if ends_with ".jpg" || ends_with ".jpeg" then Some "image/jpeg"
    else if ends_with ".webp" then Some "image/webp"
    else if ends_with ".gif" then Some "image/gif"
    else if ends_with ".avif" then Some "image/avif"
    else None

let sha256_hex_buffer (buf : Js.Unsafe.any) : string =
  let h =
    Js.Unsafe.meth_call (crypto_mod ()) "createHash"
      [| Js.Unsafe.inject (Js.string "sha256") |]
  in
  ignore (Js.Unsafe.meth_call h "update" [| buf |]);
  Js.to_string
    (Js.Unsafe.meth_call h "digest" [| Js.Unsafe.inject (Js.string "hex") |])

let read_body_buffer ~max_bytes (req : Http.req)
    (cb : (Js.Unsafe.any, [ `Too_large | `Error of string ]) result -> unit) =
  let chunks = new%js Js.array_empty in
  let total = ref 0 in
  let done_ = ref false in
  let finish r =
    if not !done_ then (
      done_ := true;
      cb r)
  in
  let buffer_ctor = Js.Unsafe.get Js.Unsafe.global (Js.string "Buffer") in
  ignore
    (Js.Unsafe.meth_call req "on"
       [|
         Js.Unsafe.inject (Js.string "data");
         Js.Unsafe.inject
           (Js.wrap_callback (fun chunk ->
                if not !done_ then (
                  let b =
                    if
                      Js.to_bool
                        (Js.Unsafe.meth_call buffer_ctor "isBuffer" [| chunk |])
                    then chunk
                    else
                      Js.Unsafe.meth_call buffer_ctor "from" [| chunk |]
                  in
                  let clen : int = Js.Unsafe.get b (Js.string "length") in
                  total := !total + clen;
                  if !total > max_bytes then finish (Error `Too_large)
                  else ignore (chunks##push b))));
       |]);
  ignore
    (Js.Unsafe.meth_call req "on"
       [|
         Js.Unsafe.inject (Js.string "end");
         Js.Unsafe.inject
           (Js.wrap_callback (fun () ->
                if not !done_ then
                  let merged =
                    Js.Unsafe.meth_call buffer_ctor "concat"
                      [| Js.Unsafe.inject chunks |]
                  in
                  finish (Ok merged)));
       |]);
  ignore
    (Js.Unsafe.meth_call req "on"
       [|
         Js.Unsafe.inject (Js.string "error");
         Js.Unsafe.inject
           (Js.wrap_callback (fun err ->
                let msg =
                  try Js.to_string (Js.Unsafe.get err (Js.string "message"))
                  with _ -> "stream error"
                in
                finish (Error (`Error msg))));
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
  let auth =
    Auth.create ~cookie_name:"cocyrus_auth" ~session_label:"cocyrus-session-v1"
      ~force_secure_cookie:
        (String.lowercase_ascii (env_default "COCYRUS_COOKIE_SECURE" "false") = "true")
      ~token:auth_token
      ()
  in
  let auth_enabled = Auth.enabled auth in
  let is_authorized = Auth.is_authorized auth in
  let send_unauth = Auth.send_unauthorized in
  let mcp_token = String.trim (env_default "COCYRUS_MCP_TOKEN" "") in
  let is_mcp_authorized (req : Http.req) =
    if is_authorized req then true
    else if mcp_token = "" then false
    else
      let hdr = String.trim (Http.header req "authorization") in
      let prefix = "Bearer " in
      let plen = String.length prefix in
      String.length hdr > plen
      && String.lowercase_ascii (String.sub hdr 0 plen) = "bearer "
      && String.trim (String.sub hdr plen (String.length hdr - plen)) = mcp_token
  in

  let crdt_dir = path_join [ data_dir; "crdt" ] in
  let pages_dir = path_join [ data_dir; "pages" ] in
  let media_dir = path_join [ data_dir; "media" ] in
  let backups_dir = path_join [ data_dir; "backups" ] in
  let meta_path = path_join [ data_dir; ".cocyrus-meta.json" ] in
  let snapshot_path = path_join [ data_dir; "snapshot.json" ] in

  (* 1. Ensure data directory structure & helper docs exist *)
  mkdir_p crdt_dir;
  mkdir_p (path_join [ pages_dir; "daily" ]);
  mkdir_p (path_join [ pages_dir; "templates" ]);
  mkdir_p media_dir;
  mkdir_p backups_dir;
  let gi_path = path_join [ data_dir; ".gitignore" ] in
  if not (exists_sync gi_path) then
    write_file_atomic_utf8 gi_path default_gitignore
  else
    ensure_gitignore_entries gi_path
      [
        "search.db";
        "search.db-wal";
        "search.db-shm";
        "models/";
        "agent-edits.json";
        "mcp-oauth.json";
        "mcp-idempotency.json";
        "mcp-ui-secret";
        "mcp-tools-fingerprint";
        "gmail-oauth.json";
        "mail-cache/";
      ];
  let agents_path = path_join [ data_dir; "AGENTS.md" ] in
  if not (exists_sync agents_path) then
    write_file_atomic_utf8 agents_path default_agents_md;

  let search_index = Search_index.create ~data_dir in
  let agent_log = Agent_log.create ~data_dir in
  let mcp_oauth = Mcp_oauth.create ~data_dir in
  let is_mcp_authorized (req : Http.req) =
    is_mcp_authorized req || Mcp_oauth.verify_bearer_token mcp_oauth req
  in

  (* 2. Start Automerge Repo + WebSocket server adapter *)
  let sync = Sync_server.create ~storage_dir:crdt_dir in
  let repo = Sync_server.repo sync in

  (* Runtime telemetry & loop-suppression state *)
  let last_doc : Doc.t ref = ref Doc.empty in
  let last_flushed_doc : Doc.t ref = ref Doc.empty in
  let doc_dirty = ref false in
  let self_committing = ref false in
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

  let refresh_live_doc (h : Automerge_ffi.doc_handle) : Doc.t =
    if !doc_dirty || Doc.StringMap.is_empty !last_doc.pages then (
      (match Automerge_ffi.doc_of_handle h with
      | Some d -> last_doc := d
      | None -> ());
      doc_dirty := false);
    !last_doc
  in

  let flush_to_disk (h : Automerge_ffi.doc_handle) ~force_backup =
    let doc = refresh_live_doc h in
    if Doc.StringMap.is_empty doc.pages then ()
    else
      let prev = !last_flushed_doc in
      let content_unchanged =
        (not force_backup)
        && exists_sync snapshot_path
        && (prev == doc
           || ((not (Doc.StringMap.is_empty prev.pages))
              && prev.pages == doc.pages
              && prev.blocks == doc.blocks
              && prev.settings == doc.settings))
      in
      last_sync_at := now_ms ();
      if not content_unchanged then (
        last_flushed_doc := doc;
        (* Atomic snapshot.json — compact JSON avoids multi-second pretty-print on 20k+ blocks *)
        write_file_atomic_utf8 snapshot_path (Codec.to_string doc ^ "\n");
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
        (set_timeout 500 (fun () ->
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
        [ "add"; "-A"; "pages"; "media"; "snapshot.json"; "AGENTS.md"; ".gitignore" ]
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

    let get_live_doc () = refresh_live_doc h in
    Search_index.schedule_sync search_index ~delay_ms:50 ~get_doc:get_live_doc ();

    let mail_ref : Mail.t option ref = ref None in
    let mail_last_doc = ref !last_doc in

    let commit_live_doc ?dirty ~prev ~next () =
      if prev == next then ()
      else (
        (* Flush any pending peer CRDT changes before updating mail_last_doc so
           concurrent daemon commits (e.g. Gmail sync) never swallow a browser archive/snooze. *)
        (match !mail_ref with
        | Some m when prev != !mail_last_doc ->
            let pending_prev = !mail_last_doc in
            mail_last_doc := prev;
            Mail.on_doc_changed m ~prev:pending_prev ~next:prev
        | _ -> ());
        self_committing := true;
        Fun.protect
          ~finally:(fun () -> self_committing := false)
          (fun () ->
            match dirty with
            | Some (d : Doc.dirty_set) when not d.dirty_overflow ->
                Automerge_ffi.commit_targeted_diff ~prev ~next
                  ~page_ids:d.dirty_pages ~block_ids:d.dirty_blocks h
            | _ -> Automerge_ffi.commit_doc_diff ~prev ~next h);
        last_doc := next;
        doc_dirty := false;
        mail_last_doc := next;
        schedule_flush h;
        Search_index.schedule_sync search_index ~delay_ms:150
          ~get_doc:get_live_doc ();
        match !mail_ref with
        | Some m -> Mail.on_doc_changed m ~prev ~next
        | None -> ())
    in

    let mail =
      Mail.create ~data_dir ~get_doc:get_live_doc ~commit_doc:commit_live_doc
    in
    mail_ref := Some mail;
    Mail.start_background_loops mail;

    let mail_diff_timer : Js.Unsafe.any option ref = ref None in
    let schedule_mail_diff () =
      (match !mail_diff_timer with Some tid -> clear_timeout tid | None -> ());
      mail_diff_timer :=
        Some
          (set_timeout 120 (fun () ->
               mail_diff_timer := None;
               if Mail.is_connected mail then (
                 let next = get_live_doc () in
                 let prev = !mail_last_doc in
                 mail_last_doc := next;
                 Mail.on_doc_changed mail ~prev ~next)))
    in

    let mcp_idempotency =
      Mcp_idempotency.create ~data_dir ~workspace_id:doc_url
    in
    let ui_secret =
      let secret_path = path_join [ data_dir; "mcp-ui-secret" ] in
      match read_file_utf8 secret_path with
      | Some s when String.length (String.trim s) >= 32 -> String.trim s
      | _ ->
          let buf =
            Js.Unsafe.meth_call (crypto_mod ()) "randomBytes"
              [| Js.Unsafe.inject 32 |]
          in
          let fresh =
            Js.to_string
              (Js.Unsafe.meth_call buf "toString"
                 [| Js.Unsafe.inject (Js.string "hex") |])
          in
          write_file_atomic_utf8 secret_path (fresh ^ "\n");
          (try
             ignore
               (Js.Unsafe.meth_call (fs_mod ()) "chmodSync"
                  [|
                    Js.Unsafe.inject (Js.string secret_path);
                    Js.Unsafe.inject 0o600;
                  |])
           with _ -> ());
          fresh
    in
    let read_mcp_app_html ~env_var ~filename () =
      let env_path = String.trim (env_default env_var "") in
      let daemon_dir =
        let deps = Js.Unsafe.get Js.Unsafe.global (Js.string "CycommonNodeDeps") in
        let d = Js.Unsafe.get deps (Js.string "daemonDir") in
        if Js.Optdef.test d then Js.to_string (Js.Unsafe.coerce d) else ""
      in
      let candidates =
        (if env_path <> "" then [ env_path ] else [])
        @ (if daemon_dir <> "" then
             [ path_join [ daemon_dir; filename ] ]
           else [])
        @ [ path_join [ repo_root (); "sync"; filename ] ]
      in
      List.find_map
        (fun p -> if exists_sync p then read_file_utf8 p else None)
        candidates
    in
    let mcp_ctx : Mcp.ctx =
      {
        get_doc = get_live_doc;
        commit_doc = commit_live_doc;
        search_index;
        agent_log;
        idempotency = mcp_idempotency;
        mail;
        ui_secret;
        read_email_draft_app_html =
          read_mcp_app_html ~env_var:"COCYRUS_EMAIL_DRAFT_APP_HTML"
            ~filename:"mcp_email_draft.html";
        read_outline_proposal_app_html =
          read_mcp_app_html ~env_var:"COCYRUS_OUTLINE_PROPOSAL_APP_HTML"
            ~filename:"mcp_outline_proposal.html";
        sent_drafts = Hashtbl.create 32;
        sending_drafts = Hashtbl.create 8;
        outline_proposals = Hashtbl.create 32;
        sessions = Hashtbl.create 32;
        sse_streams = Hashtbl.create 32;
        dynamic_tools = [];
        tools_fingerprint = "";
        prev_boot_tools_fingerprint = None;
        sse_event_seq = 0;
        tools_fp_path = path_join [ data_dir; "mcp-tools-fingerprint" ];
      }
    in
    Mcp.init_tools_fingerprint mcp_ctx;

    (* Listen for Automerge changes (from browser tabs or other peers) *)
    Automerge_ffi.on_handle_change h (fun () ->
        if not !self_committing then (
          doc_dirty := true;
          schedule_flush h;
          Search_index.schedule_sync search_index ~delay_ms:600
            ~get_doc:get_live_doc ();
          schedule_mail_diff ()));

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
                       let cur = get_live_doc () in
                       let next =
                         Markdown.reconcile_page_md ~now cur ~rel_path:rel ~md
                       in
                       if next <> cur then (
                         Hashtbl.replace last_written_md rel md;
                         Hashtbl.replace suppress_watch_until rel (now +. 1200.0);
                         commit_live_doc ~prev:cur ~next ();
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
      Static.build_version ~app_dir [ "cocyrus.js"; "styles.css"; "index.html" ]
    in

    (* Start HTTP + WebSocket server. Paths are relative to the app root: behind a
       reverse proxy mounted at a prefix (e.g. /cocyrus/), the proxy strips the
       prefix and sends it as X-Forwarded-Prefix (trusted from loopback only),
       which we use for the cookie Path and the reported wsPath. *)
    let server =
      Http.create_server (fun req res ->
          let method_ = Http.method_ req in
          match (method_, Http.pathname req) with
          | "POST", "/api/login" -> Auth.handle_login auth req res
          | "POST", "/api/logout" -> Auth.handle_logout auth req res
          | "GET", "/api/config" ->
              if not (is_authorized req) then send_unauth res
              else
                Http.send_json res 200
                  (`Assoc
                    [
                      ("mode", `String "prod");
                      ("docUrl", `String doc_url);
                      ( "wsPath",
                        `String
                          (Cycommon_pure.Url_path.join_prefix
                             ~prefix:(Http.forwarded_prefix req) "/sync") );
                      ("dataDir", `String data_dir);
                      ("buildVersion", `String (compute_build_version ()));
                    ])
          | "GET", "/api/status" ->
              if not (is_authorized req) then send_unauth res
              else
                let d = !last_doc in
                Http.send_json res 200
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
                      ("wsClients", `Int (Sync_server.client_count sync));
                      ("lastSyncAt", `Float !last_sync_at);
                      ("lastGitCommitAt", `Float !last_git_commit_at);
                      ("lastGitPushAt", `Float !last_git_push_at);
                      ( "lastGitError",
                        match !last_git_error with
                        | Some e -> `String e
                        | None -> `Null );
                      ("searchIndex", Search_index.status_json search_index);
                      ("agentEditsUnseen", `Int (Agent_log.unseen_count agent_log));
                      ("aiConfigured", `Bool (Ai.is_configured ()));
                      ("aiModel", `String (Ai.model_name ()));
                    ])
          | "GET", "/api/mcp-info" ->
              if not (is_authorized req) then send_unauth res
              else
                let effective_token =
                  if mcp_token <> "" then mcp_token else auth_token
                in
                Http.send_json res 200
                  (`Assoc
                    [
                      ("ok", `Bool true);
                      ("token", `String effective_token);
                      ("authRequired", `Bool (auth_enabled || mcp_token <> ""));
                      ("hasSeparateMcpToken", `Bool (mcp_token <> ""));
                      ("aiConfigured", `Bool (Ai.is_configured ()));
                      ("aiModel", `String (Ai.model_name ()));
                      ("connectedApps", Mcp_oauth.list_connected_json mcp_oauth);
                    ])
          | "POST", "/api/mcp-clients/revoke" ->
              if not (is_authorized req) then send_unauth res
              else
                Http.read_body req (fun body ->
                    let tid =
                      try Mcp.get_str (Yojson.Safe.from_string body) "tokenId" ""
                      with _ -> ""
                    in
                    let removed = Mcp_oauth.revoke_by_id mcp_oauth tid in
                    Http.send_json res 200
                      (`Assoc
                        [
                          ("ok", `Bool removed);
                          ( "connectedApps",
                            Mcp_oauth.list_connected_json mcp_oauth );
                        ]))
          | "OPTIONS", p
            when p = "/mcp"
                 || (String.length p >= 12 && String.sub p 0 12 = "/.well-known")
                 || (String.length p >= 7 && String.sub p 0 7 = "/oauth/") ->
              Mcp_oauth.handle_cors_preflight res
          | "GET", ( "/.well-known/oauth-protected-resource"
                   | "/.well-known/oauth-protected-resource/mcp" ) ->
              Mcp_oauth.handle_protected_resource_metadata req res
          | "GET", ( "/.well-known/oauth-authorization-server"
                   | "/.well-known/openid-configuration" ) ->
              Mcp_oauth.handle_auth_server_metadata req res
          | "POST", "/oauth/register" ->
              Mcp_oauth.handle_register mcp_oauth req res
          | "GET", "/oauth/authorize" ->
              Mcp_oauth.handle_authorize_get mcp_oauth
                ~is_session_authorized:is_authorized req res
          | "POST", "/oauth/authorize" ->
              Mcp_oauth.handle_authorize_post mcp_oauth
                ~is_session_authorized:is_authorized
                ~auth_tokens:[ auth_token; mcp_token ] req res
          | "POST", "/oauth/token" ->
              Mcp_oauth.handle_token mcp_oauth req res
          | "POST", "/oauth/revoke" ->
              Mcp_oauth.handle_revoke mcp_oauth req res
          | "POST", "/api/ai/smart-add/preview" ->
              if not (is_authorized req) then send_unauth res
              else
                Http.read_body req (fun body ->
                    let j =
                      try Yojson.Safe.from_string body
                      with _ -> `Assoc []
                    in
                    let text = Mcp.get_str j "text" "" in
                    Ai.preview mcp_ctx ~text (function
                      | Ok json -> Http.send_json res 200 json
                      | Error err ->
                          Http.send_json res 400
                            (`Assoc
                              [ ("ok", `Bool false); ("error", `String err) ])))
          | "POST", "/api/ai/smart-add/commit" ->
              if not (is_authorized req) then send_unauth res
              else
                Http.read_body req (fun body ->
                    let j =
                      try Yojson.Safe.from_string body
                      with _ -> `Assoc []
                    in
                    let parent_block_id = Mcp.get_str j "parentBlockId" "" in
                    let content = Mcp.get_str j "content" "" in
                    let position = Mcp.get_str j "position" "below_hr" in
                    let reason = Mcp.get_str j "reason" "" in
                    match
                      Ai.commit mcp_ctx ~parent_block_id ~content ~position
                        ~reason
                    with
                    | Ok json -> Http.send_json res 200 json
                    | Error err ->
                        Http.send_json res 400
                          (`Assoc
                            [ ("ok", `Bool false); ("error", `String err) ]))
          | "POST", "/mcp" ->
              if not (is_mcp_authorized req) then
                Mcp_oauth.send_mcp_unauthorized req res
              else
                let req_trace_id =
                  let hdr = String.trim (Http.header req "x-trace-id") in
                  if hdr <> "" then Some hdr else None
                in
                let public_origin =
                  let env_origin =
                    String.trim (env_default "COCYRUS_PUBLIC_URL" "")
                  in
                  let strip_slash s =
                    let len = String.length s in
                    if len > 0 && s.[len - 1] = '/' then String.sub s 0 (len - 1)
                    else s
                  in
                  if env_origin <> "" then Some (strip_slash env_origin)
                  else
                    let xfh = String.trim (Http.header req "x-forwarded-host") in
                    let host_hdr = String.trim (Http.header req "host") in
                    let is_local h =
                      let low = String.lowercase_ascii h in
                      low = ""
                      || (String.length low >= 9 && String.sub low 0 9 = "127.0.0.1")
                      || (String.length low >= 9 && String.sub low 0 9 = "localhost")
                      || (String.length low >= 5 && String.sub low 0 5 = "[::1]")
                    in
                    if (xfh <> "" && Http.is_loopback req) || not (is_local host_hdr)
                    then Some (strip_slash (Mcp_oauth.public_base_url req))
                    else None
                in
                let caller_id =
                  match Mcp_oauth.identify_bearer_client mcp_oauth req with
                  | Some cid -> cid
                  | None ->
                      if auth_enabled || mcp_token <> "" then "static-token"
                      else "anonymous"
                in
                let req_session_id =
                  let hdr = String.trim (Http.header req "mcp-session-id") in
                  if hdr <> "" then Some hdr else None
                in
                Http.read_body req (fun body ->
                    Mcp.handle_http_post ?trace_id:req_trace_id ?public_origin
                      ~caller_id ?session_id:req_session_id mcp_ctx body
                      (fun (status, resp_opt, extra_hdrs) ->
                        let hdrs = extra_hdrs @ Mcp_oauth.cors_headers in
                        match resp_opt with
                        | None ->
                            Http.write_head res status hdrs;
                            ignore (Js.Unsafe.meth_call res "end" [||])
                        | Some json ->
                            Http.send_json ~extra_headers:hdrs res status json))
          | "GET", "/mcp" ->
              if not (is_mcp_authorized req) then
                Mcp_oauth.send_mcp_unauthorized req res
              else
                let accept = Http.header req "accept" in
                let session_id =
                  let hdr = String.trim (Http.header req "mcp-session-id") in
                  if hdr <> "" then Some hdr else None
                in
                let last_event_id =
                  let hdr = String.trim (Http.header req "last-event-id") in
                  if hdr <> "" then Some hdr else None
                in
                Mcp.handle_http_get_sse mcp_ctx ~accept ?session_id
                  ?last_event_id ~extra_headers:Mcp_oauth.cors_headers
                  (Js.Unsafe.inject req) (Js.Unsafe.inject res)
          | "DELETE", "/mcp" ->
              if not (is_mcp_authorized req) then
                Mcp_oauth.send_mcp_unauthorized req res
              else
                let session_id =
                  let hdr = String.trim (Http.header req "mcp-session-id") in
                  if hdr <> "" then Some hdr else None
                in
                let status, json =
                  Mcp.handle_http_delete_session mcp_ctx ?session_id ()
                in
                Http.send_json ~extra_headers:Mcp_oauth.cors_headers res status
                  json
          | "POST", "/api/mcp/tools-changed" ->
              if not (is_authorized req) then send_unauth res
              else
                let changed, notified_sync =
                  Mcp.sync_tools_list_changed mcp_ctx
                in
                let notified =
                  if changed then notified_sync
                  else Mcp.emit_tools_list_changed mcp_ctx
                in
                Http.send_json res 200
                  (`Assoc
                    [
                      ("ok", `Bool true);
                      ("toolsFingerprint", `String mcp_ctx.tools_fingerprint);
                      ("changed", `Bool changed);
                      ("notifiedClients", `Int notified);
                    ])
          | "POST", "/api/search" ->
              if not (is_authorized req) then send_unauth res
              else
                Http.read_body req (fun body ->
                    let j =
                      try Yojson.Safe.from_string body
                      with _ -> `Assoc []
                    in
                    let query = Mcp.get_str j "query" "" in
                    let page_id =
                      match Mcp.get_str_opt j "page" with
                      | None -> None
                      | Some spec -> (
                          match Mcp.resolve_page (get_live_doc ()) spec with
                          | Some p -> Some p.id
                          | None -> Some spec)
                    in
                    let under = Mcp.get_str_opt j "under" in
                    let todo_status = Mcp.get_str j "todo_status" "any" in
                    let include_archived =
                      Option.value (Mcp.get_bool_opt j "include_archived")
                        ~default:false
                    in
                    let limit =
                      Option.value (Mcp.get_int_opt j "limit") ~default:15
                    in
                    let mode = Mcp.get_str j "mode" "hybrid" in
                    Search_index.search search_index ~query ?page_id ?under
                      ~todo_status ~include_archived ~limit ~mode (fun res_json ->
                        Http.send_json res 200 res_json))
          | "GET", "/api/agent-edits" ->
              if not (is_authorized req) then send_unauth res
              else Http.send_json res 200 (Agent_log.list_json agent_log ())
          | "POST", "/api/agent-edits/seen" ->
              if not (is_authorized req) then send_unauth res
              else
                Http.read_body req (fun body ->
                    let id =
                      try Mcp.get_str_opt (Yojson.Safe.from_string body) "id"
                      with _ -> None
                    in
                    let unseen = Agent_log.mark_seen agent_log ?id () in
                    Http.send_json res 200
                      (`Assoc
                        [ ("ok", `Bool true); ("unseenCount", `Int unseen) ]))
          | "POST", "/api/agent-edits/revert" ->
              if not (is_authorized req) then send_unauth res
              else
                Http.read_body req (fun body ->
                    let parsed =
                      try Yojson.Safe.from_string body
                      with _ -> `Assoc []
                    in
                    let id = Mcp.get_str parsed "id" "" in
                    let force =
                      Option.value (Mcp.get_bool_opt parsed "force")
                        ~default:false
                    in
                    if id = "" then
                      Http.send_json res 400
                        (`Assoc
                          [ ("ok", `Bool false); ("error", `String "Missing id") ])
                    else
                      match Mcp.revert_edit ~force mcp_ctx id with
                      | Ok msg ->
                          Http.send_json res 200
                            (`Assoc
                              [
                                ("ok", `Bool true);
                                ("message", `String msg);
                                ("edits", Agent_log.list_json agent_log ());
                              ])
                      | Error (`Conflict json) -> Http.send_json res 409 json
                      | Error (`Msg err) ->
                          Http.send_json res 400
                            (`Assoc
                              [ ("ok", `Bool false); ("error", `String err) ]))
          | "POST", "/api/backup" ->
              if not (is_authorized req) then send_unauth res
              else (
                flush_to_disk h ~force_backup:true;
                run_git_commit ~and_push:true (fun pushed ->
                    Http.send_json res 200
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
                Http.read_body req (fun body ->
                    let parsed_res =
                      if Roam.is_roam_json_string body then
                        Result.map fst (Roam.of_string ~now:(now_ms ()) body)
                      else Codec.of_string body
                    in
                    match parsed_res with
                    | Error err ->
                        Http.send_json res 400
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
                            [ backups_dir; Printf.sprintf "pre-import-%d.json" ts ]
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
                        Http.send_json res 200
                          (`Assoc
                            [
                              ("ok", `Bool true);
                              ("pages", `Int (Doc.StringMap.cardinal imported.pages));
                              ("blocks", `Int (Doc.StringMap.cardinal imported.blocks));
                            ]))
          | "POST", "/api/media" -> (
              if not (is_authorized req) then send_unauth res
              else
                match ext_of_image_mime (Http.header req "content-type") with
                | None ->
                    Http.send_json res 415
                      (`Assoc
                        [
                          ("ok", `Bool false);
                          ("error", `String "Unsupported image type");
                        ])
                | Some (ext, _) ->
                    read_body_buffer ~max_bytes:max_media_bytes req (function
                      | Error `Too_large ->
                          Http.send_json res 413
                            (`Assoc
                              [
                                ("ok", `Bool false);
                                ("error", `String "Image exceeds 20 MB limit");
                              ])
                      | Error (`Error msg) ->
                          Http.send_json res 400
                            (`Assoc
                              [ ("ok", `Bool false); ("error", `String msg) ])
                      | Ok buf ->
                          let len : int = Js.Unsafe.get buf (Js.string "length") in
                          if len <= 0 then
                            Http.send_json res 400
                              (`Assoc
                                [
                                  ("ok", `Bool false);
                                  ("error", `String "Empty image body");
                                ])
                          else (
                            let hash = sha256_hex_buffer buf in
                            let hash24 =
                              if String.length hash >= 24 then String.sub hash 0 24
                              else hash
                            in
                            let filename = hash24 ^ ext in
                            let full_path = path_join [ media_dir; filename ] in
                            if not (exists_sync full_path) then (
                              write_file_atomic_bytes full_path buf;
                              dirty_for_git := true;
                              log_info
                                (Printf.sprintf "Saved media %s (%d bytes)"
                                   filename len));
                            Http.send_json res 200
                              (`Assoc
                                [
                                  ("ok", `Bool true);
                                  ("url", `String ("api/media/" ^ filename));
                                  ("filename", `String filename);
                                  ("bytes", `Int len);
                                ]))))
          | ("GET" | "HEAD"), p
            when String.length p > 11 && String.sub p 0 11 = "/api/media/" -> (
              if not (is_authorized req) then send_unauth res
              else
                let filename = String.sub p 11 (String.length p - 11) in
                match mime_of_media_filename filename with
                | None -> Http.send_text res 404 "text/plain" "Not found"
                | Some mime -> (
                    let full_path = path_join [ media_dir; filename ] in
                    match read_file_buffer full_path with
                    | None -> Http.send_text res 404 "text/plain" "Not found"
                    | Some buf ->
                        let len : int = Js.Unsafe.get buf (Js.string "length") in
                        Http.write_head res 200
                          [
                            ("Content-Type", mime);
                            ("Content-Length", string_of_int len);
                            ("Cache-Control", "private, max-age=31536000, immutable");
                            ("X-Content-Type-Options", "nosniff");
                          ];
                        if method_ = "HEAD" then
                          ignore (Js.Unsafe.meth_call res "end" [||])
                        else ignore (Js.Unsafe.meth_call res "end" [| buf |])))
          | "GET", "/api/mail/status" ->
              if not (is_authorized req) then send_unauth res
              else
                let base_url = Mcp_oauth.public_base_url req in
                let redirect_uri = base_url ^ "/api/mail/oauth/callback" in
                let push_webhook_base = base_url ^ "/api/mail/push" in
                Http.send_json res 200
                  (Mail.status_json mail ~redirect_uri ~push_webhook_base ())
          | "POST", "/api/mail/config" ->
              if not (is_authorized req) then send_unauth res
              else
                let base_url = Mcp_oauth.public_base_url req in
                let redirect_uri = base_url ^ "/api/mail/oauth/callback" in
                let push_webhook_base = base_url ^ "/api/mail/push" in
                Http.read_body req (fun body ->
                    let j =
                      try Yojson.Safe.from_string body with _ -> `Assoc []
                    in
                    let client_id = Mcp.get_str j "clientId" "" in
                    let client_secret = Mcp.get_str j "clientSecret" "" in
                    Http.send_json res 200
                      (Mail.save_credentials mail ~client_id ~client_secret
                         ~redirect_uri ~push_webhook_base ()))
          | "POST", "/api/mail/push/config" ->
              if not (is_authorized req) then send_unauth res
              else
                let base_url = Mcp_oauth.public_base_url req in
                let redirect_uri = base_url ^ "/api/mail/oauth/callback" in
                let push_webhook_base = base_url ^ "/api/mail/push" in
                Http.read_body req (fun body ->
                    let j =
                      try Yojson.Safe.from_string body with _ -> `Assoc []
                    in
                    let pubsub_topic = Mcp.get_str j "pubsubTopic" "" in
                    Mail.save_push_config mail ~pubsub_topic ~redirect_uri
                      ~push_webhook_base (function
                      | Ok st_json -> Http.send_json res 200 st_json
                      | Error (err, st_json) ->
                          Http.send_json res 400
                            (`Assoc
                              [
                                ("ok", `Bool false);
                                ("error", `String err);
                                ("status", st_json);
                              ])))
          | "POST", "/api/mail/push" ->
              let qs = Mcp_oauth.query_params_of_req req in
              let tok_q = Mcp_oauth.kv_get qs "token" in
              let tok_h = String.trim (Http.header req "x-cocyrus-push-token") in
              let token = if tok_q <> "" then tok_q else tok_h in
              Http.read_body req (fun body ->
                  match Mail.handle_push mail ~token ~raw_body:body with
                  | Ok () ->
                      Http.send_json res 200 (`Assoc [ ("ok", `Bool true) ])
                  | Error (code, msg) ->
                      Http.send_json res code
                        (`Assoc [ ("ok", `Bool false); ("error", `String msg) ]))
          | "POST", "/api/mail/oauth/start" -> (
              if not (is_authorized req) then send_unauth res
              else
                let redirect_uri =
                  Mcp_oauth.public_base_url req ^ "/api/mail/oauth/callback"
                in
                match Mail.begin_oauth mail ~redirect_uri with
                | Ok auth_url ->
                    Http.send_json res 200
                      (`Assoc
                        [
                          ("ok", `Bool true);
                          ("authUrl", `String auth_url);
                          ("redirectUri", `String redirect_uri);
                        ])
                | Error err ->
                    Http.send_json res 400
                      (`Assoc [ ("ok", `Bool false); ("error", `String err) ]))
          | "GET", "/api/mail/oauth/callback" -> (
              let qs = Mcp_oauth.query_params_of_req req in
              let code = Mcp_oauth.kv_get qs "code" in
              let state_tok = Mcp_oauth.kv_get qs "state" in
              let oauth_err = Mcp_oauth.kv_get qs "error" in
              let base_url = Mcp_oauth.public_base_url req in
              if oauth_err <> "" then (
                Http.write_head res 302
                  [ ("Location", base_url ^ "/?page=p%3Ainbox&mail_error=" ^ oauth_err) ];
                ignore (Js.Unsafe.meth_call res "end" [||]))
              else if code = "" || state_tok = "" then
                Http.send_text res 400 "text/plain"
                  "Missing code or state parameter in Gmail OAuth callback."
              else
                Mail.complete_oauth mail ~code ~state_token:state_tok (function
                  | Ok () ->
                      Http.write_head res 302
                        [ ("Location", base_url ^ "/?page=p%3Ainbox&mail=connected") ];
                      ignore (Js.Unsafe.meth_call res "end" [||])
                  | Error err ->
                      Http.send_text res 400 "text/plain"
                        ("Gmail OAuth failed: " ^ err)))
          | "POST", "/api/mail/disconnect" ->
              if not (is_authorized req) then send_unauth res
              else
                let base_url = Mcp_oauth.public_base_url req in
                let redirect_uri = base_url ^ "/api/mail/oauth/callback" in
                let push_webhook_base = base_url ^ "/api/mail/push" in
                Http.read_body req (fun body ->
                    let clear_credentials =
                      try
                        match Yojson.Safe.from_string body with
                        | `Assoc fs -> (
                            match List.assoc_opt "clearCredentials" fs with
                            | Some (`Bool b) -> b
                            | _ -> false)
                        | _ -> false
                      with _ -> false
                    in
                    Http.send_json res 200
                      (Mail.disconnect mail ~clear_credentials ~redirect_uri
                         ~push_webhook_base ()))
          | "POST", "/api/mail/sync" ->
              if not (is_authorized req) then send_unauth res
              else
                let base_url = Mcp_oauth.public_base_url req in
                let redirect_uri = base_url ^ "/api/mail/oauth/callback" in
                let push_webhook_base = base_url ^ "/api/mail/push" in
                Http.read_body req (fun body ->
                    let full =
                      try
                        match Yojson.Safe.from_string body with
                        | `Assoc fs -> (
                            match List.assoc_opt "full" fs with
                            | Some (`Bool b) -> b
                            | _ -> false)
                        | _ -> false
                      with _ -> false
                    in
                    if full then Mail.sync_full mail ()
                    else Mail.sync_delta mail ();
                    Http.send_json res 202
                      (Mail.status_json mail ~redirect_uri ~push_webhook_base ()))
          | "POST", "/api/mail/send" ->
              if not (is_authorized req) then send_unauth res
              else
                Http.read_body req (fun body ->
                    let j =
                      try Yojson.Safe.from_string body with _ -> `Assoc []
                    in
                    let draft_block_id = Mcp.get_str j "draftBlockId" "" in
                    let from_addr = Mcp.get_str j "from" "" in
                    let to_addrs = Mcp.get_str j "to" "" in
                    let cc_addrs = Mcp.get_str j "cc" "" in
                    let subject = Mcp.get_str j "subject" "" in
                    let text_body = Mcp.get_str j "body" "" in
                    let thread_id = Mcp.get_str j "threadId" "" in
                    let in_reply_to = Mcp.get_str j "inReplyTo" "" in
                    let references = Mcp.get_str j "references" "" in
                    Mail.send_draft mail ~draft_block_id ~from_addr ~to_addrs
                      ~cc_addrs ~subject ~body:text_body ~thread_id ~in_reply_to
                      ~references (function
                      | Ok res_json -> Http.send_json res 200 res_json
                      | Error err ->
                          Http.send_json res 400
                            (`Assoc
                              [ ("ok", `Bool false); ("error", `String err) ])))
          | "GET", p
            when String.length p > 18 && String.sub p 0 18 = "/api/mail/message/"
            -> (
              if not (is_authorized req) then send_unauth res
              else
                let rest = String.sub p 18 (String.length p - 18) in
                match String.split_on_char '/' rest with
                | [ msg_id; "html" ] ->
                    Mail.get_message_html mail ~message_id:msg_id (function
                      | Ok html ->
                          let buf =
                            Js.Unsafe.meth_call
                              (Js.Unsafe.get Js.Unsafe.global (Js.string "Buffer"))
                              "from"
                              [|
                                Js.Unsafe.inject (Js.string html);
                                Js.Unsafe.inject (Js.string "utf8");
                              |]
                          in
                          let len : int = Js.Unsafe.get buf (Js.string "length") in
                          Http.write_head res 200
                            [
                              ("Content-Type", "text/html; charset=utf-8");
                              ("Content-Length", string_of_int len);
                              ( "Content-Security-Policy",
                                "default-src 'none'; img-src https: http: data:; style-src 'unsafe-inline' https: http:; font-src https: http: data:;"
                              );
                              ("X-Content-Type-Options", "nosniff");
                              ("Cache-Control", "private, max-age=3600");
                            ];
                          ignore (Js.Unsafe.meth_call res "end" [| buf |])
                      | Error err ->
                          Http.send_text res 404 "text/plain"
                            ("Could not load HTML: " ^ err))
                | [ msg_id; "attachment"; att_id ] ->
                    let qs = Mcp_oauth.query_params_of_req req in
                    let filename =
                      let fn = Mcp_oauth.kv_get qs "filename" in
                      if fn = "" then "attachment"
                      else
                        String.map
                          (fun c -> if c = '"' || c = '\r' || c = '\n' || c = '/' then '_' else c)
                          fn
                    in
                    let mime =
                      let m = Mcp_oauth.kv_get qs "mime" in
                      if m = "" then "application/octet-stream" else m
                    in
                    Mail.get_attachment mail ~message_id:msg_id
                      ~attachment_id:att_id (function
                      | Ok buf ->
                          let len : int = Js.Unsafe.get buf (Js.string "length") in
                          Http.write_head res 200
                            [
                              ("Content-Type", mime);
                              ("Content-Length", string_of_int len);
                              ( "Content-Disposition",
                                Printf.sprintf "attachment; filename=\"%s\"" filename );
                              ("X-Content-Type-Options", "nosniff");
                            ];
                          ignore (Js.Unsafe.meth_call res "end" [| buf |])
                      | Error err ->
                          Http.send_text res 404 "text/plain"
                            ("Attachment error: " ^ err))
                | _ -> Http.send_text res 404 "text/plain" "Not found")
          | ("GET" | "HEAD"), _ -> Static.serve ~app_dir req res
          | _ -> Http.send_text res 405 "text/plain" "Method not allowed")
    in

    (* Handle WebSocket upgrades on /sync — enforce auth BEFORE upgrading! *)
    Sync_server.attach sync server ~path:"/sync" ~is_authorized;

    Http.listen server ~host ~port (fun () ->
        log_info
          (Printf.sprintf "Serving cocyrus at http://%s:%d (app: %s, auth: %s)" host
             port app_dir
             (if auth_enabled then "enabled" else "localhost-open"));
        log_info
          (Printf.sprintf "Data dir: %s | Automerge doc: %s" data_dir doc_url));

    let shutting_down = ref false in
    let shutdown sig_name () =
      if not !shutting_down then (
        shutting_down := true;
        log_info ("Received " ^ sig_name ^ ", flushing data before exit...");
        Mail.stop mail;
        Mcp.close_all_streams mcp_ctx;
        (try ignore (Js.Unsafe.meth_call server "close" [||]) with _ -> ());
        (try
           Search_index.sync_now search_index ~now:(now_ms ()) (get_live_doc ())
         with _ -> ());
        Search_index.close search_index;
        flush_to_disk h ~force_backup:false;
        let exited = ref false in
        let finish () =
          if not !exited then (
            exited := true;
            process_exit 0)
        in
        ignore (set_timeout 5000 finish);
        Automerge_ffi.repo_flush repo ~on_done:finish ~on_err:(fun err ->
            log_err ("Automerge repo flush failed on shutdown: " ^ err);
            finish ()))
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
