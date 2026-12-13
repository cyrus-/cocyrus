(* Bidirectional Gmail sync engine for the cocyrus daemon.
   Bridges sync/gmail_client.mjs with the live Automerge Doc.t:
   - Full INBOX sync (progressive batches of 25 threads) + 30s history.list deltas
   - Deterministic block IDs (mt_<threadId>, mm_<msgId>) so sync is idempotent
   - Preserves user edits, #tags, TODOs, notes, and drafts inside threads
   - Bidirectional CRDT -> Gmail sync for archive, snooze, wake, read/unread,
     and filing a thread out of Inbox into a project page. *)

open Js_of_ocaml
open Cocyrus_core
open Node_ffi

type parsed_message = {
  m_id : string;
  m_rfc_id : string;
  m_subject : string;
  m_from : string;
  m_to : string;
  m_cc : string;
  m_delivered_to : string;
  m_date_ms : float;
  m_unread : bool;
  m_in_inbox : bool;
  m_has_html : bool;
  m_body : string;
  m_attachments : Doc.mail_attachment list;
}

type parsed_thread = {
  t_id : string;
  t_history_id : string;
  t_subject : string;
  t_from : string;
  t_to : string;
  t_cc : string;
  t_delivered_to : string;
  t_date_ms : float;
  t_unread : bool;
  t_in_inbox : bool;
  t_has_html : bool;
  t_latest_msg_id : string;
  t_latest_rfc_id : string;
  t_message_count : int;
  t_messages : parsed_message list;
}

type t = {
  client : Js.Unsafe.any;
  get_doc : unit -> Doc.t;
  commit_doc : ?dirty:Doc.dirty_set -> prev:Doc.t -> next:Doc.t -> unit -> unit;
  mutable syncing : bool;
  mutable sync_phase : string;
  mutable synced_count : int;
  mutable total_count : int;
  mutable last_error : string option;
  mutable applying_from_gmail : bool;
  mutable poll_timer : Js.Unsafe.any option;
  mutable wake_timer : Js.Unsafe.any option;
}

let json_of_js (v : Js.Unsafe.any) : Yojson.Safe.t =
  let s = Js.to_string (Js._JSON##stringify v) in
  try Yojson.Safe.from_string s with _ -> `Null

let promise_then (p : Js.Unsafe.any) ~(on_ok : Js.Unsafe.any -> unit)
    ~(on_err : string -> unit) =
  let ok_cb =
    Js.wrap_callback (fun v ->
        try on_ok v
        with exn -> on_err ("Internal handler error: " ^ Printexc.to_string exn))
  in
  let err_cb =
    Js.wrap_callback (fun e ->
        let msg =
          try
            let m = Js.Unsafe.get e (Js.string "message") in
            if Js.Optdef.test m then Js.to_string (Js.Unsafe.coerce m)
            else Js.to_string (Js.Unsafe.meth_call e "toString" [||])
          with _ -> "Gmail request failed"
        in
        on_err msg)
  in
  ignore (Js.Unsafe.meth_call p "then" [| Js.Unsafe.inject ok_cb; Js.Unsafe.inject err_cb |])

let get_str fs k def =
  match List.assoc_opt k fs with Some (`String s) -> s | _ -> def

let get_bool fs k def =
  match List.assoc_opt k fs with Some (`Bool b) -> b | _ -> def

let get_int fs k def =
  match List.assoc_opt k fs with
  | Some (`Int i) -> i
  | Some (`Float f) -> int_of_float f
  | _ -> def

let get_float fs k def =
  match List.assoc_opt k fs with
  | Some (`Float f) -> f
  | Some (`Int i) -> float_of_int i
  | Some (`Intlit s) -> (try float_of_string s with _ -> def)
  | _ -> def

let parse_att_json = function
  | `Assoc fs ->
      let att_id = get_str fs "att_id" "" in
      if att_id = "" then None
      else
        Some
          {
            Doc.att_id;
            filename = get_str fs "filename" "attachment";
            mime_type = get_str fs "mime_type" "application/octet-stream";
            size = get_int fs "size" 0;
          }
  | _ -> None

let parse_msg_json = function
  | `Assoc fs ->
      let m_id = get_str fs "messageId" "" in
      if m_id = "" then None
      else
        let m_attachments =
          match List.assoc_opt "attachments" fs with
          | Some (`List xs) -> List.filter_map parse_att_json xs
          | _ -> []
        in
        Some
          {
            m_id;
            m_rfc_id = get_str fs "rfcMessageId" "";
            m_subject = get_str fs "subject" "(No subject)";
            m_from = get_str fs "from" "";
            m_to = get_str fs "to" "";
            m_cc = get_str fs "cc" "";
            m_delivered_to = get_str fs "deliveredTo" "";
            m_date_ms = get_float fs "dateMs" 0.0;
            m_unread = get_bool fs "unread" false;
            m_in_inbox = get_bool fs "inInbox" false;
            m_has_html = get_bool fs "hasHtml" false;
            m_body = get_str fs "body" "";
            m_attachments;
          }
  | _ -> None

let parse_thread_json = function
  | `Assoc fs ->
      let t_id = get_str fs "threadId" "" in
      if t_id = "" then None
      else
        let t_messages =
          match List.assoc_opt "messages" fs with
          | Some (`List xs) -> List.filter_map parse_msg_json xs
          | _ -> []
        in
        Some
          {
            t_id;
            t_history_id = get_str fs "historyId" "";
            t_subject = get_str fs "subject" "(No subject)";
            t_from = get_str fs "from" "";
            t_to = get_str fs "to" "";
            t_cc = get_str fs "cc" "";
            t_delivered_to = get_str fs "deliveredTo" "";
            t_date_ms = get_float fs "dateMs" 0.0;
            t_unread = get_bool fs "unread" false;
            t_in_inbox = get_bool fs "inInbox" false;
            t_has_html = get_bool fs "hasHtml" false;
            t_latest_msg_id = get_str fs "latestMessageId" "";
            t_latest_rfc_id = get_str fs "latestRfcMessageId" "";
            t_message_count = get_int fs "messageCount" (List.length t_messages);
            t_messages;
          }
  | _ -> None

let short_sender (raw : string) : string =
  let s = String.trim raw in
  match String.index_opt s '<' with
  | Some idx when idx > 0 ->
      let name = String.trim (String.sub s 0 idx) in
      let n = String.length name in
      let unquoted =
        if n >= 2 && name.[0] = '"' && name.[n - 1] = '"' then
          String.sub name 1 (n - 2)
        else name
      in
      if String.trim unquoted <> "" then String.trim unquoted
      else
        let rest = String.sub s (idx + 1) (String.length s - idx - 1) in
        (match String.index_opt rest '>' with
        | Some e -> String.trim (String.sub rest 0 e)
        | None -> s)
  | _ -> s

let thread_default_content (t : parsed_thread) : string =
  let subj =
    let s = String.trim t.t_subject in
    if s = "" then "(No subject)" else s
  in
  let sender = short_sender t.t_from in
  if sender = "" then subj else subj ^ " — " ^ sender

let sort_inbox_children (doc : Doc.t) (children : Doc.block_id list) :
    Doc.block_id list =
  (* Keep unsent top-level compose drafts at the very top, then sort Mail_thread
     blocks by date_ms descending, preserving non-mail user blocks in place. *)
  let drafts, threads, others =
    List.fold_left
      (fun (dr, th, ot) bid ->
        match Doc.get_block doc bid with
        | Some { mail = Some { kind = Doc.Mail_draft; _ }; _ } ->
            (bid :: dr, th, ot)
        | Some { mail = Some { kind = Doc.Mail_thread; date_ms; _ }; _ } ->
            (dr, (bid, date_ms) :: th, ot)
        | Some _ -> (dr, th, bid :: ot)
        | None -> (dr, th, ot))
      ([], [], []) children
  in
  let sorted_threads =
    threads
    |> List.sort (fun (_, a) (_, b) -> Float.compare b a)
    |> List.map fst
  in
  List.rev drafts @ sorted_threads @ List.rev others

let apply_parsed_thread ~now (doc : Doc.t) (pt : parsed_thread) : Doc.t =
  if pt.t_messages = [] && not pt.t_in_inbox then doc
  else
    let doc, inbox_page = Ops.ensure_inbox_page ~now doc in
    let tbid = Doc.mail_thread_block_id pt.t_id in
    let existing_thread_opt = Doc.get_block doc tbid in
    (* Skip threads that are NOT in inbox AND were never synced into cocyrus *)
    if (not pt.t_in_inbox) && existing_thread_opt = None then doc
    else
      let thread_attachments =
        List.concat_map (fun m -> m.m_attachments) pt.t_messages
      in
      let thread_meta : Doc.mail_meta =
        {
          kind = Doc.Mail_thread;
          thread_id = pt.t_id;
          message_id = pt.t_latest_msg_id;
          rfc_message_id = pt.t_latest_rfc_id;
          subject = pt.t_subject;
          from_addr = pt.t_from;
          to_addrs = pt.t_to;
          cc_addrs = pt.t_cc;
          delivered_to = pt.t_delivered_to;
          date_ms = pt.t_date_ms;
          unread = pt.t_unread;
          in_inbox = pt.t_in_inbox;
          has_html = pt.t_has_html;
          message_count = max 1 pt.t_message_count;
          attachments = thread_attachments;
        }
      in
      (* 1. Upsert all message child blocks deterministically *)
      let doc, msg_ids_rev =
        List.fold_left
          (fun (acc_doc, ids) (pm : parsed_message) ->
            let mbid = Doc.mail_message_block_id pm.m_id in
            let msg_meta : Doc.mail_meta =
              {
                kind = Doc.Mail_message;
                thread_id = pt.t_id;
                message_id = pm.m_id;
                rfc_message_id = pm.m_rfc_id;
                subject = pm.m_subject;
                from_addr = pm.m_from;
                to_addrs = pm.m_to;
                cc_addrs = pm.m_cc;
                delivered_to = pm.m_delivered_to;
                date_ms = pm.m_date_ms;
                unread = pm.m_unread;
                in_inbox = pm.m_in_inbox;
                has_html = pm.m_has_html;
                message_count = 1;
                attachments = pm.m_attachments;
              }
            in
            let acc_doc' =
              match Doc.get_block acc_doc mbid with
              | Some existing ->
                  if existing.mail = Some msg_meta then acc_doc
                  else
                    Ops.put_block acc_doc
                      { existing with mail = Some msg_meta }
              | None ->
                  let body =
                    if String.trim pm.m_body = "" then "(Empty message)"
                    else pm.m_body
                  in
                  let blk =
                    Ops.make_block ~now ~id:mbid ~collapsed:false
                      ~mail:(Some msg_meta) body
                  in
                  Ops.put_block acc_doc
                    { blk with created_at = pm.m_date_ms; updated_at = pm.m_date_ms }
            in
            (acc_doc', mbid :: ids))
          (doc, []) pt.t_messages
      in
      let msg_ids = List.rev msg_ids_rev in
      let msg_id_set = Doc.StringSet.of_list msg_ids in

      (* 2. Upsert the thread block itself while preserving user content/tags & non-message children *)
      let doc, thread_blk, prev_date_ms =
        match existing_thread_opt with
        | Some existing ->
            let prev_date =
              match existing.mail with Some m -> m.date_ms | None -> 0.0
            in
            let extra_children =
              List.filter
                (fun cid -> not (Doc.StringSet.mem cid msg_id_set))
                existing.children
            in
            let merged_children = msg_ids @ extra_children in
            let is_direct_inbox_child = List.mem tbid inbox_page.children in
            let is_snoozed = Doc.is_block_snoozed ~now_ms:now existing in
            let next_archived, next_archived_at, next_snoozed =
              if pt.t_in_inbox then
                (* In Gmail INBOX -> active (unarchive & unsnooze if a new reply arrived) *)
                if existing.archived || is_snoozed then (false, None, None)
                else (existing.archived, existing.archived_at, existing.snoozed_until)
              else if is_direct_inbox_child && not is_snoozed && not existing.archived
              then
                (* Removed from Gmail INBOX elsewhere -> archive on Inbox page *)
                (true, Some now, None)
              else (existing.archived, existing.archived_at, existing.snoozed_until)
            in
            let updated =
              {
                existing with
                children = merged_children;
                archived = next_archived;
                archived_at = next_archived_at;
                snoozed_until = next_snoozed;
                mail = Some thread_meta;
                updated_at =
                  (if
                     existing.children <> merged_children
                     || existing.archived <> next_archived
                     || existing.mail <> Some thread_meta
                   then now
                   else existing.updated_at);
              }
            in
            let doc' =
              if
                existing.children = updated.children
                && existing.archived = updated.archived
                && existing.snoozed_until = updated.snoozed_until
                && existing.mail = updated.mail
              then doc
              else Ops.put_block doc updated
            in
            (doc', updated, prev_date)
        | None ->
            let blk =
              Ops.make_block ~now ~id:tbid ~collapsed:true ~children:msg_ids
                ~mail:(Some thread_meta) (thread_default_content pt)
            in
            let blk =
              { blk with created_at = pt.t_date_ms; updated_at = pt.t_date_ms }
            in
            (Ops.put_block doc blk, blk, 0.0)
      in

      (* 3. Attach new inbox threads (or bump threads that received a newer reply) *)
      if not pt.t_in_inbox then doc
      else
        match Doc.find_parent doc tbid with
        | None ->
            let cur_inbox =
              Option.value (Doc.get_page doc Doc.inbox_page_id) ~default:inbox_page
            in
            let children' =
              sort_inbox_children doc (tbid :: Ops.list_remove tbid cur_inbox.children)
            in
            Ops.put_page doc { cur_inbox with children = children' }
        | Some (Doc.Page_root pid) when pid = Doc.inbox_page_id ->
            if pt.t_date_ms > prev_date_ms then
              let cur_inbox =
                Option.value (Doc.get_page doc Doc.inbox_page_id) ~default:inbox_page
              in
              let children' = sort_inbox_children doc cur_inbox.children in
              if children' = cur_inbox.children then doc
              else Ops.put_page doc { cur_inbox with children = children' }
            else doc
        | Some _ ->
            (* Thread was filed into another page by the user: keep it there! *)
            ignore thread_blk;
            doc

let reconcile_missing_inbox_threads ~now (doc : Doc.t)
    (inbox_thread_ids : Doc.StringSet.t) : Doc.t =
  match Doc.get_page doc Doc.inbox_page_id with
  | None -> doc
  | Some inbox_page ->
      List.fold_left
        (fun acc bid ->
          match Doc.get_block acc bid with
          | Some ({ mail = Some ({ kind = Doc.Mail_thread; _ } as m); _ } as blk)
            when (not blk.archived)
                 && (not (Doc.is_block_snoozed ~now_ms:now blk))
                 && not (Doc.StringSet.mem m.thread_id inbox_thread_ids) ->
              Ops.put_block acc
                {
                  blk with
                  archived = true;
                  archived_at = Some now;
                  mail = Some { m with in_inbox = false };
                  updated_at = now;
                }
          | _ -> acc)
        doc inbox_page.children

let create ~data_dir ~get_doc ~commit_doc : t =
  let factory = Js.Unsafe.get Js.Unsafe.global (Js.string "CocyrusGmail") in
  let opts =
    Js.Unsafe.obj
      [|
        ("dataDir", Js.Unsafe.inject (Js.string data_dir));
        ( "logInfo",
          Js.Unsafe.inject (Js.wrap_callback (fun s -> log_info (Js.to_string s))) );
        ( "logErr",
          Js.Unsafe.inject (Js.wrap_callback (fun s -> log_err (Js.to_string s))) );
      |]
  in
  let client = Js.Unsafe.meth_call factory "createGmailClient" [| opts |] in
  {
    client;
    get_doc;
    commit_doc;
    syncing = false;
    sync_phase = "";
    synced_count = 0;
    total_count = 0;
    last_error = None;
    applying_from_gmail = false;
    poll_timer = None;
    wake_timer = None;
  }

let is_connected (t : t) : bool =
  Js.to_bool (Js.Unsafe.meth_call t.client "isConnected" [||])

let status_json (t : t) ~(redirect_uri : string) : Yojson.Safe.t =
  let base = json_of_js (Js.Unsafe.meth_call t.client "status" [||]) in
  let extra =
    [
      ("redirectUri", `String redirect_uri);
      ("syncing", `Bool t.syncing);
      ("syncPhase", `String t.sync_phase);
      ("syncedCount", `Int t.synced_count);
      ("totalCount", `Int t.total_count);
      ( "lastError",
        match t.last_error with Some e -> `String e | None -> `Null );
    ]
  in
  match base with
  | `Assoc fs -> `Assoc (fs @ extra)
  | _ -> `Assoc extra

let save_credentials (t : t) ~client_id ~client_secret ~(redirect_uri : string)
    : Yojson.Safe.t =
  let arg =
    Js.Unsafe.obj
      [|
        ("clientId", Js.Unsafe.inject (Js.string client_id));
        ("clientSecret", Js.Unsafe.inject (Js.string client_secret));
      |]
  in
  ignore (Js.Unsafe.meth_call t.client "saveCredentials" [| arg |]);
  status_json t ~redirect_uri

let begin_oauth (t : t) ~(redirect_uri : string) : (string, string) result =
  try
    let arg =
      Js.Unsafe.obj [| ("redirectUri", Js.Unsafe.inject (Js.string redirect_uri)) |]
    in
    let url = Js.to_string (Js.Unsafe.meth_call t.client "beginOAuth" [| arg |]) in
    Ok url
  with exn -> Error (Printexc.to_string exn)

let disconnect (t : t) ~clear_credentials ~(redirect_uri : string) :
    Yojson.Safe.t =
  let arg =
    Js.Unsafe.obj
      [| ("clearCredentials", Js.Unsafe.inject (Js.bool clear_credentials)) |]
  in
  ignore (Js.Unsafe.meth_call t.client "disconnect" [| arg |]);
  t.last_error <- None;
  status_json t ~redirect_uri

let commit_from_gmail (t : t) (f : Doc.t -> Doc.t) =
  let prev = t.get_doc () in
  let next, dirty = Doc.track_mutations (fun () -> f prev) in
  if prev != next then (
    t.applying_from_gmail <- true;
    Fun.protect
      ~finally:(fun () -> t.applying_from_gmail <- false)
      (fun () -> t.commit_doc ~dirty ~prev ~next ()))

let sync_full (t : t) ?(on_done = fun _ -> ()) () =
  if not (is_connected t) then on_done (Error "Gmail is not connected")
  else if t.syncing then on_done (Ok "Sync already in progress")
  else (
    t.syncing <- true;
    t.sync_phase <- "listing";
    t.synced_count <- 0;
    t.total_count <- 0;
    t.last_error <- None;
    let p_hist = Js.Unsafe.meth_call t.client "getCurrentProfileHistoryId" [||] in
    promise_then p_hist
      ~on_err:(fun err ->
        t.syncing <- false;
        t.sync_phase <- "";
        t.last_error <- Some err;
        log_err ("Gmail sync failed: " ^ err);
        on_done (Error err))
      ~on_ok:(fun hist_js ->
        let start_hist = Js.to_string (Js.Unsafe.coerce hist_js) in
        let p_ids = Js.Unsafe.meth_call t.client "listAllInboxThreadIds" [||] in
        promise_then p_ids
          ~on_err:(fun err ->
            t.syncing <- false;
            t.sync_phase <- "";
            t.last_error <- Some err;
            log_err ("Gmail list threads failed: " ^ err);
            on_done (Error err))
          ~on_ok:(fun ids_js ->
            let ids_arr = Js.to_array (Js.Unsafe.coerce ids_js) in
            let id_list =
              Array.to_list ids_arr
              |> List.map (fun x -> Js.to_string (Js.Unsafe.coerce x))
            in
            let total = List.length id_list in
            t.total_count <- total;
            t.sync_phase <- "fetching";
            log_info (Printf.sprintf "Gmail full sync: %d INBOX threads" total);
            (* Skip refetching threads we already have in Automerge with messages unless needed *)
            let cur_doc = t.get_doc () in
            let to_fetch =
              List.filter
                (fun tid ->
                  match Doc.get_block cur_doc (Doc.mail_thread_block_id tid) with
                  | Some { mail = Some { kind = Doc.Mail_thread; in_inbox = true; _ }; children; _ }
                    when children <> [] ->
                      false
                  | _ -> true)
                id_list
            in
            t.synced_count <- total - List.length to_fetch;
            let on_batch =
              Js.wrap_callback (fun batch_js ->
                  match json_of_js batch_js with
                  | `List xs ->
                      let parsed = List.filter_map parse_thread_json xs in
                      let n = List.length parsed in
                      commit_from_gmail t (fun d ->
                          let now = now_ms () in
                          List.fold_left (apply_parsed_thread ~now) d parsed);
                      t.synced_count <- min t.total_count (t.synced_count + n)
                  | _ -> ())
            in
            let js_to_fetch =
              Js.array (Array.of_list (List.map Js.string to_fetch))
            in
            let opts =
              Js.Unsafe.obj
                [|
                  ("concurrency", Js.Unsafe.inject 8);
                  ("batchSize", Js.Unsafe.inject 25);
                  ("onBatch", Js.Unsafe.inject on_batch);
                |]
            in
            let p_fetch =
              Js.Unsafe.meth_call t.client "fetchThreadsBatch"
                [| Js.Unsafe.inject js_to_fetch; opts |]
            in
            promise_then p_fetch
              ~on_err:(fun err ->
                t.syncing <- false;
                t.sync_phase <- "";
                t.last_error <- Some err;
                log_err ("Gmail batch fetch failed: " ^ err);
                on_done (Error err))
              ~on_ok:(fun _ ->
                let id_set = Doc.StringSet.of_list id_list in
                commit_from_gmail t (fun d ->
                    let now = now_ms () in
                    let d1 = reconcile_missing_inbox_threads ~now d id_set in
                    match Doc.get_page d1 Doc.inbox_page_id with
                    | None -> d1
                    | Some p ->
                        let sorted = sort_inbox_children d1 p.children in
                        if sorted = p.children then d1
                        else Ops.put_page d1 { p with children = sorted });
                ignore
                  (Js.Unsafe.meth_call t.client "recordSyncComplete"
                     [| Js.Unsafe.inject (Js.string start_hist) |]);
                t.syncing <- false;
                t.sync_phase <- "";
                t.synced_count <- total;
                log_info
                  (Printf.sprintf "Gmail full sync complete (%d INBOX threads)" total);
                on_done (Ok (Printf.sprintf "Synced %d inbox threads" total))))))

let sync_delta (t : t) ?(on_done = fun _ -> ()) () =
  if not (is_connected t) then on_done (Error "Gmail is not connected")
  else if t.syncing then on_done (Ok "Sync already in progress")
  else (
    t.syncing <- true;
    t.sync_phase <- "delta";
    t.last_error <- None;
    let p = Js.Unsafe.meth_call t.client "fetchHistoryDelta" [||] in
    promise_then p
      ~on_err:(fun err ->
        t.syncing <- false;
        t.sync_phase <- "";
        t.last_error <- Some err;
        log_err ("Gmail delta sync error: " ^ err);
        on_done (Error err))
      ~on_ok:(fun res_js ->
        match json_of_js res_js with
        | `Assoc fs ->
            let need_full = get_bool fs "needFullSync" false in
            let hist_id = get_str fs "historyId" "" in
            let tids =
              match List.assoc_opt "threadIds" fs with
              | Some (`List xs) ->
                  List.filter_map (function `String s -> Some s | _ -> None) xs
              | _ -> []
            in
            if need_full then (
              t.syncing <- false;
              sync_full t ~on_done ())
            else if tids = [] then (
              ignore
                (Js.Unsafe.meth_call t.client "recordSyncComplete"
                   [| Js.Unsafe.inject (Js.string hist_id) |]);
              t.syncing <- false;
              t.sync_phase <- "";
              on_done (Ok "Inbox up to date"))
            else (
              t.total_count <- List.length tids;
              t.synced_count <- 0;
              let on_batch =
                Js.wrap_callback (fun batch_js ->
                    match json_of_js batch_js with
                    | `List xs ->
                        let parsed = List.filter_map parse_thread_json xs in
                        commit_from_gmail t (fun d ->
                            let now = now_ms () in
                            List.fold_left (apply_parsed_thread ~now) d parsed);
                        t.synced_count <-
                          min t.total_count (t.synced_count + List.length parsed)
                    | _ -> ())
              in
              let js_tids = Js.array (Array.of_list (List.map Js.string tids)) in
              let opts =
                Js.Unsafe.obj
                  [|
                    ("concurrency", Js.Unsafe.inject 6);
                    ("batchSize", Js.Unsafe.inject 20);
                    ("onBatch", Js.Unsafe.inject on_batch);
                  |]
              in
              let p_fetch =
                Js.Unsafe.meth_call t.client "fetchThreadsBatch"
                  [| Js.Unsafe.inject js_tids; opts |]
              in
              promise_then p_fetch
                ~on_err:(fun err ->
                  t.syncing <- false;
                  t.sync_phase <- "";
                  t.last_error <- Some err;
                  on_done (Error err))
                ~on_ok:(fun _ ->
                  ignore
                    (Js.Unsafe.meth_call t.client "recordSyncComplete"
                       [| Js.Unsafe.inject (Js.string hist_id) |]);
                  t.syncing <- false;
                  t.sync_phase <- "";
                  on_done
                    (Ok (Printf.sprintf "Updated %d thread(s)" (List.length tids)))))
        | _ ->
            t.syncing <- false;
            t.sync_phase <- "";
            on_done (Error "Malformed history response")))

let complete_oauth (t : t) ~code ~state_token
    (cb : (unit, string) result -> unit) =
  let arg =
    Js.Unsafe.obj
      [|
        ("code", Js.Unsafe.inject (Js.string code));
        ("stateToken", Js.Unsafe.inject (Js.string state_token));
      |]
  in
  let p = Js.Unsafe.meth_call t.client "completeOAuth" [| arg |] in
  promise_then p
    ~on_err:(fun err -> cb (Error err))
    ~on_ok:(fun _ ->
      (* Kick off full initial INBOX sync in background immediately *)
      ignore (set_timeout 50 (fun () -> sync_full t ()));
      cb (Ok ()))

(* Bidirectional CRDT -> Gmail propagation when user archives, snoozes, wakes,
   reads/unreads, or files a thread out of Inbox! *)
let on_doc_changed (t : t) ~(prev : Doc.t) ~(next : Doc.t) : unit =
  if t.applying_from_gmail || not (is_connected t) || prev == next then ()
  else
    let now = now_ms () in
    let prev_inbox_set =
      match Doc.get_page prev Doc.inbox_page_id with
      | Some p -> Doc.StringSet.of_list p.children
      | None -> Doc.StringSet.empty
    in
    let next_inbox_set =
      match Doc.get_page next Doc.inbox_page_id with
      | Some p -> Doc.StringSet.of_list p.children
      | None -> Doc.StringSet.empty
    in
    let run_gmail_op label p ~on_ok =
      promise_then p ~on_ok:(fun _ -> on_ok ()) ~on_err:(fun err ->
          log_err (Printf.sprintf "Gmail %s failed: %s" label err))
    in
    let set_in_inbox_flag bid flag =
      commit_from_gmail t (fun d ->
          match Doc.get_block d bid with
          | Some ({ mail = Some m; _ } as blk) when m.in_inbox <> flag ->
              Ops.put_block d { blk with mail = Some { m with in_inbox = flag } }
          | _ -> d)
    in
    (* Walk only blocks whose physical pointer changed between prev and next *)
    let check_block bid (pb_opt : Doc.block option) (nb_opt : Doc.block option) =
      match (pb_opt, nb_opt) with
      | Some pb, Some nb when pb == nb -> ()
      | ( Some ({ mail = Some pm; _ } as pb),
          Some ({ mail = Some nm; _ } as nb) )
        when nm.kind = Doc.Mail_thread && nm.thread_id <> "" ->
          let tid = nm.thread_id in
          let prev_snz = Doc.is_block_snoozed ~now_ms:now pb in
          let next_snz = Doc.is_block_snoozed ~now_ms:now nb in
          (* 1. Archive / unarchive *)
          if (not pb.archived) && nb.archived && nm.in_inbox then
            run_gmail_op ("archive " ^ tid)
              (Js.Unsafe.meth_call t.client "archiveThread"
                 [| Js.Unsafe.inject (Js.string tid) |])
              ~on_ok:(fun () -> set_in_inbox_flag bid false)
          else if pb.archived && (not nb.archived) && not nm.in_inbox then
            run_gmail_op ("unarchive " ^ tid)
              (Js.Unsafe.meth_call t.client "unarchiveThread"
                 [| Js.Unsafe.inject (Js.string tid) |])
              ~on_ok:(fun () -> set_in_inbox_flag bid true)
          (* 2. Snooze / wake *)
          else if (not prev_snz) && next_snz && nm.in_inbox then
            run_gmail_op ("snooze " ^ tid)
              (Js.Unsafe.meth_call t.client "snoozeThread"
                 [| Js.Unsafe.inject (Js.string tid) |])
              ~on_ok:(fun () -> set_in_inbox_flag bid false)
          else if prev_snz && (not next_snz) && (not nb.archived) && not nm.in_inbox
          then
            run_gmail_op ("wake " ^ tid)
              (Js.Unsafe.meth_call t.client "unarchiveThread"
                 [| Js.Unsafe.inject (Js.string tid) |])
              ~on_ok:(fun () -> set_in_inbox_flag bid true)
          (* 3. Filed out of Inbox into another page *)
          else if
            Doc.StringSet.mem bid prev_inbox_set
            && (not (Doc.StringSet.mem bid next_inbox_set))
            && nm.in_inbox
          then
            run_gmail_op ("file " ^ tid)
              (Js.Unsafe.meth_call t.client "archiveThread"
                 [| Js.Unsafe.inject (Js.string tid) |])
              ~on_ok:(fun () -> set_in_inbox_flag bid false);
          (* 4. Read / unread toggle *)
          if pm.unread <> nm.unread then
            run_gmail_op
              (Printf.sprintf "setUnread(%b) %s" nm.unread tid)
              (Js.Unsafe.meth_call t.client "setThreadUnread"
                 [|
                   Js.Unsafe.inject (Js.string tid);
                   Js.Unsafe.inject (Js.bool nm.unread);
                 |])
              ~on_ok:(fun () -> ())
      | _ -> ()
    in
    if prev.blocks != next.blocks then
      ignore
        (Doc.StringMap.merge
           (fun bid pb nb ->
             check_block bid pb nb;
             None)
           prev.blocks next.blocks)
    else if prev_inbox_set <> next_inbox_set then
      (* Even if block object didn't change, check blocks moved out of Inbox *)
      Doc.StringSet.iter
        (fun bid ->
          if not (Doc.StringSet.mem bid next_inbox_set) then
            match Doc.get_block next bid with
            | Some { mail = Some ({ kind = Doc.Mail_thread; in_inbox = true; thread_id; _ }); _ }
              when thread_id <> "" ->
                run_gmail_op ("file " ^ thread_id)
                  (Js.Unsafe.meth_call t.client "archiveThread"
                     [| Js.Unsafe.inject (Js.string thread_id) |])
                  ~on_ok:(fun () -> set_in_inbox_flag bid false)
            | _ -> ())
        prev_inbox_set

let send_draft (t : t) ~draft_block_id ~from_addr ~to_addrs ~cc_addrs ~subject
    ~body ~thread_id ~in_reply_to ~references
    (cb : (Yojson.Safe.t, string) result -> unit) =
  if not (is_connected t) then cb (Error "Gmail is not connected")
  else
    let payload =
      Js.Unsafe.obj
        [|
          ("from", Js.Unsafe.inject (Js.string from_addr));
          ("to", Js.Unsafe.inject (Js.string to_addrs));
          ("cc", Js.Unsafe.inject (Js.string cc_addrs));
          ("subject", Js.Unsafe.inject (Js.string subject));
          ("body", Js.Unsafe.inject (Js.string body));
          ("threadId", Js.Unsafe.inject (Js.string thread_id));
          ("inReplyTo", Js.Unsafe.inject (Js.string in_reply_to));
          ("references", Js.Unsafe.inject (Js.string references));
        |]
    in
    let p = Js.Unsafe.meth_call t.client "sendEmail" [| payload |] in
    promise_then p
      ~on_err:(fun err -> cb (Error err))
      ~on_ok:(fun res_js ->
        let res_json = json_of_js res_js in
        let updated_thread_opt =
          match res_json with
          | `Assoc fs -> (
              match List.assoc_opt "thread" fs with
              | Some tj -> parse_thread_json tj
              | None -> None)
          | _ -> None
        in
        commit_from_gmail t (fun d ->
            let now = now_ms () in
            let d1 =
              if draft_block_id <> "" then fst (Ops.delete_block d draft_block_id ~now)
              else d
            in
            match updated_thread_opt with
            | Some pt -> apply_parsed_thread ~now d1 pt
            | None -> d1);
        let msg_id =
          match res_json with `Assoc fs -> get_str fs "messageId" "" | _ -> ""
        in
        let tid =
          match res_json with `Assoc fs -> get_str fs "threadId" "" | _ -> ""
        in
        cb
          (Ok
             (`Assoc
               [
                 ("ok", `Bool true);
                 ("messageId", `String msg_id);
                 ("threadId", `String tid);
               ])))

let get_message_html (t : t) ~message_id (cb : (string, string) result -> unit) =
  let p =
    Js.Unsafe.meth_call t.client "getMessageHtml"
      [| Js.Unsafe.inject (Js.string message_id) |]
  in
  promise_then p
    ~on_err:(fun err -> cb (Error err))
    ~on_ok:(fun html_js -> cb (Ok (Js.to_string (Js.Unsafe.coerce html_js))))

let get_attachment (t : t) ~message_id ~attachment_id
    (cb : (Js.Unsafe.any, string) result -> unit) =
  let p =
    Js.Unsafe.meth_call t.client "getAttachment"
      [|
        Js.Unsafe.inject (Js.string message_id);
        Js.Unsafe.inject (Js.string attachment_id);
      |]
  in
  promise_then p ~on_err:(fun err -> cb (Error err)) ~on_ok:(fun buf -> cb (Ok buf))

let start_background_loops (t : t) =
  (* 1. Initial delta/full sync on daemon startup if already connected *)
  if is_connected t then
    ignore (set_timeout 1500 (fun () -> sync_delta t ()));
  (* 2. Poll Gmail history.list every 30 seconds *)
  let rec schedule_poll () =
    t.poll_timer <-
      Some
        (set_timeout 30_000 (fun () ->
             if is_connected t && not t.syncing then sync_delta t ();
             schedule_poll ()))
  in
  schedule_poll ();
  (* 3. Wake expired snoozed items (including snoozed emails!) every 60 seconds *)
  let rec schedule_wake () =
    t.wake_timer <-
      Some
        (set_timeout 60_000 (fun () ->
             let prev = t.get_doc () in
             let (next, woke), dirty =
               Doc.track_mutations (fun () ->
                   Ops.wake_expired_snoozes ~now:(now_ms ()) prev)
             in
             if woke > 0 && prev != next then (
               t.commit_doc ~dirty ~prev ~next ();
               on_doc_changed t ~prev ~next);
             schedule_wake ()))
  in
  schedule_wake ()

let stop (t : t) =
  (match t.poll_timer with Some id -> clear_timeout id | None -> ());
  (match t.wake_timer with Some id -> clear_timeout id | None -> ());
  t.poll_timer <- None;
  t.wake_timer <- None
