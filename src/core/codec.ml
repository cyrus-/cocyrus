(* JSON persistence codec using Yojson.Safe.
   Produces a flat, CRDT-ready schema matching the Doc.t entity maps. *)

open Doc

let json_of_page_kind = function
  | Daily iso -> `List [ `String "daily"; `String iso ]
  | Normal -> `String "normal"
  | Template -> `String "template"

let page_kind_of_json = function
  | `List [ `String "daily"; `String iso ] -> Daily iso
  | `String "template" -> Template
  | _ -> Normal

let json_of_mail_kind = function
  | Mail_thread -> `String "thread"
  | Mail_message -> `String "message"
  | Mail_draft -> `String "draft"

let mail_kind_of_string = function
  | "thread" -> Some Mail_thread
  | "message" -> Some Mail_message
  | "draft" -> Some Mail_draft
  | _ -> None

let json_of_mail_attachment (a : mail_attachment) : Yojson.Safe.t =
  `Assoc
    [
      ("att_id", `String a.att_id);
      ("filename", `String a.filename);
      ("mime_type", `String a.mime_type);
      ("size", `Int a.size);
    ]

let json_of_mail_meta (m : mail_meta) : Yojson.Safe.t =
  `Assoc
    [
      ("kind", json_of_mail_kind m.kind);
      ("thread_id", `String m.thread_id);
      ("message_id", `String m.message_id);
      ("rfc_message_id", `String m.rfc_message_id);
      ("subject", `String m.subject);
      ("from_addr", `String m.from_addr);
      ("to_addrs", `String m.to_addrs);
      ("cc_addrs", `String m.cc_addrs);
      ("delivered_to", `String m.delivered_to);
      ("date_ms", `Float m.date_ms);
      ("unread", `Bool m.unread);
      ("in_inbox", `Bool m.in_inbox);
      ("has_html", `Bool m.has_html);
      ("message_count", `Int m.message_count);
      ("attachments", `List (List.map json_of_mail_attachment m.attachments));
    ]

let json_of_block (b : block) : Yojson.Safe.t =
  `Assoc
    ([
       ("id", `String b.id);
       ("content", `String b.content);
       ("children", `List (List.map (fun s -> `String s) b.children));
       ("collapsed", `Bool b.collapsed);
       ("archived", `Bool b.archived);
       ( "archived_at",
         match b.archived_at with Some ts -> `Float ts | None -> `Null );
       ( "completed_at",
         match b.completed_at with Some ts -> `Float ts | None -> `Null );
       ( "snoozed_until",
         match b.snoozed_until with Some ts -> `Float ts | None -> `Null );
       ("pomo_done", `Int b.pomo_done);
       ("created_at", `Float b.created_at);
       ("updated_at", `Float b.updated_at);
     ]
    @
    match b.mail with
    | Some m -> [ ("mail", json_of_mail_meta m) ]
    | None -> [])

let string_field obj key default =
  match List.assoc_opt key obj with Some (`String s) -> s | _ -> default

let bool_field obj key default =
  match List.assoc_opt key obj with Some (`Bool b) -> b | _ -> default

let int_field obj key default =
  match List.assoc_opt key obj with
  | Some (`Int i) -> i
  | Some (`Float f) -> int_of_float f
  | Some (`Intlit s) -> (try int_of_string s with Failure _ -> default)
  | _ -> default

let float_of_json_opt = function
  | `Float f -> Some f
  | `Int i -> Some (float_of_int i)
  | `Intlit s -> (try Some (float_of_string s) with Failure _ -> None)
  | _ -> None

let float_field obj key default =
  match List.assoc_opt key obj with
  | Some v -> Option.value (float_of_json_opt v) ~default
  | None -> default

let string_list_field obj key =
  match List.assoc_opt key obj with
  | Some (`List xs) ->
      List.filter_map (function `String s -> Some s | _ -> None) xs
  | _ -> []

let float_opt_field obj key =
  match List.assoc_opt key obj with
  | Some v -> (
      match float_of_json_opt v with
      | Some f when f > 0.0 -> Some f
      | _ -> None)
  | None -> None

let mail_attachment_of_json = function
  | `Assoc fs ->
      let att_id = string_field fs "att_id" "" in
      let filename = string_field fs "filename" "attachment" in
      if att_id = "" then None
      else
        Some
          {
            att_id;
            filename;
            mime_type = string_field fs "mime_type" "application/octet-stream";
            size = int_field fs "size" 0;
          }
  | _ -> None

let mail_meta_of_json = function
  | `Assoc fs -> (
      match mail_kind_of_string (string_field fs "kind" "") with
      | None -> None
      | Some kind ->
          let attachments =
            match List.assoc_opt "attachments" fs with
            | Some (`List xs) -> List.filter_map mail_attachment_of_json xs
            | _ -> []
          in
          Some
            {
              kind;
              thread_id = string_field fs "thread_id" "";
              message_id = string_field fs "message_id" "";
              rfc_message_id = string_field fs "rfc_message_id" "";
              subject = string_field fs "subject" "";
              from_addr = string_field fs "from_addr" "";
              to_addrs = string_field fs "to_addrs" "";
              cc_addrs = string_field fs "cc_addrs" "";
              delivered_to = string_field fs "delivered_to" "";
              date_ms = float_field fs "date_ms" 0.0;
              unread = bool_field fs "unread" false;
              in_inbox = bool_field fs "in_inbox" false;
              has_html = bool_field fs "has_html" false;
              message_count = int_field fs "message_count" 1;
              attachments;
            })
  | _ -> None

let block_of_json = function
  | `Assoc fields ->
      let id = string_field fields "id" "" in
      if id = "" then None
      else
        let mail =
          match List.assoc_opt "mail" fields with
          | Some j -> mail_meta_of_json j
          | None -> None
        in
        Some
          {
            id;
            content = string_field fields "content" "";
            children = string_list_field fields "children";
            collapsed = bool_field fields "collapsed" false;
            archived = bool_field fields "archived" false;
            archived_at = float_opt_field fields "archived_at";
            completed_at = float_opt_field fields "completed_at";
            snoozed_until = float_opt_field fields "snoozed_until";
            pomo_done = int_field fields "pomo_done" 0;
            created_at = float_field fields "created_at" 0.0;
            updated_at = float_field fields "updated_at" 0.0;
            mail;
          }
  | _ -> None

let json_of_page (p : page) : Yojson.Safe.t =
  `Assoc
    [
      ("id", `String p.id);
      ("title", `String p.title);
      ("kind", json_of_page_kind p.kind);
      ("children", `List (List.map (fun s -> `String s) p.children));
      ("pinned", `Bool p.pinned);
      ("created_at", `Float p.created_at);
    ]

let page_of_json = function
  | `Assoc fields ->
      let id = string_field fields "id" "" in
      if id = "" then None
      else
        let kind =
          match List.assoc_opt "kind" fields with
          | Some k -> page_kind_of_json k
          | None -> Normal
        in
        Some
          {
            id;
            title = string_field fields "title" "Untitled";
            kind;
            children = string_list_field fields "children";
            pinned = bool_field fields "pinned" false;
            created_at = float_field fields "created_at" 0.0;
          }
  | _ -> None

let json_of_settings (s : settings) : Yojson.Safe.t =
  `Assoc
    [
      ("daily_template_id", `String s.daily_template_id);
      ("backlog_page_id", `String s.backlog_page_id);
      ("auto_apply_daily_template", `Bool s.auto_apply_daily_template);
      ("default_pomo_minutes", `Int s.default_pomo_minutes);
      ("short_break_minutes", `Int s.short_break_minutes);
      ("long_break_minutes", `Int s.long_break_minutes);
      ("morning_hour", `Int s.morning_hour);
    ]

let settings_of_json = function
  | `Assoc fields ->
      let d = default_settings in
      {
        daily_template_id =
          string_field fields "daily_template_id" d.daily_template_id;
        backlog_page_id =
          string_field fields "backlog_page_id" d.backlog_page_id;
        auto_apply_daily_template =
          bool_field fields "auto_apply_daily_template" d.auto_apply_daily_template;
        default_pomo_minutes =
          int_field fields "default_pomo_minutes" d.default_pomo_minutes;
        short_break_minutes =
          int_field fields "short_break_minutes" d.short_break_minutes;
        long_break_minutes =
          int_field fields "long_break_minutes" d.long_break_minutes;
        morning_hour =
          max 0 (min 23 (int_field fields "morning_hour" d.morning_hour));
      }
  | _ -> default_settings

let json_of_pomo_mode = function
  | Focus -> `String "focus"
  | Short_break -> `String "short_break"
  | Long_break -> `String "long_break"

let pomo_mode_of_json = function
  | `String "short_break" -> Short_break
  | `String "long_break" -> Long_break
  | _ -> Focus

let json_of_pomo_state (p : pomo_state) : Yojson.Safe.t =
  let rem_assoc =
    List.map (fun (bid, secs) -> (bid, `Int secs)) p.block_remaining
  in
  `Assoc
    [
      ( "active_block_id",
        match p.active_block_id with Some id -> `String id | None -> `Null );
      ("mode", json_of_pomo_mode p.mode);
      ("total_secs", `Int p.total_secs);
      ("remaining_secs", `Int p.remaining_secs);
      ("running", `Bool p.running);
      ("started_at_ms", `Float p.started_at_ms);
      ("block_remaining", `Assoc rem_assoc);
      ("session_id", `String p.session_id);
      ("last_completed_session_id", `String p.last_completed_session_id);
      ("updated_at", `Float p.updated_at);
    ]

let pomo_state_of_json ~(settings : settings) = function
  | `Assoc fields ->
      let d = default_pomo_of_settings settings in
      let active_block_id =
        match List.assoc_opt "active_block_id" fields with
        | Some (`String s) when s <> "" -> Some s
        | _ -> None
      in
      let mode =
        match List.assoc_opt "mode" fields with
        | Some m -> pomo_mode_of_json m
        | None -> d.mode
      in
      let block_remaining =
        match List.assoc_opt "block_remaining" fields with
        | Some (`Assoc kvs) ->
            List.filter_map
              (fun (k, v) ->
                match v with
                | `Int n when n > 0 -> Some (k, n)
                | `Float f when f > 0.0 -> Some (k, int_of_float f)
                | _ -> None)
              kvs
            |> List.sort (fun (a, _) (b, _) -> String.compare a b)
        | _ -> []
      in
      {
        active_block_id;
        mode;
        total_secs = max 1 (int_field fields "total_secs" d.total_secs);
        remaining_secs = max 0 (int_field fields "remaining_secs" d.remaining_secs);
        running = bool_field fields "running" d.running;
        started_at_ms = float_field fields "started_at_ms" d.started_at_ms;
        block_remaining;
        session_id = string_field fields "session_id" "";
        last_completed_session_id =
          string_field fields "last_completed_session_id" "";
        updated_at = float_field fields "updated_at" 0.0;
      }
  | _ -> default_pomo_of_settings settings

let to_json (doc : t) : Yojson.Safe.t =
  let pages_json =
    StringMap.fold
      (fun id p acc -> (id, json_of_page p) :: acc)
      doc.pages []
  in
  let blocks_json =
    StringMap.fold
      (fun id b acc -> (id, json_of_block b) :: acc)
      doc.blocks []
  in
  `Assoc
    [
      ("schema_version", `Int doc.schema_version);
      ("settings", json_of_settings doc.settings);
      ("pomo", json_of_pomo_state doc.pomo);
      ("pages", `Assoc pages_json);
      ("blocks", `Assoc blocks_json);
    ]

let of_json (json : Yojson.Safe.t) : (t, string) result =
  match json with
  | `Assoc fields ->
      let schema_version = int_field fields "schema_version" 1 in
      let settings =
        match List.assoc_opt "settings" fields with
        | Some s -> settings_of_json s
        | None -> default_settings
      in
      let pomo =
        match List.assoc_opt "pomo" fields with
        | Some p -> pomo_state_of_json ~settings p
        | None -> default_pomo_of_settings settings
      in
      let pages =
        match List.assoc_opt "pages" fields with
        | Some (`Assoc kvs) ->
            List.fold_left
              (fun m (_, v) ->
                match page_of_json v with
                | Some p -> StringMap.add p.id p m
                | None -> m)
              StringMap.empty kvs
        | _ -> StringMap.empty
      in
      let blocks =
        match List.assoc_opt "blocks" fields with
        | Some (`Assoc kvs) ->
            List.fold_left
              (fun m (_, v) ->
                match block_of_json v with
                | Some b -> StringMap.add b.id b m
                | None -> m)
              StringMap.empty kvs
        | _ -> StringMap.empty
      in
      Ok { pages; blocks; settings; pomo; schema_version }
  | _ -> Error "Expected JSON object at root"

let to_string doc = Yojson.Safe.to_string (to_json doc)
let to_pretty_string doc = Yojson.Safe.pretty_to_string (to_json doc)

let of_string s =
  try
    let json = Yojson.Safe.from_string s in
    of_json json
  with Yojson.Json_error msg -> Error msg
