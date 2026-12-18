(* Embedded Streamable HTTP MCP server (JSON-RPC 2.0) for cocyrus.
   Mounted at POST /mcp in the daemon, reading directly from the live Doc.t
   and committing edits via Cocyrus_core.Ops -> Automerge CRDT so every change
   live-syncs to open browser tabs, mirrors to Markdown/git, and records an
   inspectable/revertible entry in Agent_log. *)

open Cocyrus_core
open Node_ffi

let protocol_version = "2025-03-26"
let server_name = "cocyrus"
let server_version = "0.2.0"

type sent_draft_info = {
  sd_message_id : string;
  sd_thread_id : string;
  sd_sent_at : float;
  sd_from_addr : string;
  sd_to_addrs : string;
  sd_cc_addrs : string;
  sd_subject : string;
  sd_body : string;
  sd_thread_block_id : string;
}

type outline_proposal_state = {
  op_status : string;
  op_edit_id : string;
  op_block_id : string;
  op_page_id : string;
  op_block_url : Yojson.Safe.t;
}

type sse_stream = {
  sse_id : string;
  sse_session_id : string option;
  sse_write : string -> bool;
  sse_close : unit -> unit;
  mutable sse_keepalive : Js_of_ocaml.Js.Unsafe.any option;
  mutable sse_closed : bool;
}

type mcp_session = {
  sess_id : string;
  mutable sess_tools_fp : string;
  mutable sess_last_seen_ms : float;
}

type dynamic_tool = {
  dt_name : string;
  dt_def : Yojson.Safe.t;
  dt_handler : Yojson.Safe.t -> (Yojson.Safe.t -> unit) -> unit;
}

type ctx = {
  get_doc : unit -> Doc.t;
  commit_doc : ?dirty:Doc.dirty_set -> prev:Doc.t -> next:Doc.t -> unit -> unit;
  search_index : Search_index.t;
  agent_log : Agent_log.t;
  idempotency : Mcp_idempotency.t;
  mail : Mail.t;
  ui_secret : string;
  read_email_draft_app_html : unit -> string option;
  read_outline_proposal_app_html : unit -> string option;
  sent_drafts : (string, sent_draft_info) Hashtbl.t;
  sending_drafts : (string, unit) Hashtbl.t;
  outline_proposals : (string, outline_proposal_state) Hashtbl.t;
  sessions : (string, mcp_session) Hashtbl.t;
  sse_streams : (string, sse_stream) Hashtbl.t;
  mutable dynamic_tools : dynamic_tool list;
  mutable tools_fingerprint : string;
  mutable prev_boot_tools_fingerprint : string option;
  mutable sse_event_seq : int;
  tools_fp_path : string;
}

let email_draft_app_uri = "ui://cocyrus/email-draft.html"
let email_draft_app_mime = "text/html;profile=mcp-app"
let outline_proposal_app_uri = "ui://cocyrus/outline-proposal.html"
let outline_proposal_app_mime = "text/html;profile=mcp-app"

let email_draft_app_resource_meta : Yojson.Safe.t =
  `Assoc
    [
      ("ui", `Assoc [ ("prefersBorder", `Bool false) ]);
      ("com.google.antigravity/ui", `Assoc [ ("scrollable", `Bool false) ]);
    ]

let hmac_ui_token ~(secret : string) ~(scope : string) ~(id : string) : string =
  let open Js_of_ocaml in
  let h =
    Js.Unsafe.meth_call (crypto_mod ()) "createHmac"
      [|
        Js.Unsafe.inject (Js.string "sha256");
        Js.Unsafe.inject (Js.string secret);
      |]
  in
  ignore
    (Js.Unsafe.meth_call h "update"
       [| Js.Unsafe.inject (Js.string (scope ^ ":" ^ id)) |]);
  Js.to_string
    (Js.Unsafe.meth_call h "digest" [| Js.Unsafe.inject (Js.string "hex") |])

let verify_hmac_ui_token ~(secret : string) ~(scope : string) ~(id : string)
    ~(token : string) : bool =
  let expected = hmac_ui_token ~secret ~scope ~id in
  let tok = String.trim token in
  if String.length tok <> String.length expected then false
  else
    let open Js_of_ocaml in
    let buf_ctor = Js.Unsafe.get Js.Unsafe.global (Js.string "Buffer") in
    let ba =
      Js.Unsafe.meth_call buf_ctor "from"
        [|
          Js.Unsafe.inject (Js.string expected);
          Js.Unsafe.inject (Js.string "utf8");
        |]
    in
    let bb =
      Js.Unsafe.meth_call buf_ctor "from"
        [|
          Js.Unsafe.inject (Js.string tok);
          Js.Unsafe.inject (Js.string "utf8");
        |]
    in
    Js.to_bool
      (Js.Unsafe.meth_call (crypto_mod ()) "timingSafeEqual" [| ba; bb |])

let email_draft_ui_token ~(secret : string) ~(block_id : string) : string =
  hmac_ui_token ~secret ~scope:"email_draft" ~id:block_id

let verify_email_draft_ui_token ~(secret : string) ~(block_id : string)
    ~(token : string) : bool =
  verify_hmac_ui_token ~secret ~scope:"email_draft" ~id:block_id ~token

let outline_proposal_ui_token ~(secret : string) ~(proposal_id : string) : string =
  hmac_ui_token ~secret ~scope:"outline_proposal" ~id:proposal_id

let verify_outline_proposal_ui_token ~(secret : string) ~(proposal_id : string)
    ~(token : string) : bool =
  verify_hmac_ui_token ~secret ~scope:"outline_proposal" ~id:proposal_id ~token

(* Compact instructions returned on `initialize` to avoid bloating clients that
   re-display server instructions alongside every tool schema (#8). Full
   playbooks + live category tree live in the `cocyrus://guide` resource. *)
let server_instructions =
  {|Connected to **cocyrus** (local-first outliner & task manager, Automerge CRDT).
- Pages: `long-term-todos` (categorized backlog), `today`/`yesterday`/`YYYY-MM-DD` (daily notes), and wiki pages (`[[Page Title]]`, `#tags`).
- Syntax: `TODO ` / `DOING ` / `DONE ` (never `- [ ]`), `#today` pulls a task onto Today's dashboard, `#`/`##`/`###` headings, keep `{{query:...}}`/`{{toc}}`/`{{streak:...}}` intact.
- Filing tasks: call `get_workspace_overview` + `search` (check duplicates) first, insert via `create_blocks` under the best matching parent, only add `#today` if asked, always pass a concise `reason`.
- Editing: prefer `update_block` structured fields and non-destructive `archive_block` over `permanent: true`. Read `cocyrus://guide` for full playbooks and live categories.|}

let full_guide_playbooks =
  {|You are connected to **cocyrus**, the user's personal outliner, task manager, and knowledge base (live-synced via Automerge CRDT).

## Workspace Structure & Conventions
- **Long-Term Todos** (`page: "long-term-todos"`): Master categorized to-do list organized into `# H1` top-level categories and `## H2` subcategories.
- **Daily Notes** (`page: "today"`, `"yesterday"`, or `"YYYY-MM-DD"`): Day-by-day dashboards. Tasks tagged with `#today` anywhere (especially inside Long-Term Todos) automatically appear on Today's dashboard via live queries.
- **Wiki Pages**: Normal pages for projects, meetings, notes, and ideas, connected with `[[Page Title]]` links and `#tags`.
- **Block syntax**:
  - Tasks use `TODO `, `DOING `, `DONE ` prefixes (never Markdown `- [ ]`).
  - Pull a task onto Today's dashboard by adding `#today`.
  - Optional Pomodoro timer syntax: `{{pomo:25}}` (only include if requested).
  - Headings use `# H1` / `## H2` / `### H3`.
  - Live directives like `{{query: ...}}`, `{{toc}}`, `{{streak: ...}}` should be left intact unless explicitly asked to change them.

## Playbooks

### 1. Adding a task ("add XYZ to my to-do list", "remind me to ...")
1. Call `get_workspace_overview` (or `get_page` on `"long-term-todos"` with `headings_only: true`) to see the user's ACTUAL H1/H2 category tree and heading `block_id`s.
2. Call `search` (with `page: "long-term-todos"`, `todo_status: "open"`) to check for duplicates or an existing parent project block where the item naturally belongs.
3. Choose the single best-matching existing heading or parent block and call `create_blocks` with `parent_block_id` set to that `block_id` and content prefixed with `TODO `.
4. Only add `#today` if the user explicitly asked to do it today / put it on today's list. Only create a new category heading if nothing existing fits.
5. Always pass a concise `reason` (e.g. `"Added under Deep Work > Compiler per user request"`) — it appears in the user's Recent AI Edits panel.

### 2. Querying tasks & notes ("what's on my plate?", "find notes about X")
- For today's active items: call `query` with `expr: "#today open"` (or `expr: "#today"`) and/or `get_page` on `"today"`.
- For structured filters: use `query` with cocyrus clauses (`#tag`, `!#tag`, `[[Page]]`, `from:[[Page]]`, `under:"Section"`, `open`, `todo`, `doing`, `done`, `has:pomo`, `date:today`).
- For conceptual, semantic, or keyword search across all pages and todos: use `search` (hybrid local vector + BM25). Follow up with `get_block` or `get_page` when you need full subtree context.

### 3. Editing, checking off, moving, or archiving
- Locate the exact `block_id` via `search`, `query`, or `get_page` first.
- Prefer `update_block` (`todo_status`, `add_tags`, `remove_tags`, `snoozed_until`, `archived`) so existing `#tags`, `[[links]]`, and `{{pomo:N}}` are preserved cleanly.
- Prefer `archive_block` (non-destructive) over permanent deletion (`permanent: true`) unless the user explicitly asks to permanently delete.
- All edits apply immediately to the live document and are recorded in the user's Recent AI Edits inspector with one-click jump and revert.|}

(* ---------- JSON helpers ---------- *)

let assoc_opt k = function
  | `Assoc fields -> List.assoc_opt k fields
  | _ -> None

let get_str_opt obj k =
  match assoc_opt k obj with
  | Some (`String s) -> Some s
  | _ -> None

let get_str obj k d =
  match get_str_opt obj k with
  | Some s -> s
  | None -> d

let get_int_opt obj k =
  match assoc_opt k obj with
  | Some (`Int i) -> Some i
  | Some (`Float f) -> Some (int_of_float f)
  | _ -> None

let get_bool_opt obj k =
  match assoc_opt k obj with
  | Some (`Bool b) -> Some b
  | _ -> None

let get_str_list obj k =
  match assoc_opt k obj with
  | Some (`List xs) ->
      List.filter_map (function `String s -> Some s | _ -> None) xs
  | _ -> []

(* ---------- Document resolution & formatting helpers ---------- *)

let todo_status_of_content content =
  match (Syntax.parse_block_meta content).todo with
  | Some (Syntax.Todo, _) -> Some "TODO"
  | Some (Syntax.Doing, _) -> Some "DOING"
  | Some (Syntax.Done, _) -> Some "DONE"
  | None -> None

let page_kind_str = function
  | Doc.Daily _ -> "daily"
  | Doc.Normal -> "normal"
  | Doc.Template -> "template"

let breadcrumb_of_block (doc : Doc.t) (block_id : Doc.block_id) :
    string * string * string =
  match Doc.find_lineage doc block_id with
  | None -> ("", "", "")
  | Some (pid, ancestors) ->
      let page_title =
        match Doc.get_page doc pid with
        | Some p -> p.title
        | None -> pid
      in
      let labels =
        List.filter_map
          (fun aid ->
            match Doc.get_block doc aid with
            | Some b ->
                let s = String.trim (Syntax.plain_label b.content) in
                if s = "" then None else Some s
            | None -> None)
          ancestors
      in
      (pid, page_title, String.concat " > " labels)

let resolve_page (doc : Doc.t) (spec : string) : Doc.page option =
  let raw = String.trim spec in
  let low = String.lowercase_ascii raw in
  if low = "today" then
    let iso = Date.to_iso (today_date ()) in
    Doc.get_page doc (Id.daily_page_id iso)
  else if low = "yesterday" then
    let iso = Date.to_iso (Date.prev_day (today_date ())) in
    Doc.get_page doc (Id.daily_page_id iso)
  else if low = "long-term-todos" || low = "long term todos" || low = "backlog"
  then
    match Doc.get_page doc doc.settings.backlog_page_id with
    | Some p -> Some p
    | None -> Doc.find_page_by_title doc Doc.default_backlog_title
  else
    match Date.of_iso raw with
    | Some d -> Doc.get_page doc (Id.daily_page_id (Date.to_iso d))
    | None -> (
        match Doc.get_page doc raw with
        | Some p -> Some p
        | None -> (
            match Doc.find_page_by_title doc raw with
            | Some p -> Some p
            | None ->
                (* Fallback: unique case-insensitive substring match *)
                let matches =
                  Doc.all_pages doc
                  |> List.filter (fun (p : Doc.page) ->
                         Doc.contains_ci ~needle:raw p.title)
                in
                match matches with [ p ] -> Some p | _ -> None))

let ensure_target_page ~now (doc : Doc.t) (spec : string) :
    (Doc.t * Doc.page, string) result =
  let raw = String.trim spec in
  let low = String.lowercase_ascii raw in
  if low = "today" then
    let d = today_date () in
    let doc', p =
      Ops.ensure_daily_page ~now
        ~apply_daily_template:doc.settings.auto_apply_daily_template doc d
    in
    Ok (doc', p)
  else if low = "yesterday" then
    let d = Date.prev_day (today_date ()) in
    let doc', p = Ops.ensure_daily_page ~now doc d in
    Ok (doc', p)
  else if low = "long-term-todos" || low = "long term todos" || low = "backlog"
  then
    match Doc.get_page doc doc.settings.backlog_page_id with
    | Some p -> Ok (doc, p)
    | None ->
        let doc', p = Ops.ensure_page ~now doc Doc.default_backlog_title in
        Ok (doc', p)
  else
    match Date.of_iso raw with
    | Some d ->
        let doc', p = Ops.ensure_daily_page ~now doc d in
        Ok (doc', p)
    | None -> (
        match resolve_page doc raw with
        | Some p -> Ok (doc, p)
        | None ->
            if raw = "" then Error "Empty page specifier"
            else
              let doc', p = Ops.ensure_page ~now doc raw in
              Ok (doc', p))

let parent_id_of_block (doc : Doc.t) (bid : Doc.block_id) : string option =
  match Doc.find_parent doc bid with
  | Some (Doc.Block_parent pbid) -> Some pbid
  | Some (Doc.Page_root _) | None -> None

let parent_key_of_block (doc : Doc.t) (bid : Doc.block_id) : string =
  match Doc.find_parent doc bid with
  | Some (Doc.Block_parent pbid) -> "b:" ^ pbid
  | Some (Doc.Page_root pid) -> "p:" ^ pid
  | None -> "none"

(* Deterministic revision hash for optimistic concurrency (#10).
   Covers: content, archived, snoozed_until, and parent_id. *)
let block_revision (doc : Doc.t) (blk : Doc.block) : string =
  let snooze_s =
    match blk.snoozed_until with
    | Some f -> Printf.sprintf "%.0f" f
    | None -> ""
  in
  let payload =
    Printf.sprintf "%s\000%s\000%b\000%s"
      (parent_key_of_block doc blk.id)
      blk.content blk.archived snooze_s
  in
  let hex = Digest.to_hex (Digest.string payload) in
  "rev_" ^ String.sub hex 0 12

(* Ordered child-list revision hash for position-sensitive sibling ordering
   checks (#13 review). Ordinary block text edits use block_revision and do not
   conflict when siblings are reordered; position-sensitive moves/inserts can
   pass expected_children_revision on the destination parent. *)
let children_revision (child_ids : Doc.block_id list) : string =
  let hex = Digest.to_hex (Digest.string (String.concat "," child_ids)) in
  "crev_" ^ String.sub hex 0 12

let url_encode_component (s : string) : string =
  let buf = Buffer.create (String.length s * 3 / 2) in
  String.iter
    (fun c ->
      match c with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
          Buffer.add_char buf c
      | _ -> Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents buf

let make_page_url (origin_opt : string option) (page_id : string) : Yojson.Safe.t =
  match origin_opt with
  | Some base when base <> "" && page_id <> "" ->
      `String (base ^ "/?page=" ^ url_encode_component page_id)
  | _ -> `Null

let make_block_url (origin_opt : string option) ~(page_id : string)
    ~(block_id : string) : Yojson.Safe.t =
  match origin_opt with
  | Some base when base <> "" && block_id <> "" ->
      let qs =
        if page_id <> "" then
          "page=" ^ url_encode_component page_id ^ "&block="
          ^ url_encode_component block_id
        else "block=" ^ url_encode_component block_id
      in
      `String (base ^ "/?" ^ qs)
  | _ -> `Null

let make_edits_url (origin_opt : string option) : Yojson.Safe.t =
  match origin_opt with
  | Some base when base <> "" -> `String (base ^ "/?panel=ai-edits")
  | _ -> `Null

let receipt_url_fields ~(public_origin : string option) ~(page_id : string)
    ?(block_id : string option) ?(root_ids : string list option) () :
    (string * Yojson.Safe.t) list =
  let configured =
    match public_origin with Some s when s <> "" -> true | _ -> false
  in
  let base_fields =
    [
      ("urls_configured", `Bool configured);
      ("page_url", make_page_url public_origin page_id);
      ("edits_url", make_edits_url public_origin);
    ]
  in
  let with_block =
    match block_id with
    | Some bid ->
        base_fields
        @ [ ("block_url", make_block_url public_origin ~page_id ~block_id:bid) ]
    | None -> base_fields
  in
  match root_ids with
  | None -> with_block
  | Some rids ->
      let root_urls =
        List.map
          (fun rid ->
            `Assoc
              [
                ("block_id", `String rid);
                ("url", make_block_url public_origin ~page_id ~block_id:rid);
              ])
          rids
      in
      with_block
      @ [
          ("root_block_ids", `List (List.map (fun s -> `String s) rids));
          ("root_urls", `List root_urls);
        ]

let base64url_encode (s : string) : string =
  let open Js_of_ocaml in
  let buf_ctor = Js.Unsafe.get Js.Unsafe.global (Js.string "Buffer") in
  let b =
    Js.Unsafe.meth_call buf_ctor "from"
      [| Js.Unsafe.inject (Js.string s); Js.Unsafe.inject (Js.string "utf8") |]
  in
  Js.to_string
    (Js.Unsafe.meth_call b "toString" [| Js.Unsafe.inject (Js.string "base64url") |])

let base64url_decode (s : string) : string option =
  let open Js_of_ocaml in
  try
    let buf_ctor = Js.Unsafe.get Js.Unsafe.global (Js.string "Buffer") in
    let b =
      Js.Unsafe.meth_call buf_ctor "from"
        [|
          Js.Unsafe.inject (Js.string s);
          Js.Unsafe.inject (Js.string "base64url");
        |]
    in
    let decoded =
      Js.to_string
        (Js.Unsafe.meth_call b "toString" [| Js.Unsafe.inject (Js.string "utf8") |])
    in
    if decoded = "" then None else Some decoded
  with _ -> None

(* Collect H1/H2 (up to max_level) outline headings on a page with block_ids and
   counts of open todos beneath each heading. *)
let rec count_open_todos_in_subtree ~now (doc : Doc.t) bid =
  match Doc.get_block doc bid with
  | None -> 0
  | Some blk ->
      if blk.archived || Doc.is_block_snoozed ~now_ms:now blk then 0
      else
        let self =
          match (Syntax.parse_block_meta blk.content).todo with
          | Some ((Syntax.Todo | Syntax.Doing), _) -> 1
          | _ -> 0
        in
        List.fold_left
          (fun acc cid -> acc + count_open_todos_in_subtree ~now doc cid)
          self blk.children

let collect_headings_json ~now ?(max_level = 2) (doc : Doc.t) (page : Doc.page)
    : Yojson.Safe.t list =
  let acc = ref [] in
  let rec walk depth path bid =
    match Doc.get_block doc bid with
    | None -> ()
    | Some blk ->
        if blk.archived then ()
        else
          let meta = Syntax.parse_block_meta blk.content in
          let next_path =
            if meta.heading >= 1 && meta.heading <= max_level then (
              let lvl = meta.heading in
              let label = String.trim (Syntax.plain_label blk.content) in
              let open_todos =
                List.fold_left
                  (fun n cid -> n + count_open_todos_in_subtree ~now doc cid)
                  0 blk.children
              in
              acc :=
                `Assoc
                  [
                    ("block_id", `String blk.id);
                    ("level", `Int lvl);
                    ("heading", `String label);
                    ("path", `String (String.concat " > " (List.rev (label :: path))));
                    ("open_todos", `Int open_todos);
                    ("child_count", `Int (List.length blk.children));
                    ("revision", `String (block_revision doc blk));
                  ]
                :: !acc;
              label :: path)
            else path
          in
          if depth < 4 then List.iter (walk (depth + 1) next_path) blk.children
  in
  List.iter (walk 0 []) page.children;
  List.rev !acc

(* Depth-limited structural container overview (#5): includes H1/H2/H3 headings,
   ordinary non-heading parent blocks, and TODO containers with children while
   allowing leaf non-heading tasks/notes to be suppressed. *)
let collect_containers_json ~now ~(max_depth : int) ~(suppress_leaves : bool)
    ~(max_nodes : int) (doc : Doc.t) (page : Doc.page) :
    Yojson.Safe.t list * bool =
  let acc = ref [] in
  let count = ref 0 in
  let truncated = ref false in
  let visible_children (blk : Doc.block) =
    List.filter
      (fun cid ->
        match Doc.get_block doc cid with
        | Some cb -> not cb.archived
        | None -> false)
      blk.children
  in
  let rec walk depth path parent_id bid =
    if !count >= max_nodes then truncated := true
    else
      match Doc.get_block doc bid with
      | None -> ()
      | Some blk ->
          if blk.archived then ()
          else
            let meta = Syntax.parse_block_meta blk.content in
            let vis_kids = visible_children blk in
            let child_count = List.length vis_kids in
            let has_children = child_count > 0 in
            let is_heading = meta.heading >= 1 && meta.heading <= 3 in
            let is_todo = Option.is_some meta.todo in
            let include_node =
              is_heading || has_children || not suppress_leaves
            in
            let label = String.trim (Syntax.plain_label blk.content) in
            let next_path = if label <> "" then label :: path else path in
            if include_node then (
              incr count;
              let kind =
                if meta.heading = 1 then "h1"
                else if meta.heading = 2 then "h2"
                else if meta.heading = 3 then "h3"
                else if is_todo && has_children then "todo_container"
                else if has_children then "parent"
                else "leaf"
              in
              let open_todos =
                List.fold_left
                  (fun n cid -> n + count_open_todos_in_subtree ~now doc cid)
                  0 blk.children
              in
              let full_path =
                String.concat " > " (List.rev next_path)
              in
              acc :=
                `Assoc
                  [
                    ("block_id", `String blk.id);
                    ("kind", `String kind);
                    ("level", `Int meta.heading);
                    ("depth", `Int depth);
                    ( "parent_id",
                      match parent_id with
                      | Some p -> `String p
                      | None -> `Null );
                    ("label", `String label);
                    ("content", `String blk.content);
                    ("path", `String full_path);
                    ("child_count", `Int child_count);
                    ("open_todos", `Int open_todos);
                    ("revision", `String (block_revision doc blk));
                  ]
                :: !acc);
            if depth < max_depth && has_children then
              List.iter (walk (depth + 1) next_path (Some blk.id)) vis_kids
  in
  List.iter (walk 0 [] None) page.children;
  (List.rev !acc, !truncated)

(* Unified pre-order traversal, cursor pagination (#2), and structured
   outline/tree/flat formatting (#3) for get_page and get_block. *)
type trav_node = {
  t_block : Doc.block;
  t_parent_id : string option;
  t_position : int;
  t_depth : int;
  t_visible_child_ids : Doc.block_id list;
  t_depth_omitted : bool;
}

let collect_preorder_nodes (doc : Doc.t) ~(include_archived : bool)
    ~(max_depth : int) ~(root_parent_id : string option)
    (root_ids : Doc.block_id list) : trav_node array =
  let acc = ref [] in
  let seen = Hashtbl.create 64 in
  let visible_children ids =
    List.filter
      (fun cid ->
        match Doc.get_block doc cid with
        | Some b -> include_archived || not b.archived
        | None -> false)
      ids
  in
  let rec walk depth parent_id siblings =
    List.iteri
      (fun pos bid ->
        if not (Hashtbl.mem seen bid) then
          match Doc.get_block doc bid with
          | None -> ()
          | Some blk ->
              if blk.archived && not include_archived then ()
              else (
                Hashtbl.add seen bid ();
                let vis_kids = visible_children blk.children in
                let depth_omitted = depth >= max_depth && vis_kids <> [] in
                acc :=
                  {
                    t_block = blk;
                    t_parent_id = parent_id;
                    t_position = pos;
                    t_depth = depth;
                    t_visible_child_ids = vis_kids;
                    t_depth_omitted = depth_omitted;
                  }
                  :: !acc;
                if depth < max_depth then
                  walk (depth + 1) (Some blk.id) vis_kids))
      siblings
  in
  walk 0 root_parent_id (visible_children root_ids);
  Array.of_list (List.rev !acc)

let scope_signature (nodes : trav_node array) : string =
  let buf = Buffer.create (Array.length nodes * 12) in
  Array.iter
    (fun n ->
      Buffer.add_string buf n.t_block.id;
      Buffer.add_char buf ',')
    nodes;
  String.sub (Digest.to_hex (Digest.string (Buffer.contents buf))) 0 10

let encode_cursor ~scope_key ~max_depth ~include_archived ~last_bid ~offset
    ~sig_ : string =
  let raw =
    Printf.sprintf "v1|%s|%d|%d|%s|%d|%s" scope_key max_depth
      (if include_archived then 1 else 0)
      last_bid offset sig_
  in
  base64url_encode raw

type decoded_cursor = {
  c_scope : string;
  c_max_depth : int;
  c_include_archived : bool;
  c_last_bid : string;
  c_offset : int;
  c_sig : string;
}

let decode_cursor (tok : string) : decoded_cursor option =
  match base64url_decode (String.trim tok) with
  | None -> None
  | Some raw -> (
      match String.split_on_char '|' raw with
      | [ "v1"; c_scope; d_s; a_s; c_last_bid; off_s; c_sig ] -> (
          try
            Some
              {
                c_scope;
                c_max_depth = int_of_string d_s;
                c_include_archived = a_s = "1";
                c_last_bid;
                c_offset = int_of_string off_s;
                c_sig;
              }
          with _ -> None)
      | _ -> None)

type paginated_slice = {
  slice : trav_node list;
  returned_count : int;
  total_in_scope : int;
  truncated : bool;
  depth_limited : bool;
  next_cursor : string option;
  doc_changed_since_cursor : bool;
}

let paginate_nodes ~(scope_key : string) ~(max_depth : int)
    ~(include_archived : bool) ~(max_blocks : int) ~(cursor : string option)
    (nodes : trav_node array) : (paginated_slice, string * string) result =
  let total = Array.length nodes in
  let cur_sig = scope_signature nodes in
  let start_res =
    match cursor with
    | None -> Ok (0, false)
    | Some c_raw when String.trim c_raw = "" -> Ok (0, false)
    | Some c_raw -> (
        match decode_cursor c_raw with
        | None ->
            Error ("invalid_cursor", "Malformed continuation cursor; restart without cursor.")
        | Some c ->
            if
              c.c_scope <> scope_key || c.c_max_depth <> max_depth
              || c.c_include_archived <> include_archived
            then
              Error
                ( "invalid_cursor",
                  "Cursor does not match this request's scope, max_depth, or include_archived parameters."
                )
            else if
              c.c_sig = cur_sig && c.c_offset > 0 && c.c_offset <= total
              && nodes.(c.c_offset - 1).t_block.id = c.c_last_bid
            then Ok (c.c_offset, false)
            else
              (* Document changed between reads: find anchor block in current scope *)
              let found = ref None in
              for i = 0 to total - 1 do
                if !found = None && nodes.(i).t_block.id = c.c_last_bid then
                  found := Some i
              done;
              match !found with
              | Some idx -> Ok (idx + 1, true)
              | None ->
                  Error
                    ( "stale_cursor",
                      Printf.sprintf
                        "Cursor anchor block %s is no longer present in this scope (deleted or moved). Restart without cursor."
                        c.c_last_bid ))
  in
  match start_res with
  | Error e -> Error e
  | Ok (start_idx, doc_changed) ->
      let start_idx = max 0 (min total start_idx) in
      let stop_idx = min total (start_idx + max_blocks) in
      let slice_rev = ref [] in
      for i = start_idx to stop_idx - 1 do
        slice_rev := nodes.(i) :: !slice_rev
      done;
      let slice = List.rev !slice_rev in
      let returned_count = List.length slice in
      let truncated = stop_idx < total in
      let depth_limited = List.exists (fun n -> n.t_depth_omitted) slice in
      let next_cursor =
        if truncated && returned_count > 0 then
          let last_node = nodes.(stop_idx - 1) in
          Some
            (encode_cursor ~scope_key ~max_depth ~include_archived
               ~last_bid:last_node.t_block.id ~offset:stop_idx ~sig_:cur_sig)
        else None
      in
      Ok
        {
          slice;
          returned_count;
          total_in_scope = total;
          truncated;
          depth_limited;
          next_cursor;
          doc_changed_since_cursor = doc_changed;
        }

let render_slice_outline ~now (doc : Doc.t) (slice : trav_node list) : string =
  let buf = Buffer.create 1024 in
  List.iter
    (fun n ->
      let blk = n.t_block in
      for _ = 1 to n.t_depth do
        Buffer.add_string buf "  "
      done;
      Buffer.add_string buf "- [";
      Buffer.add_string buf blk.id;
      Buffer.add_string buf "] ";
      Buffer.add_string buf blk.content;
      let flags = ref [] in
      if blk.archived then flags := "archived" :: !flags;
      if Doc.is_block_snoozed ~now_ms:now blk then flags := "snoozed" :: !flags;
      (match blk.mail with
      | Some { kind = Doc.Mail_thread; unread = true; _ } ->
          flags := "unread" :: !flags
      | Some { kind = Doc.Mail_draft; _ } -> flags := "draft" :: !flags
      | _ -> ());
      if blk.pomo_done > 0 then
        flags := Printf.sprintf "pomo_done:%d" blk.pomo_done :: !flags;
      if !flags <> [] then (
        Buffer.add_string buf "  {";
        Buffer.add_string buf (String.concat ", " (List.rev !flags));
        Buffer.add_char buf '}');
      Buffer.add_char buf '\n';
      if n.t_depth_omitted then (
        for _ = 1 to n.t_depth + 1 do
          Buffer.add_string buf "  "
        done;
        Buffer.add_string buf
          (Printf.sprintf "... (%d nested child blocks omitted by max_depth)\n"
             (List.length n.t_visible_child_ids))))
    slice;
  ignore doc;
  Buffer.contents buf

let render_slice_flat ~now (doc : Doc.t) (slice : trav_node list) :
    Yojson.Safe.t =
  let in_slice = Hashtbl.create (max 16 (List.length slice)) in
  List.iter (fun n -> Hashtbl.replace in_slice n.t_block.id ()) slice;
  `List
    (List.map
       (fun n ->
         let blk = n.t_block in
         let child_count = List.length n.t_visible_child_ids in
         let children_truncated =
           (not n.t_depth_omitted)
           && List.exists
                (fun cid -> not (Hashtbl.mem in_slice cid))
                n.t_visible_child_ids
         in
         `Assoc
           ([
              ("block_id", `String blk.id);
              ( "parent_id",
                match n.t_parent_id with Some p -> `String p | None -> `Null );
              ("position", `Int n.t_position);
              ("depth", `Int n.t_depth);
              ("content", `String blk.content);
              ( "todo_status",
                match todo_status_of_content blk.content with
                | Some s -> `String s
                | None -> `Null );
              ("archived", `Bool blk.archived);
              ("snoozed", `Bool (Doc.is_block_snoozed ~now_ms:now blk));
              ("pomo_done", `Int blk.pomo_done);
              ("revision", `String (block_revision doc blk));
              ("child_count", `Int child_count);
              ("children_omitted", `Bool n.t_depth_omitted);
              ("children_truncated", `Bool children_truncated);
            ]
           @
           match blk.mail with
           | Some m -> [ ("mail", Codec.json_of_mail_meta m) ]
           | None -> []))
       slice)

let render_slice_tree ~now (doc : Doc.t) (slice : trav_node list) :
    Yojson.Safe.t =
  let in_slice = Hashtbl.create (max 16 (List.length slice)) in
  let by_parent : (string, trav_node list) Hashtbl.t = Hashtbl.create 32 in
  List.iter (fun n -> Hashtbl.replace in_slice n.t_block.id ()) slice;
  let roots = ref [] in
  List.iter
    (fun n ->
      match n.t_parent_id with
      | Some pid when Hashtbl.mem in_slice pid ->
          let prev = Option.value (Hashtbl.find_opt by_parent pid) ~default:[] in
          Hashtbl.replace by_parent pid (n :: prev)
      | _ -> roots := n :: !roots)
    slice;
  let rec build_node n =
    let blk = n.t_block in
    let child_count = List.length n.t_visible_child_ids in
    let kids =
      Option.value (Hashtbl.find_opt by_parent blk.id) ~default:[] |> List.rev
    in
    let children_truncated =
      (not n.t_depth_omitted)
      && List.exists
           (fun cid -> not (Hashtbl.mem in_slice cid))
           n.t_visible_child_ids
    in
    `Assoc
      ([
         ("block_id", `String blk.id);
         ( "parent_id",
           match n.t_parent_id with Some p -> `String p | None -> `Null );
         ("position", `Int n.t_position);
         ("depth", `Int n.t_depth);
         ("content", `String blk.content);
         ( "todo_status",
           match todo_status_of_content blk.content with
           | Some s -> `String s
           | None -> `Null );
         ("archived", `Bool blk.archived);
         ("snoozed", `Bool (Doc.is_block_snoozed ~now_ms:now blk));
         ("pomo_done", `Int blk.pomo_done);
         ("revision", `String (block_revision doc blk));
         ("child_count", `Int child_count);
         ("children_omitted", `Bool n.t_depth_omitted);
         ("children_truncated", `Bool children_truncated);
         ("children", `List (List.map build_node kids));
       ]
      @
      match blk.mail with
      | Some m -> [ ("mail", Codec.json_of_mail_meta m) ]
      | None -> [])
  in
  `List (List.map build_node (List.rev !roots))

let render_outline_tree ~now (doc : Doc.t) ~(include_archived : bool)
    ~(max_depth : int) ~(max_blocks : int) (root_ids : Doc.block_id list) :
    string * int * bool =
  let nodes =
    collect_preorder_nodes doc ~include_archived ~max_depth
      ~root_parent_id:None root_ids
  in
  match
    paginate_nodes ~scope_key:"inline" ~max_depth ~include_archived ~max_blocks
      ~cursor:None nodes
  with
  | Ok p ->
      (render_slice_outline ~now doc p.slice, p.returned_count, p.truncated)
  | Error _ -> ("", 0, false)

(* ---------- Dynamic live guide resource ---------- *)

let build_live_guide ~now (doc : Doc.t) : string =
  let buf = Buffer.create 2048 in
  Buffer.add_string buf full_guide_playbooks;
  Buffer.add_string buf "\n\n## Current Live Workspace Snapshot\n";
  Buffer.add_string buf
    (Printf.sprintf "- Today: %s\n" (Date.to_iso (today_date ())));
  (match resolve_page doc "long-term-todos" with
  | None -> ()
  | Some p ->
      Buffer.add_string buf "\n### Long-Term Todos Categories (use these block_ids as parent_block_id)\n";
      let headings = collect_headings_json ~now ~max_level:2 doc p in
      List.iter
        (fun h ->
          let bid = get_str h "block_id" "" in
          let lvl = Option.value (get_int_opt h "level") ~default:1 in
          let label = get_str h "heading" "" in
          let open_t = Option.value (get_int_opt h "open_todos") ~default:0 in
          let indent = if lvl <= 1 then "" else "  " in
          Buffer.add_string buf
            (Printf.sprintf "%s- [%s] %s (%d open todos)\n" indent bid label open_t))
        headings);
  let pinned = Doc.pinned_pages doc in
  if pinned <> [] then (
    Buffer.add_string buf "\n### Pinned Pages\n";
    List.iter
      (fun (p : Doc.page) ->
        Buffer.add_string buf (Printf.sprintf "- `%s` — %s\n" p.id p.title))
      pinned);
  Buffer.contents buf

(* ---------- Tool definitions (JSON Schema) ---------- *)

let tool_def ~name ~description ~properties ?(required = [])
    ?(meta : Yojson.Safe.t option) () : Yojson.Safe.t =
  let base =
    [
      ("name", `String name);
      ("description", `String description);
      ( "inputSchema",
        `Assoc
          [
            ("type", `String "object");
            ("properties", `Assoc properties);
            ("required", `List (List.map (fun s -> `String s) required));
          ] );
    ]
  in
  match meta with
  | Some m -> `Assoc (base @ [ ("_meta", m) ])
  | None -> `Assoc base

let prop_str desc =
  `Assoc [ ("type", `String "string"); ("description", `String desc) ]

let prop_int desc =
  `Assoc [ ("type", `String "integer"); ("description", `String desc) ]

let prop_bool desc =
  `Assoc [ ("type", `String "boolean"); ("description", `String desc) ]

let prop_enum vals desc =
  `Assoc
    [
      ("type", `String "string");
      ("enum", `List (List.map (fun s -> `String s) vals));
      ("description", `String desc);
    ]

let prop_str_arr desc =
  `Assoc
    [
      ("type", `String "array");
      ("items", `Assoc [ ("type", `String "string") ]);
      ("description", `String desc);
    ]

let tools_list_json : Yojson.Safe.t =
  `List
    [
      tool_def ~name:"get_workspace_overview"
        ~description:
          "Start here when orienting yourself or deciding where to place a new todo. Returns today's date, Long-Term Todos H1/H2 categories, pinned pages, recent daily pages, and search index status. Set include_containers=true for a depth-limited structural overview including H3s, non-heading parents, and project TODO containers with children."
        ~properties:
          [
            ( "include_containers",
              prop_bool
                "If true, include a depth-limited containers list covering H1/H2/H3 headings, non-heading parents, and TODO containers with children (default: false)."
            );
            ( "page",
              prop_str
                "Optional page for containers overview (default: \"long-term-todos\")."
            );
            ( "max_depth",
              prop_int
                "Max container traversal depth when include_containers=true (1-8, default: 3)."
            );
            ( "suppress_leaves",
              prop_bool
                "When include_containers=true, omit non-heading leaf blocks with no children (default: true)."
            );
            ( "max_nodes",
              prop_int
                "Max container nodes to return when include_containers=true (1-500, default: 200)."
            );
          ]
        ();
      tool_def ~name:"search"
        ~description:
          "Hybrid semantic (local vector embeddings) + keyword (BM25) search across all blocks in cocyrus. Each block is indexed with its page title and ancestor breadcrumb context. Use this for conceptual lookups, finding related todos/notes, or checking for duplicates before adding a task."
        ~properties:
          [
            ("query", prop_str "Natural-language or keyword search query.");
            ( "page",
              prop_str
                "Optional page filter (page_id, title, \"today\", or \"long-term-todos\")."
            );
            ( "under",
              prop_str
                "Optional case-insensitive substring filter on ancestor heading/breadcrumb (e.g. \"Deep Work\")."
            );
            ( "todo_status",
              prop_enum [ "any"; "open"; "done"; "any_todo" ]
                "Filter by task state (default: \"any\")." );
            ( "include_archived",
              prop_bool "Include archived blocks (default: false)." );
            ( "mode",
              prop_enum [ "hybrid"; "keyword"; "semantic" ]
                "Search mode (default: \"hybrid\")." );
            ( "group_by_page",
              prop_bool
                "If true, also return results grouped by page in grouped_by_page (default: false)."
            );
            ( "include_parent",
              prop_bool
                "If true, include direct parent preview on each hit (default: false)."
            );
            ( "context_children",
              prop_int
                "Number of direct child previews to include per hit (0-10, default: 5)."
            );
            ("limit", prop_int "Max results to return (1-50, default: 15).");
          ]
        ~required:[ "query" ] ();
      tool_def ~name:"find_related"
        ~description:
          "Find related notes, explicit backlinks ([[Page]] and ((block_id))), optional unlinked mentions, and semantic/BM25 similarity matches seeded from a block_id or page. Distinguishes explicit_backlink, unlinked_mention, semantic, and keyword_fallback hits, and optionally groups results by page with bounded parent/child context."
        ~properties:
          [
            ( "block_id",
              prop_str
                "Seed block ID for similarity, backlinks, and mentions (provide block_id or page)."
            );
            ( "page",
              prop_str
                "Seed page identifier (used if block_id is omitted, or to specify page context)."
            );
            ( "exclude_same_page",
              prop_bool
                "Exclude matches on the seed block's own page (default: true)."
            );
            ( "include_backlinks",
              prop_bool
                "Include explicit [[Page]] and ((block_id)) backlinks (default: true)."
            );
            ( "include_unlinked_mentions",
              prop_bool
                "Include unlinked case-insensitive textual mentions of the seed title/heading (default: false)."
            );
            ( "include_semantic",
              prop_bool
                "Include embedding similarity matches, with automatic BM25 fallback when embeddings are unavailable (default: true)."
            );
            ( "include_archived",
              prop_bool "Include archived blocks (default: false)." );
            ( "group_by_page",
              prop_bool
                "Include unified grouped_by_page summary with bounded parent/child context (default: true)."
            );
            ( "context_children",
              prop_int
                "Number of child previews per hit (0-10, default: 3)." );
            ( "limit",
              prop_int "Max results per match category (1-50, default: 15)." );
          ]
        ();
      tool_def ~name:"query"
        ~description:
          "Evaluate cocyrus's native structured query DSL across the workspace. Examples: \"#today open\", \"under:\\\"Deep Work\\\" #today\", \"from:[[Long-Term Todos]] doing\", \"[[Project X]]\", \"has:pomo\"."
        ~properties:
          [
            ( "expr",
              prop_str
                "Query expression (without surrounding {{query: ...}})." );
            ( "context_date",
              prop_str
                "Optional YYYY-MM-DD date for date:today clauses (defaults to today)."
            );
            ("limit", prop_int "Max results to return (default: 50).");
          ]
        ~required:[ "expr" ] ();
      tool_def ~name:"list_pages"
        ~description:
          "List pages in cocyrus with titles, IDs, kinds, and block counts."
        ~properties:
          [
            ( "kind",
              prop_enum [ "all"; "normal"; "daily"; "pinned"; "template" ]
                "Filter pages by kind (default: \"all\")." );
            ("search", prop_str "Optional case-insensitive title substring filter.");
            ("limit", prop_int "Max pages to return (default: 50).");
          ]
        ();
      tool_def ~name:"get_page"
        ~description:
          "Read a page as a compact indented outline (default), structured JSON tree (format=\"tree\"), or pre-order flat array (format=\"flat\"). Supports pagination via max_blocks + cursor; resumes cleanly after anchor block (returns stale_cursor if anchor is removed). Tip: for multi-page programmatic reassembly, format=\"flat\" is simplest (every node carries parent_id and position); with format=\"tree\", any continuation node whose parent appeared on an earlier page is emitted at top level with its parent_id preserved so you can attach it to that parent's children. Set headings_only=true to inspect H1-H3 headings."
        ~properties:
          [
            ( "page",
              prop_str
                "Page identifier: page_id, title, \"today\", \"yesterday\", \"long-term-todos\", or \"YYYY-MM-DD\"."
            );
            ( "headings_only",
              prop_bool
                "If true, return only H1/H2/H3 headings with block_ids and open todo counts (default: false)."
            );
            ( "format",
              prop_enum [ "outline"; "tree"; "flat" ]
                "Output format: \"outline\" (compact indented text, default), \"tree\" (nested JSON objects), or \"flat\" (pre-order JSON array with parent_id & position)."
            );
            ( "include_archived",
              prop_bool "Include archived blocks (default: false)." );
            ("max_depth", prop_int "Max nesting depth (default: 8).");
            ("max_blocks", prop_int "Max blocks per page (1-1000, default: 250).");
            ( "cursor",
              prop_str
                "Continuation cursor returned as next_cursor from a previous truncated call."
            );
          ]
        ~required:[ "page" ] ();
      tool_def ~name:"get_block"
        ~description:
          "Read a specific block's subtree, revision hash, children_revision (ordered child-list hash for position-sensitive edits), breadcrumb path, metadata, and references. Supports format=\"outline\"|\"tree\"|\"flat\" and pagination via max_blocks + cursor (prefer format=\"flat\" when stitching multiple pages; for format=\"tree\", attach continuation top-level nodes by parent_id)."
        ~properties:
          [
            ("block_id", prop_str "Target block ID.");
            ( "format",
              prop_enum [ "outline"; "tree"; "flat" ]
                "Output format: \"outline\" (default), \"tree\", or \"flat\"." );
            ( "include_archived",
              prop_bool "Include archived child blocks (default: false)." );
            ("max_depth", prop_int "Max child depth (default: 6).");
            ("max_blocks", prop_int "Max blocks per page (1-1000, default: 200).");
            ( "cursor",
              prop_str
                "Continuation cursor returned as next_cursor from a previous truncated call."
            );
          ]
        ~required:[ "block_id" ] ();
      tool_def ~name:"create_blocks"
        ~description:
          "Create one or more blocks (including nested children) inside a page or under a specific parent_block_id. For todos, prefix content with \"TODO \" and place under the best-matching H1/H2 heading in Long-Term Todos (check get_workspace_overview first). Live-syncs immediately and logs to Recent AI Edits."
        ~properties:
          [
            ( "page",
              prop_str
                "Target page (page_id, title, \"today\", \"long-term-todos\", or \"YYYY-MM-DD\"). Required if parent_block_id is omitted; creates the page if needed."
            );
            ( "parent_block_id",
              prop_str
                "Target parent block ID (e.g. a category heading in Long-Term Todos). Preferred over top-level page insertion when filing categorized todos."
            );
            ( "content",
              prop_str
                "Single block content string (shorthand when creating one block)."
            );
            ( "blocks",
              `Assoc
                [
                  ("type", `String "array");
                  ( "description",
                    `String
                      "Array of blocks to create: each item is { content: string, children?: [...] }."
                  );
                  ("items", `Assoc [ ("type", `String "object") ]);
                ] );
            ( "position",
              prop_enum [ "bottom"; "top"; "after" ]
                "Where to insert under the parent (default: \"bottom\"). Use \"after\" with after_block_id."
            );
            ( "after_block_id",
              prop_str "Sibling block_id to insert immediately after when position=\"after\"."
            );
            ( "expected_children_revision",
              prop_str
                "Optional children_revision hash of the target parent/page to detect concurrent sibling reorders before inserting."
            );
            ( "idempotency_key",
              prop_str
                "Optional caller- and workspace-scoped idempotency key (24h retention, persists across restarts). Replaying with the same payload returns the original receipt without duplicating writes; reusing with a different payload fails with idempotency_conflict."
            );
            ( "reason",
              prop_str
                "Short human-readable explanation shown in the user's Recent AI Edits panel."
            );
          ]
        ();
      tool_def ~name:"update_block"
        ~description:
          "Update an existing block's content, task status, tags, Pomodoro minutes, snooze date, or archived state. Pass expected_revision (from reads; covers content, archived, snoozed_until, parent_id) to fail safely with revision_conflict if the user edited the block mid-task."
        ~properties:
          [
            ("block_id", prop_str "Target block ID.");
            ( "expected_revision",
              prop_str
                "Optional optimistic-concurrency revision hash from a prior read (covers content, archived, snoozed_until, parent_id)."
            );
            ("content", prop_str "Optional full replacement text for the block.");
            ( "todo_status",
              prop_enum [ "TODO"; "DOING"; "DONE"; "none" ]
                "Optional new task status (\"none\" strips TODO/DOING/DONE prefix)."
            );
            ( "add_tags",
              prop_str_arr
                "Tags to add (e.g. [\"today\"] adds #today if not already present)."
            );
            ("remove_tags", prop_str_arr "Tags to remove (e.g. [\"today\"]).");
            ( "pomo_minutes",
              prop_int "Optional Pomodoro duration in minutes to attach (e.g. 25)."
            );
            ( "snoozed_until",
              prop_str
                "Optional ISO date/timestamp (e.g. \"2026-12-10\") to snooze until, or \"\" to unsnooze."
            );
            ("archived", prop_bool "Set archived state (true/false).");
            ( "idempotency_key",
              prop_str "Optional idempotency key (24h persistent retention)." );
            ( "reason",
              prop_str
                "Short human-readable explanation shown in the user's Recent AI Edits panel."
            );
          ]
        ~required:[ "block_id" ] ();
      tool_def ~name:"move_block"
        ~description:
          "Move a block (and its entire subtree) to a new location (inside, before, or after target_block_id — works across pages). Supports expected_revision (source block), expected_children_revision (destination parent sibling order), and idempotency_key; one-click revertible."
        ~properties:
          [
            ("source_block_id", prop_str "Block ID to move.");
            ("target_block_id", prop_str "Destination block ID.");
            ( "placement",
              prop_enum [ "inside"; "before"; "after" ]
                "Where relative to target_block_id (default: \"inside\")." );
            ( "expected_revision",
              prop_str
                "Optional optimistic-concurrency revision hash for source_block_id (covers content, archived, snoozed_until, parent_id; ignores sibling index)."
            );
            ( "expected_children_revision",
              prop_str
                "Optional children_revision hash of the destination parent (target_block_id for inside, or target's parent for before/after) to fail with children_revision_conflict if siblings were reordered."
            );
            ( "idempotency_key",
              prop_str "Optional idempotency key (24h persistent retention)." );
            ( "reason",
              prop_str
                "Short human-readable explanation shown in the user's Recent AI Edits panel."
            );
          ]
        ~required:[ "source_block_id"; "target_block_id" ] ();
      tool_def ~name:"archive_block"
        ~description:
          "Archive a block (default, non-destructive — moves it into the collapsed Archived drawer). Set permanent=true ONLY if the user explicitly asked to permanently delete it. Supports optional expected_revision and idempotency_key."
        ~properties:
          [
            ("block_id", prop_str "Block ID to archive or delete.");
            ( "expected_revision",
              prop_str
                "Optional optimistic-concurrency revision hash for block_id."
            );
            ( "permanent",
              prop_bool
                "If true, permanently delete the block and its subtree (default: false — archives instead)."
            );
            ( "idempotency_key",
              prop_str "Optional idempotency key (24h persistent retention)." );
            ( "reason",
              prop_str
                "Short human-readable explanation shown in the user's Recent AI Edits panel."
            );
          ]
        ~required:[ "block_id" ] ();
      tool_def ~name:"apply_edits"
        ~description:
          "Apply a sequence of mixed outline edits (create_block, update_block, move_block, archive_block) atomically as ONE reversible AI edit. Supports temp_id references across operations, expected_revision preconditions, cycle/reference validation before commit, dry_run=true, and idempotency_key."
        ~properties:
          [
            ( "operations",
              `Assoc
                [
                  ("type", `String "array");
                  ( "description",
                    `String
                      "Ordered operations: { op: \"create_block\"|\"update_block\"|\"move_block\"|\"archive_block\", temp_id?, ... }. Earlier temp_ids can be referenced in later parent_block_id, after_block_id, block_id, source_block_id, or target_block_id fields."
                  );
                  ("items", `Assoc [ ("type", `String "object") ]);
                ] );
            ( "dry_run",
              prop_bool
                "If true, validate all operations and return the resolved id_map without mutating the document (default: false)."
            );
            ( "idempotency_key",
              prop_str "Optional idempotency key (24h persistent retention)." );
            ( "reason",
              prop_str
                "Single human-readable summary shown in the user's Recent AI Edits panel."
            );
          ]
        ~required:[ "operations" ] ();
      tool_def ~name:"import_markdown"
        ~description:
          "Import a Markdown document into a page or under parent_block_id as structured outline blocks (headings, paragraphs, nested lists, fenced code kept intact, checkboxes -> TODO/DONE, zero empty blocks). Tables are preserved verbatim as Markdown blocks by default (table_mode=\"markdown\") or expanded into nested lists (table_mode=\"list\"); use mode=\"raw\" to store the entire Markdown verbatim in one block. Revertible as a single AI edit."
        ~properties:
          [
            ("markdown", prop_str "Markdown text to import.");
            ( "page",
              prop_str
                "Target page (page_id, title, \"today\", \"long-term-todos\", or \"YYYY-MM-DD\"). Required if parent_block_id is omitted; creates the page if needed."
            );
            ( "parent_block_id",
              prop_str "Optional parent block ID to import under." );
            ( "position",
              prop_enum [ "bottom"; "top"; "after" ]
                "Where to insert under the parent (default: \"bottom\")." );
            ( "after_block_id",
              prop_str "Sibling block_id when position=\"after\"." );
            ( "mode",
              prop_enum [ "outline"; "raw" ]
                "\"outline\" (default, parses into nested cocyrus blocks) or \"raw\" (stores original Markdown verbatim in one block)." );
            ( "table_mode",
              prop_enum [ "markdown"; "list" ]
                "How to import pipe tables in outline mode: \"markdown\" (default, preserves pipe table verbatim in one block) or \"list\" (converts rows to nested key-value items)." );
            ( "idempotency_key",
              prop_str "Optional idempotency key (24h persistent retention)." );
            ( "reason",
              prop_str
                "Short human-readable explanation shown in the user's Recent AI Edits panel."
            );
          ]
        ~required:[ "markdown" ] ();
      tool_def ~name:"export_markdown"
        ~description:
          "Export a page or block subtree as Markdown. Supports format=\"document\" (clean standard Markdown with headings, paragraphs, lists, code fences, tables) or format=\"outline\" (cocyrus indented bullet Markdown)."
        ~properties:
          [
            ( "page",
              prop_str
                "Page identifier to export (provide either page or block_id)."
            );
            ( "block_id",
              prop_str
                "Subtree root block_id to export (provide either page or block_id)."
            );
            ( "format",
              prop_enum [ "document"; "outline" ]
                "Export style: \"document\" (default) or \"outline\"." );
            ( "include_archived",
              prop_bool "Include archived blocks (default: false)." );
            ("max_depth", prop_int "Max nesting depth (default: 12).");
          ]
        ();
      tool_def ~name:"create_email_draft"
        ~description:
          "Create an email draft block in Inbox (or as a reply draft under an existing Gmail thread block) for the user to review, edit in-chat or in Cocyrus, and manually click Send. Never sends email directly."
        ~properties:
          [
            ( "thread_block_id",
              prop_str
                "Optional Mail_thread block_id to reply under (auto-populates To, Subject, From Send-As alias, and threading headers)."
            );
            ( "reply_all",
              prop_bool
                "When replying to thread_block_id, include Cc/other recipients (default: false)."
            );
            ("to", prop_str "Recipient email address(es). Required for new emails; overrides auto-filled To on replies.");
            ("cc", prop_str "Optional Cc address(es).");
            ("from", prop_str "Optional Send-As From email address (defaults to thread's delivered_to alias).");
            ("subject", prop_str "Email subject (auto-prefixed with 'Re: ' on replies if omitted).");
            ("body", prop_str "Draft email body text.");
            ( "idempotency_key",
              prop_str "Optional idempotency key (24h persistent retention)." );
            ( "reason",
              prop_str
                "Short human-readable explanation shown in the user's Recent AI Edits panel."
            );
          ]
        ~required:[ "body" ]
        ~meta:
          (`Assoc
            [ ("ui", `Assoc [ ("resourceUri", `String email_draft_app_uri) ]) ])
        ();
      tool_def ~name:"app_get_email_draft"
        ~description:
          "MCP App UI internal tool (visibility: app only). Reads live state of an email draft block for the inline composer. Do not call directly from a language model."
        ~properties:
          [ ("block_id", prop_str "Email draft block_id to inspect.") ]
        ~required:[ "block_id" ]
        ~meta:
          (`Assoc
            [ ("ui", `Assoc [ ("visibility", `List [ `String "app" ]) ]) ])
        ();
      tool_def ~name:"app_save_email_draft"
        ~description:
          "MCP App UI internal tool (visibility: app only). Persists user edits from the inline email draft composer into Cocyrus. Do not call directly from a language model."
        ~properties:
          [
            ("block_id", prop_str "Email draft block_id to update.");
            ("ui_token", prop_str "UI authorization token issued to the inline composer.");
            ("from", prop_str "Send-As From email address.");
            ("to", prop_str "Recipient email address(es).");
            ("cc", prop_str "Cc email address(es).");
            ("subject", prop_str "Email subject.");
            ("body", prop_str "Email body text.");
          ]
        ~required:[ "block_id"; "ui_token" ]
        ~meta:
          (`Assoc
            [ ("ui", `Assoc [ ("visibility", `List [ `String "app" ]) ]) ])
        ();
      tool_def ~name:"app_send_email_draft"
        ~description:
          "MCP App UI internal tool (visibility: app only). Sends an email draft via Gmail ONLY when the user explicitly clicks Send in the inline composer UI. Never call from a language model."
        ~properties:
          [
            ("block_id", prop_str "Email draft block_id to send.");
            ("ui_token", prop_str "UI authorization token issued to the inline composer.");
            ("from", prop_str "Send-As From email address.");
            ("to", prop_str "Recipient email address(es).");
            ("cc", prop_str "Cc email address(es).");
            ("subject", prop_str "Email subject.");
            ("body", prop_str "Email body text.");
          ]
        ~required:[ "block_id"; "ui_token" ]
        ~meta:
          (`Assoc
            [ ("ui", `Assoc [ ("visibility", `List [ `String "app" ]) ]) ])
        ();
      tool_def ~name:"app_discard_email_draft"
        ~description:
          "MCP App UI internal tool (visibility: app only). Discards an email draft block when the user clicks Discard in the inline composer UI. Do not call directly from a language model."
        ~properties:
          [
            ("block_id", prop_str "Email draft block_id to discard.");
            ("ui_token", prop_str "UI authorization token issued to the inline composer.");
          ]
        ~required:[ "block_id"; "ui_token" ]
        ~meta:
          (`Assoc
            [ ("ui", `Assoc [ ("visibility", `List [ `String "app" ]) ]) ])
        ();
      tool_def ~name:"propose_outline_edit"
        ~description:
          "Propose an addition (single node or nested outline subtree) or an edit to an existing Cocyrus block for the user to inspect in context, edit directly with Cocyrus's own outliner UI, adjust placement above/below siblings, and explicitly click Apply or Discard. Never modifies Cocyrus until the user clicks Apply."
        ~properties:
          [
            ( "mode",
              prop_enum [ "insert"; "edit" ]
                "Optional mode: \"insert\" for new node(s) or \"edit\" to modify an existing block_id (auto-inferred from block_id if omitted)."
            );
            ( "block_id",
              prop_str
                "Existing block_id to edit (used for mode=\"edit\")."
            );
            ( "page",
              prop_str
                "Target page (page_id, title, \"today\", \"long-term-todos\", or \"YYYY-MM-DD\") for mode=\"insert\" when parent_block_id/before_block_id/after_block_id are omitted."
            );
            ( "parent_block_id",
              prop_str
                "Optional parent block ID (e.g. a category heading in Long-Term Todos) under which to propose inserting."
            );
            ( "position",
              prop_enum [ "bottom"; "top"; "before"; "after" ]
                "Proposed placement under parent (default: \"bottom\"; inferred automatically when before_block_id or after_block_id is passed)."
            );
            ( "before_block_id",
              prop_str
                "Optional sibling block_id to place the proposed node(s) immediately ABOVE."
            );
            ( "after_block_id",
              prop_str
                "Optional sibling block_id to place the proposed node(s) immediately BELOW."
            );
            ( "content",
              prop_str
                "Proposed text for a single new block (mode=\"insert\") or replacement text for an existing block (mode=\"edit\")."
            );
            ( "blocks",
              `Assoc
                [
                  ("type", `String "array");
                  ( "description",
                    `String
                      "Proposed nested outline to insert: array of { content: string, children?: [...] }."
                  );
                ] );
            ( "children",
              `Assoc
                [
                  ("type", `String "array");
                  ( "description",
                    `String
                      "Optional proposed child outline when editing an existing block_id: array of { content: string, children?: [...] }."
                  );
                ] );
            ( "todo_status",
              prop_enum [ "TODO"; "DOING"; "DONE"; "none" ]
                "Optional TODO status change applied to the proposed text."
            );
            ("add_tags", prop_str_arr "Optional tags to add to the proposed text.");
            ("remove_tags", prop_str_arr "Optional tags to remove from the proposed text.");
            ( "reason",
              prop_str
                "Short human-readable explanation shown on the proposal card and recorded in Recent AI Edits if applied."
            );
          ]
        ~meta:
          (`Assoc
            [ ("ui", `Assoc [ ("resourceUri", `String outline_proposal_app_uri) ]) ])
        ();
      tool_def ~name:"app_get_outline_proposal"
        ~description:
          "MCP App UI internal tool (visibility: app only). Reads current status of an outline edit proposal. Do not call directly from a language model."
        ~properties:
          [ ("proposal_id", prop_str "Proposal ID to inspect.") ]
        ~required:[ "proposal_id" ]
        ~meta:
          (`Assoc
            [ ("ui", `Assoc [ ("visibility", `List [ `String "app" ]) ]) ])
        ();
      tool_def ~name:"app_apply_outline_proposal"
        ~description:
          "MCP App UI internal tool (visibility: app only). Applies the user-approved, possibly user-edited outline proposal to Cocyrus. Do not call directly from a language model."
        ~properties:
          [
            ("proposal_id", prop_str "Proposal ID.");
            ("ui_token", prop_str "UI authorization token issued to the inline proposal widget.");
            ("mode", prop_enum [ "insert"; "edit" ] "Proposal mode.");
            ("page_id", prop_str "Target page ID.");
            ("parent_block_id", prop_str "Optional parent block ID.");
            ("position", prop_str "Placement position: top, bottom, before, or after.");
            ("before_block_id", prop_str "Optional sibling block ID to insert/move above.");
            ("after_block_id", prop_str "Optional sibling block ID to insert/move below.");
            ("target_block_id", prop_str "Existing block ID when mode=\"edit\".");
            ("children_truncated", prop_bool "Whether existing nested children were truncated in the preview.");
            ( "blocks",
              `Assoc
                [
                  ("type", `String "array");
                  ("description", `String "Final edited blocks for mode=\"insert\".");
                ] );
            ( "edited_block",
              `Assoc
                [
                  ("type", `String "object");
                  ("description", `String "Final edited block tree for mode=\"edit\".");
                ] );
            ("reason", prop_str "Reason recorded in Recent AI Edits.");
          ]
        ~required:[ "proposal_id"; "ui_token"; "mode" ]
        ~meta:
          (`Assoc
            [ ("ui", `Assoc [ ("visibility", `List [ `String "app" ]) ]) ])
        ();
      tool_def ~name:"app_revert_outline_proposal"
        ~description:
          "MCP App UI internal tool (visibility: app only). Undoes an applied outline proposal via Agent_log revert. Do not call directly from a language model."
        ~properties:
          [
            ("proposal_id", prop_str "Proposal ID.");
            ("ui_token", prop_str "UI authorization token.");
            ("edit_id", prop_str "Agent_log edit_id returned by app_apply_outline_proposal.");
          ]
        ~required:[ "proposal_id"; "ui_token"; "edit_id" ]
        ~meta:
          (`Assoc
            [ ("ui", `Assoc [ ("visibility", `List [ `String "app" ]) ]) ])
        ();
      tool_def ~name:"app_discard_outline_proposal"
        ~description:
          "MCP App UI internal tool (visibility: app only). Marks an outline proposal discarded without modifying Cocyrus. Do not call directly from a language model."
        ~properties:
          [
            ("proposal_id", prop_str "Proposal ID.");
            ("ui_token", prop_str "UI authorization token.");
          ]
        ~required:[ "proposal_id"; "ui_token" ]
        ~meta:
          (`Assoc
            [ ("ui", `Assoc [ ("visibility", `List [ `String "app" ]) ]) ])
        ();
    ]

(* ---------- Tool execution ---------- *)

type block_spec = {
  spec_content : string;
  spec_children : block_spec list;
}

let rec parse_block_spec = function
  | `String s -> Some { spec_content = s; spec_children = [] }
  | `Assoc _ as obj -> (
      match get_str_opt obj "content" with
      | None -> None
      | Some content ->
          let children =
            match assoc_opt "children" obj with
            | Some (`List xs) -> List.filter_map parse_block_spec xs
            | _ -> []
          in
          Some { spec_content = content; spec_children = children })
  | _ -> None

let rec insert_spec_tree ~now (doc : Doc.t) (spec : block_spec) :
    Doc.t * Doc.block_id * Doc.block_id list =
  let doc_after_children, child_ids_rev, all_child_ids_rev =
    List.fold_left
      (fun (d, cids, all_ids) ch ->
        let d', cid, sub_ids = insert_spec_tree ~now d ch in
        (d', cid :: cids, List.rev_append sub_ids all_ids))
      (doc, [], []) spec.spec_children
  in
  let child_ids = List.rev child_ids_rev in
  let blk = Ops.make_block ~now ~children:child_ids spec.spec_content in
  let doc' = Ops.put_block doc_after_children blk in
  (doc', blk.id, blk.id :: List.rev all_child_ids_rev)

let strip_todo_prefix raw =
  let meta = Syntax.parse_block_meta raw in
  let h = Syntax.heading_prefix meta.heading in
  h ^ meta.body

let parse_snooze_ms (raw : string) : (float option, string) result =
  let s = String.trim raw in
  if s = "" then Ok None
  else
    match Date.of_iso s with
    | Some d ->
        let ms =
          let js_d =
            new%js Js_of_ocaml.Js.date_day d.year (d.month - 1) d.day
          in
          ignore (js_d##setHours 8);
          Js_of_ocaml.Js.float_of_number js_d##getTime
        in
        Ok (Some ms)
    | None -> (
        let ms =
          Js_of_ocaml.Js.float_of_number
            (Js_of_ocaml.Js.date##parse (Js_of_ocaml.Js.string s))
        in
        if Float.is_nan ms then
          Error ("Invalid snoozed_until date: " ^ s ^ " (expected YYYY-MM-DD)")
        else Ok (Some ms))

(* ---------- Timing & Trace Instrumentation (#1) ---------- *)

type timing = {
  mutable trace_id : string;
  started_ms : float;
  mutable parse_ms : float;
  mutable doc_ms : float;
  mutable index_sync_ms : float;
  mutable search_ms : float;
  mutable mutation_ms : float;
  mutable commit_ms : float;
  mutable serialize_ms : float;
  mutable rpc_method : string;
  mutable tool_name : string;
  mutable include_timing : bool;
}

let env_truthy name =
  match String.lowercase_ascii (String.trim (env_default name "")) with
  | "1" | "true" | "yes" -> true
  | _ -> false

let make_timing ?trace_id () : timing =
  let tid =
    match trace_id with
    | Some s when String.trim s <> "" -> String.trim s
    | _ -> Id.fresh ~prefix:"mcp" ()
  in
  {
    trace_id = tid;
    started_ms = perf_now_ms ();
    parse_ms = 0.0;
    doc_ms = 0.0;
    index_sync_ms = 0.0;
    search_ms = 0.0;
    mutation_ms = 0.0;
    commit_ms = 0.0;
    serialize_ms = 0.0;
    rpc_method = "";
    tool_name = "";
    include_timing = env_truthy "COCYRUS_MCP_TIMING";
  }

let round2 f = Float.round (f *. 100.0) /. 100.0

let timing_to_json (tm : timing) : Yojson.Safe.t =
  let total_ms = max 0.0 (perf_now_ms () -. tm.started_ms) in
  `Assoc
    [
      ("trace_id", `String tm.trace_id);
      ("total_ms", `Float (round2 total_ms));
      ("parse_ms", `Float (round2 tm.parse_ms));
      ("doc_ms", `Float (round2 tm.doc_ms));
      ("index_sync_ms", `Float (round2 tm.index_sync_ms));
      ("search_ms", `Float (round2 tm.search_ms));
      ("mutation_ms", `Float (round2 tm.mutation_ms));
      ("commit_ms", `Float (round2 tm.commit_ms));
      ("serialize_ms", `Float (round2 tm.serialize_ms));
    ]

let server_timing_header (tm : timing) : string =
  let total_ms = max 0.0 (perf_now_ms () -. tm.started_ms) in
  let parts = ref [ Printf.sprintf "total;dur=%.2f" total_ms ] in
  let add name v =
    if v > 0.005 then parts := Printf.sprintf "%s;dur=%.2f" name v :: !parts
  in
  add "parse" tm.parse_ms;
  add "doc" tm.doc_ms;
  add "index_sync" tm.index_sync_ms;
  add "search" tm.search_ms;
  add "mutation" tm.mutation_ms;
  add "commit" tm.commit_ms;
  add "serialize" tm.serialize_ms;
  String.concat ", " (List.rev !parts)

let maybe_log_timing (tm : timing) (status : int) : unit =
  let total_ms = max 0.0 (perf_now_ms () -. tm.started_ms) in
  if total_ms >= 250.0 || env_truthy "COCYRUS_MCP_TIMING_LOG" then
    let label =
      if tm.tool_name <> "" then tm.rpc_method ^ ":" ^ tm.tool_name
      else tm.rpc_method
    in
    (* Never log note content, query text, or arguments — only method/tool & durations *)
    log_info
      (Printf.sprintf
         "MCP timing trace=%s op=%s status=%d total=%.1fms (parse=%.1f doc=%.1f index=%.1f search=%.1f mut=%.1f commit=%.1f ser=%.1f)"
         tm.trace_id label status total_ms tm.parse_ms tm.doc_ms
         tm.index_sync_ms tm.search_ms tm.mutation_ms tm.commit_ms
         tm.serialize_ms)

let tool_ok_timed ?(tm : timing option) (json : Yojson.Safe.t) : Yojson.Safe.t =
  let payload =
    match tm with
    | Some t when t.include_timing -> (
        match json with
        | `Assoc fs -> `Assoc (fs @ [ ("_timing", timing_to_json t) ])
        | other -> other)
    | _ -> json
  in
  let t0 = perf_now_ms () in
  let serialized = Yojson.Safe.to_string payload in
  (match tm with
  | Some t -> t.serialize_ms <- t.serialize_ms +. (perf_now_ms () -. t0)
  | None -> ());
  `Assoc
    [
      ( "content",
        `List
          [
            `Assoc
              [
                ("type", `String "text");
                ("text", `String serialized);
              ];
          ] );
      ("isError", `Bool false);
    ]

let tool_ok (json : Yojson.Safe.t) : Yojson.Safe.t = tool_ok_timed json

let tool_ok_structured ?(tm : timing option) ~(content_json : Yojson.Safe.t)
    ~(structured_json : Yojson.Safe.t) () : Yojson.Safe.t =
  let payload =
    match tm with
    | Some t when t.include_timing -> (
        match content_json with
        | `Assoc fs -> `Assoc (fs @ [ ("_timing", timing_to_json t) ])
        | other -> other)
    | _ -> content_json
  in
  let t0 = perf_now_ms () in
  let serialized = Yojson.Safe.to_string payload in
  (match tm with
  | Some t -> t.serialize_ms <- t.serialize_ms +. (perf_now_ms () -. t0)
  | None -> ());
  `Assoc
    [
      ( "content",
        `List
          [
            `Assoc
              [
                ("type", `String "text");
                ("text", `String serialized);
              ];
          ] );
      ("structuredContent", structured_json);
      ("isError", `Bool false);
    ]

let tool_ok_text (txt : string) : Yojson.Safe.t =
  `Assoc
    [
      ( "content",
        `List [ `Assoc [ ("type", `String "text"); ("text", `String txt) ] ] );
      ("isError", `Bool false);
    ]

let tool_err (msg : string) : Yojson.Safe.t =
  `Assoc
    [
      ( "content",
        `List [ `Assoc [ ("type", `String "text"); ("text", `String msg) ] ] );
      ("isError", `Bool true);
    ]

let tool_err_json (json : Yojson.Safe.t) : Yojson.Safe.t =
  `Assoc
    [
      ( "content",
        `List
          [
            `Assoc
              [
                ("type", `String "text");
                ("text", `String (Yojson.Safe.to_string json));
              ];
          ] );
      ("isError", `Bool true);
    ]

let check_expected_revision (doc : Doc.t) (args : Yojson.Safe.t) (blk : Doc.block)
    : (unit, Yojson.Safe.t) result =
  match get_str_opt args "expected_revision" with
  | None -> Ok ()
  | Some raw when String.trim raw = "" -> Ok ()
  | Some expected ->
      let expected = String.trim expected in
      let current = block_revision doc blk in
      if expected = current then Ok ()
      else
        Error
          (tool_err_json
             (`Assoc
               [
                 ("ok", `Bool false);
                 ("error", `String "revision_conflict");
                 ( "message",
                   `String
                     "Block changed since expected_revision was read. Inspect current state and retry."
                 );
                 ("block_id", `String blk.id);
                 ("expected_revision", `String expected);
                 ("current_revision", `String current);
                 ("current_content", `String blk.content);
                 ("current_archived", `Bool blk.archived);
                 ( "current_parent_id",
                   match parent_id_of_block doc blk.id with
                   | Some p -> `String p
                   | None -> `Null );
               ]))

let check_expected_children_revision (doc : Doc.t) (args : Yojson.Safe.t)
    (parent_ref : Doc.parent_ref) : (unit, Yojson.Safe.t) result =
  match get_str_opt args "expected_children_revision" with
  | None -> Ok ()
  | Some raw when String.trim raw = "" -> Ok ()
  | Some expected ->
      let expected = String.trim expected in
      let kids = Ops.get_children doc parent_ref in
      let current = children_revision kids in
      if expected = current then Ok ()
      else
        let parent_id =
          match parent_ref with
          | Doc.Page_root pid -> pid
          | Doc.Block_parent bid -> bid
        in
        Error
          (tool_err_json
             (`Assoc
               [
                 ("ok", `Bool false);
                 ("error", `String "children_revision_conflict");
                 ( "message",
                   `String
                     "Destination parent's child order changed since expected_children_revision was read. Re-read parent and retry."
                 );
                 ("parent_id", `String parent_id);
                 ("expected_children_revision", `String expected);
                 ("current_children_revision", `String current);
                 ("current_children", `List (List.map (fun s -> `String s) kids));
               ]))

let is_word_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
  || c = '_'

let contains_word_ci ~needle haystack =
  let needle = String.trim needle in
  let nlen = String.length needle in
  let hlen = String.length haystack in
  if nlen = 0 || nlen > hlen then false
  else
    let nl = String.lowercase_ascii needle in
    let hl = String.lowercase_ascii haystack in
    let limit = hlen - nlen in
    let rec loop i =
      if i > limit then false
      else if String.sub hl i nlen = nl then
        let left_ok = i = 0 || not (is_word_char hl.[i - 1]) in
        let right_ok =
          i + nlen = hlen || not (is_word_char hl.[i + nlen])
        in
        if left_ok && right_ok then true else loop (i + 1)
      else loop (i + 1)
    in
    loop 0

let is_ancestor_block (doc : Doc.t) ~(ancestor : Doc.block_id)
    ~(descendant : Doc.block_id) : bool =
  ancestor = descendant
  ||
  match Doc.find_lineage doc descendant with
  | Some (_, ancestors) -> List.mem ancestor ancestors
  | None -> false

let capture_position_undo (doc : Doc.t) (bid : Doc.block_id) :
    Agent_log.undo_op option =
  match Doc.find_parent doc bid with
  | None -> None
  | Some p ->
      let siblings = Ops.get_children doc p in
      let idx = Option.value (Ops.list_index_of bid siblings) ~default:0 in
      let parent_kind, parent_id =
        match p with
        | Doc.Page_root pid -> ("page", pid)
        | Doc.Block_parent pbid -> ("block", pbid)
      in
      Some
        (Agent_log.Undo_restore_position
           { block_id = bid; parent_kind; parent_id; index = idx })

let take_list n xs =
  let rec go k acc = function
    | [] -> List.rev acc
    | _ when k <= 0 -> List.rev acc
    | x :: r -> go (k - 1) (x :: acc) r
  in
  go n [] xs

let parent_preview_of_block (doc : Doc.t) (bid : Doc.block_id) : Yojson.Safe.t =
  match Doc.find_parent doc bid with
  | Some (Doc.Block_parent pbid) -> (
      match Doc.get_block doc pbid with
      | Some pb ->
          `Assoc
            [
              ("block_id", `String pb.id);
              ("content", `String pb.content);
            ]
      | None -> `Null)
  | _ -> `Null

let child_previews_of_block (doc : Doc.t) ~(include_archived : bool)
    ~(limit : int) (bid : Doc.block_id) : Yojson.Safe.t list =
  if limit <= 0 then []
  else
    match Doc.get_block doc bid with
    | None -> []
    | Some b ->
        b.children
        |> List.filter_map (fun cid ->
               match Doc.get_block doc cid with
               | Some cb when include_archived || not cb.archived ->
                   Some (`String cb.content)
               | _ -> None)
        |> take_list limit

let group_hits_by_page (hits : Yojson.Safe.t list) : Yojson.Safe.t =
  let order = ref [] in
  let tbl : (string, string * Yojson.Safe.t list ref) Hashtbl.t =
    Hashtbl.create 16
  in
  List.iter
    (fun h ->
      let pid =
        let s = get_str h "pageId" "" in
        if s <> "" then s else get_str h "page_id" ""
      in
      let ptitle =
        let s = get_str h "pageTitle" "" in
        if s <> "" then s else get_str h "page_title" pid
      in
      match Hashtbl.find_opt tbl pid with
      | Some (_, acc) -> acc := h :: !acc
      | None ->
          order := pid :: !order;
          Hashtbl.replace tbl pid (ptitle, ref [ h ]))
    hits;
  `List
    (List.rev !order
    |> List.filter_map (fun pid ->
           match Hashtbl.find_opt tbl pid with
           | None -> None
           | Some (ptitle, acc) ->
               let page_hits = List.rev !acc in
               Some
                 (`Assoc
                   [
                     ("page_id", `String pid);
                     ("page_title", `String ptitle);
                     ("hit_count", `Int (List.length page_hits));
                     ("hits", `List page_hits);
                   ])))

let revert_edit_hook :
    (ctx ->
    string ->
    (string, [ `Conflict of Yojson.Safe.t | `Msg of string ]) result)
    ref =
  ref (fun _ _ -> Error (`Msg "revert_edit not initialized"))

type edited_node_spec = {
  en_id : string option;
  en_content : string;
  en_children : edited_node_spec list;
}

let rec parse_edited_node_spec : Yojson.Safe.t -> edited_node_spec option = function
  | `String s -> Some { en_id = None; en_content = s; en_children = [] }
  | `Assoc _ as obj ->
      let bid_opt =
        match get_str_opt obj "block_id" with
        | Some s when String.trim s <> "" -> Some (String.trim s)
        | _ -> None
      in
      let content = get_str obj "content" "" in
      let children =
        match assoc_opt "children" obj with
        | Some (`List xs) -> List.filter_map parse_edited_node_spec xs
        | _ -> []
      in
      Some { en_id = bid_opt; en_content = content; en_children = children }
  | _ -> None

let rec collect_spec_json (spec : block_spec) : Yojson.Safe.t =
  `Assoc
    [
      ("content", `String spec.spec_content);
      ("children", `List (List.map collect_spec_json spec.spec_children));
    ]

let collect_existing_subtree_for_proposal (doc : Doc.t) ~(max_depth : int)
    ~(max_nodes : int) (root_id : Doc.block_id) :
    Yojson.Safe.t list * bool * int =
  let count = ref 0 in
  let truncated = ref false in
  let omitted = ref 0 in
  let rec count_all bid =
    match Doc.get_block doc bid with
    | None -> 0
    | Some b when b.archived -> 0
    | Some b ->
        1
        + List.fold_left (fun acc cid -> acc + count_all cid) 0 b.children
  in
  let rec walk depth bid =
    match Doc.get_block doc bid with
    | None -> None
    | Some b when b.archived -> None
    | Some b ->
        if !count >= max_nodes || depth > max_depth then (
          truncated := true;
          omitted := !omitted + count_all bid;
          None)
        else (
          incr count;
          let kids = List.filter_map (walk (depth + 1)) b.children in
          Some
            (`Assoc
              [
                ("block_id", `String b.id);
                ("content", `String b.content);
                ("children", `List kids);
              ]))
  in
  match Doc.get_block doc root_id with
  | None -> ([], false, 0)
  | Some rb ->
      let kids = List.filter_map (walk 1) rb.children in
      (kids, !truncated, !omitted)

let is_mutation_tool = function
  | "create_blocks" | "update_block" | "move_block" | "archive_block"
  | "import_markdown" | "apply_edits" | "create_email_draft" ->
      true
  | _ -> false

let rec call_tool ?(tm = make_timing ()) ?public_origin
    ?(caller_id = "anonymous") (ctx : ctx) ~(name : string)
    ~(args : Yojson.Safe.t) (cb : Yojson.Safe.t -> unit) : unit =
  let dry_run =
    name = "apply_edits" && Option.value (get_bool_opt args "dry_run") ~default:false
  in
  let idem_key =
    if is_mutation_tool name && not dry_run then
      String.trim (get_str args "idempotency_key" "")
    else ""
  in
  if idem_key <> "" then
    Mcp_idempotency.with_idempotency ctx.idempotency ~caller_id ~tool_name:name
      ~key:idem_key ~args
      ~run:(fun done_cb ->
        call_tool_inner ~tm ?public_origin ctx ~name ~args done_cb)
      cb
  else call_tool_inner ~tm ?public_origin ctx ~name ~args cb

and call_tool_inner ~(tm : timing) ?public_origin (ctx : ctx) ~(name : string)
    ~(args : Yojson.Safe.t) (cb : Yojson.Safe.t -> unit) : unit =
  tm.tool_name <- name;
  (match get_bool_opt args "include_timing" with
  | Some b -> tm.include_timing <- b
  | None -> ());
  (match get_str_opt args "trace_id" with
  | Some tid when String.trim tid <> "" -> tm.trace_id <- String.trim tid
  | _ -> ());
  let ok json = tool_ok_timed ~tm json in
  let now = now_ms () in
  let t_doc0 = perf_now_ms () in
  let doc = ctx.get_doc () in
  tm.doc_ms <- tm.doc_ms +. (perf_now_ms () -. t_doc0);
  let commit_tracked ~prev ~next ~dirty =
    let t_c0 = perf_now_ms () in
    ctx.commit_doc ~dirty ~prev ~next ();
    tm.commit_ms <- tm.commit_ms +. (perf_now_ms () -. t_c0)
  in
  let tool_ok = ok in
  match name with
  | "get_workspace_overview" ->
      let today = today_date () in
      let today_iso = Date.to_iso today in
      let backlog_json =
        match resolve_page doc "long-term-todos" with
        | None -> `Null
        | Some p ->
            `Assoc
              [
                ("page_id", `String p.id);
                ("title", `String p.title);
                ( "categories",
                  `List (collect_headings_json ~now ~max_level:2 doc p) );
              ]
      in
      let pinned_json =
        Doc.pinned_pages doc
        |> List.map (fun (p : Doc.page) ->
               `Assoc
                 [
                   ("page_id", `String p.id);
                   ("title", `String p.title);
                   ("kind", `String (page_kind_str p.kind));
                 ])
      in
      let recent_daily =
        Doc.all_pages doc
        |> List.filter_map (fun (p : Doc.page) ->
               match p.kind with
               | Doc.Daily iso -> Some (iso, p)
               | _ -> None)
        |> List.sort (fun (a, _) (b, _) -> String.compare b a)
        |> (fun xs ->
             let rec take n acc = function
               | [] -> List.rev acc
               | _ when n <= 0 -> List.rev acc
               | x :: rest -> take (n - 1) (x :: acc) rest
             in
             take 7 [] xs)
        |> List.map (fun (iso, (p : Doc.page)) ->
               `Assoc
                 [
                   ("date", `String iso);
                   ("page_id", `String p.id);
                   ("title", `String p.title);
                   ("top_blocks", `Int (List.length p.children));
                 ])
      in
      let today_tasks_count =
        match Query.parse_block "{{query: #today open}}" with
        | None -> 0
        | Some q ->
            List.length
              (Query.eval ~now_ms:now doc ~context_date:today ~self_block_id:"" q)
      in
      let include_containers =
        Option.value (get_bool_opt args "include_containers") ~default:false
      in
      let containers_fields =
        if not include_containers then []
        else
          let target_spec = get_str args "page" "long-term-todos" in
          let max_depth =
            max 1 (min 8 (Option.value (get_int_opt args "max_depth") ~default:3))
          in
          let suppress_leaves =
            Option.value (get_bool_opt args "suppress_leaves") ~default:true
          in
          let max_nodes =
            max 1 (min 500 (Option.value (get_int_opt args "max_nodes") ~default:200))
          in
          match resolve_page doc target_spec with
          | None -> [ ("containers", `Null); ("containers_truncated", `Bool false) ]
          | Some p ->
              let nodes, trunc =
                collect_containers_json ~now ~max_depth ~suppress_leaves
                  ~max_nodes doc p
              in
              [
                ("containers_page_id", `String p.id);
                ("containers_page_title", `String p.title);
                ("containers_truncated", `Bool trunc);
                ("containers", `List nodes);
              ]
      in
      cb
        (tool_ok
           (`Assoc
             ([
                ("today", `String today_iso);
                ("today_open_tasks_count", `Int today_tasks_count);
                ("total_pages", `Int (Doc.StringMap.cardinal doc.pages));
                ("total_blocks", `Int (Doc.StringMap.cardinal doc.blocks));
                ("long_term_todos", backlog_json);
                ("pinned_pages", `List pinned_json);
                ("recent_daily_pages", `List recent_daily);
                ("search_index", Search_index.status_json ctx.search_index);
              ]
             @ containers_fields)))
  | "search" ->
      let query = String.trim (get_str args "query" "") in
      if query = "" then cb (tool_err "Missing required parameter: query")
      else
        let page_id =
          match get_str_opt args "page" with
          | None -> None
          | Some spec -> (
              match resolve_page doc spec with
              | Some p -> Some p.id
              | None -> Some spec)
        in
        let under = get_str_opt args "under" in
        let todo_status = get_str args "todo_status" "any" in
        let include_archived =
          Option.value (get_bool_opt args "include_archived") ~default:false
        in
        let limit = Option.value (get_int_opt args "limit") ~default:15 in
        let mode = get_str args "mode" "hybrid" in
        let group_by_page =
          Option.value (get_bool_opt args "group_by_page") ~default:false
        in
        let include_parent =
          Option.value (get_bool_opt args "include_parent") ~default:false
        in
        let ctx_children =
          max 0 (min 10 (Option.value (get_int_opt args "context_children") ~default:5))
        in
        (* Ensure search index reflects latest live doc before searching *)
        let t_idx0 = perf_now_ms () in
        Search_index.sync_now ctx.search_index ~now doc;
        tm.index_sync_ms <- tm.index_sync_ms +. (perf_now_ms () -. t_idx0);
        let t_srch0 = perf_now_ms () in
        Search_index.search ctx.search_index ~query ?page_id ?under ~todo_status
          ~include_archived ~limit ~mode (fun res_json ->
            tm.search_ms <- tm.search_ms +. (perf_now_ms () -. t_srch0);
            (* Enrich each hit with revision, optional parent preview, and bounded child previews *)
            let enriched =
              match res_json with
              | `Assoc fields ->
                  let results =
                    match List.assoc_opt "results" fields with
                    | Some (`List xs) ->
                        List.map
                          (fun item ->
                            let bid = get_str item "blockId" "" in
                            let child_previews =
                              child_previews_of_block doc ~include_archived
                                ~limit:ctx_children bid
                            in
                            let rev_opt =
                              match Doc.get_block doc bid with
                              | Some b -> Some (block_revision doc b)
                              | None -> None
                            in
                            match item with
                            | `Assoc fs ->
                                let extra =
                                  (match rev_opt with
                                  | Some r -> [ ("revision", `String r) ]
                                  | None -> [])
                                  @ (if include_parent then
                                       [
                                         ( "parentPreview",
                                           parent_preview_of_block doc bid );
                                       ]
                                     else [])
                                  @ [ ("childPreviews", `List child_previews) ]
                                in
                                `Assoc (fs @ extra)
                            | other -> other)
                          xs
                    | _ -> []
                  in
                  let base_fields =
                    List.map
                      (fun (k, v) ->
                        if k = "results" then (k, `List results) else (k, v))
                      fields
                  in
                  let with_grouped =
                    if group_by_page then
                      base_fields
                      @ [ ("grouped_by_page", group_hits_by_page results) ]
                    else base_fields
                  in
                  `Assoc with_grouped
              | other -> other
            in
            cb (tool_ok enriched))
  | "find_related" -> (
      let seed_bid_opt =
        match get_str_opt args "block_id" with
        | Some s when String.trim s <> "" -> Some (String.trim s)
        | _ -> None
      in
      let seed_page_spec_opt =
        match get_str_opt args "page" with
        | Some s when String.trim s <> "" -> Some (String.trim s)
        | _ -> None
      in
      let resolved_seed =
        match seed_bid_opt with
        | Some bid -> (
            match Doc.get_block doc bid with
            | None -> Error ("Seed block_id not found: " ^ bid)
            | Some blk ->
                let pid, ptitle, crumb = breadcrumb_of_block doc bid in
                let page_opt = Doc.get_page doc pid in
                Ok (Some blk, page_opt, pid, ptitle, crumb))
        | None -> (
            match seed_page_spec_opt with
            | None ->
                Error "Provide either \"block_id\" or \"page\" to find_related."
            | Some spec -> (
                match resolve_page doc spec with
                | None -> Error ("Seed page not found: " ^ spec)
                | Some p -> Ok (None, Some p, p.id, p.title, "")))
      in
      match resolved_seed with
      | Error msg -> cb (tool_err msg)
      | Ok (seed_blk_opt, seed_page_opt, seed_pid, seed_ptitle, seed_crumb) ->
          let exclude_same_page =
            Option.value (get_bool_opt args "exclude_same_page") ~default:true
          in
          let include_backlinks =
            Option.value (get_bool_opt args "include_backlinks") ~default:true
          in
          let include_unlinked =
            Option.value (get_bool_opt args "include_unlinked_mentions")
              ~default:false
          in
          let include_semantic =
            Option.value (get_bool_opt args "include_semantic") ~default:true
          in
          let include_archived =
            Option.value (get_bool_opt args "include_archived") ~default:false
          in
          let group_by_page =
            Option.value (get_bool_opt args "group_by_page") ~default:true
          in
          let ctx_children =
            max 0 (min 10 (Option.value (get_int_opt args "context_children") ~default:3))
          in
          let limit =
            max 1 (min 50 (Option.value (get_int_opt args "limit") ~default:15))
          in
          let make_hit ~match_type ?link_kind ?score (blk : Doc.block) =
            let pid, ptitle, crumb = breadcrumb_of_block doc blk.id in
            `Assoc
              ([
                 ("block_id", `String blk.id);
                 ("page_id", `String pid);
                 ("page_title", `String ptitle);
                 ("breadcrumb", `String crumb);
                 ("content", `String blk.content);
                 ("match_type", `String match_type);
                 ("archived", `Bool blk.archived);
                 ("revision", `String (block_revision doc blk));
                 ("parent_preview", parent_preview_of_block doc blk.id);
                 ( "child_previews",
                   `List
                     (child_previews_of_block doc ~include_archived
                        ~limit:ctx_children blk.id) );
               ]
              @ (match link_kind with
                | Some lk -> [ ("link_kind", `String lk) ]
                | None -> [])
              @
              match score with
              | Some s -> [ ("score", `Float s) ]
              | None -> [])
          in
          (* 1. Explicit backlinks: ((block_id)) refs (block_ref) + [[Page Title]] backlinks (page_link) *)
          let backlink_ids = Hashtbl.create 32 in
          let explicit_backlinks =
            if not include_backlinks then []
            else
              let acc = ref [] in
              let add_bl ~link_kind (blk : Doc.block) =
                if
                  (include_archived || not blk.archived)
                  && (match seed_blk_opt with
                     | Some sb -> blk.id <> sb.id
                     | None -> true)
                  && not (Hashtbl.mem backlink_ids blk.id)
                then
                  let pid, _, _ = breadcrumb_of_block doc blk.id in
                  if (not exclude_same_page) || pid <> seed_pid then (
                    Hashtbl.replace backlink_ids blk.id ();
                    acc :=
                      make_hit ~match_type:"explicit_backlink" ~link_kind blk
                      :: !acc)
              in
              (match seed_blk_opt with
              | Some sb ->
                  Doc.blocks_with_link doc ("ref:" ^ sb.id)
                  |> Doc.StringSet.iter (fun rid ->
                         match Doc.get_block doc rid with
                         | Some rb -> add_bl ~link_kind:"block_ref" rb
                         | None -> ())
              | None -> ());
              (match seed_page_opt with
              | Some sp ->
                  List.iter
                    (fun (bl : Doc.backlink) ->
                      add_bl ~link_kind:"page_link" bl.block)
                    (Doc.backlinks_for_page doc sp.id)
              | None -> ());
              take_list limit (List.rev !acc)
          in
          (* 2. Optional unlinked mentions *)
          let unlinked_mentions =
            if not include_unlinked then []
            else
              let needles =
                let from_page =
                  if String.length (String.trim seed_ptitle) >= 3 then
                    [ String.trim seed_ptitle ]
                  else []
                in
                let from_blk =
                  match seed_blk_opt with
                  | Some sb ->
                      let lbl = String.trim (Syntax.plain_label sb.content) in
                      if String.length lbl >= 4 && String.length lbl <= 80 then
                        [ lbl ]
                      else []
                  | None -> []
                in
                let raw = from_blk @ from_page in
                let seen_n = Hashtbl.create 4 in
                List.filter
                  (fun s ->
                    let k = String.lowercase_ascii s in
                    if Hashtbl.mem seen_n k then false
                    else (
                      Hashtbl.replace seen_n k ();
                      true))
                  raw
              in
              if needles = [] then []
              else
                let acc = ref [] in
                let count = ref 0 in
                Doc.StringMap.iter
                  (fun _ (blk : Doc.block) ->
                    if !count < limit then
                      let is_seed =
                        match seed_blk_opt with
                        | Some sb -> blk.id = sb.id
                        | None -> false
                      in
                      if
                        (not is_seed)
                        && (include_archived || not blk.archived)
                        && (not (Hashtbl.mem backlink_ids blk.id))
                        && List.exists
                             (fun needle -> contains_word_ci ~needle blk.content)
                             needles
                      then
                        let pid, _, _ = breadcrumb_of_block doc blk.id in
                        if (not exclude_same_page) || pid <> seed_pid then (
                          incr count;
                          acc :=
                            make_hit ~match_type:"unlinked_mention" blk :: !acc))
                  doc.blocks;
                List.rev !acc
          in
          (* 3. Semantic (or BM25 fallback) matches seeded by block embedding *)
          let finish_related ~sem_mode ~fallback_reason semantic_hits =
            let all_for_grouping =
              explicit_backlinks @ unlinked_mentions @ semantic_hits
            in
            let seed_info =
              `Assoc
                ([
                   ("page_id", `String seed_pid);
                   ("page_title", `String seed_ptitle);
                   ("breadcrumb", `String seed_crumb);
                 ]
                @
                match seed_blk_opt with
                | Some sb ->
                    [
                      ("block_id", `String sb.id);
                      ("content", `String sb.content);
                      ("revision", `String (block_revision doc sb));
                    ]
                | None -> [])
            in
            cb
              (tool_ok
                 (`Assoc
                   ([
                      ("seed", seed_info);
                      ("exclude_same_page", `Bool exclude_same_page);
                      ("include_archived", `Bool include_archived);
                      ("semantic_mode_used", `String sem_mode);
                      ( "semantic_fallback_reason",
                        match fallback_reason with
                        | Some r -> `String r
                        | None -> `Null );
                      ("explicit_backlinks", `List explicit_backlinks);
                      ("unlinked_mentions", `List unlinked_mentions);
                      ("semantic_matches", `List semantic_hits);
                    ]
                   @
                   if group_by_page then
                     [ ("grouped_by_page", group_hits_by_page all_for_grouping) ]
                   else [])))
          in
          if not include_semantic then
            finish_related ~sem_mode:"disabled" ~fallback_reason:None []
          else
            let seed_text =
              match seed_blk_opt with
              | Some sb ->
                  let plain = String.trim (Syntax.plain_label sb.content) in
                  if plain <> "" then plain else sb.content
              | None -> seed_ptitle
            in
            let t_idx0 = perf_now_ms () in
            Search_index.sync_now ctx.search_index ~now doc;
            tm.index_sync_ms <- tm.index_sync_ms +. (perf_now_ms () -. t_idx0);
            let t_srch0 = perf_now_ms () in
            Search_index.find_similar_by_block ctx.search_index
              ?block_id:(Option.map (fun (b : Doc.block) -> b.id) seed_blk_opt)
              ~seed_text
              ?exclude_page_id:(if exclude_same_page then Some seed_pid else None)
              ~include_archived ~limit
              (fun sim_json ->
                tm.search_ms <- tm.search_ms +. (perf_now_ms () -. t_srch0);
                let sem_mode = get_str sim_json "modeUsed" "semantic" in
                let fallback_reason = get_str_opt sim_json "fallbackReason" in
                let raw_hits =
                  match assoc_opt "results" sim_json with
                  | Some (`List xs) -> xs
                  | _ -> []
                in
                let semantic_hits =
                  List.filter_map
                    (fun item ->
                      let bid = get_str item "blockId" "" in
                      match Doc.get_block doc bid with
                      | None -> None
                      | Some blk ->
                          let mt = get_str item "matchType" "semantic" in
                          let sc =
                            match assoc_opt "score" item with
                            | Some (`Float f) -> Some f
                            | Some (`Int i) -> Some (float_of_int i)
                            | _ -> None
                          in
                          Some (make_hit ~match_type:mt ?score:sc blk))
                    raw_hits
                in
                finish_related ~sem_mode ~fallback_reason semantic_hits))
  | "query" -> (
      let expr = String.trim (get_str args "expr" "") in
      if expr = "" then cb (tool_err "Missing required parameter: expr")
      else
        let context_date =
          match get_str_opt args "context_date" with
          | Some s -> Option.value (Date.of_iso s) ~default:(today_date ())
          | None -> today_date ()
        in
        let limit = max 1 (min 200 (Option.value (get_int_opt args "limit") ~default:50)) in
        match Query.parse_block ("{{query: " ^ expr ^ "}}") with
        | None -> cb (tool_err ("Invalid query expression: " ^ expr))
        | Some q ->
            let hits =
              Query.eval ~now_ms:now doc ~context_date ~self_block_id:"" q
            in
            let total = List.length hits in
            let rec take n acc = function
              | [] -> List.rev acc
              | _ when n <= 0 -> List.rev acc
              | x :: r -> take (n - 1) (x :: acc) r
            in
            let slice = take limit [] hits in
            let items =
              List.map
                (fun (r : Query.result) ->
                  `Assoc
                    [
                      ("block_id", `String r.block.id);
                      ("page_id", `String r.source_page.id);
                      ("page_title", `String r.source_page.title);
                      ("breadcrumb", `String (String.concat " > " r.ancestor_labels));
                      ("content", `String r.block.content);
                      ( "todo_status",
                        match todo_status_of_content r.block.content with
                        | Some s -> `String s
                        | None -> `Null );
                      ("pomo_done", `Int r.block.pomo_done);
                      ("child_count", `Int (List.length r.block.children));
                      ("revision", `String (block_revision doc r.block));
                    ])
                slice
            in
            cb
              (tool_ok
                 (`Assoc
                   [
                     ("expr", `String expr);
                     ("context_date", `String (Date.to_iso context_date));
                     ("total", `Int total);
                     ("results", `List items);
                   ])))
  | "list_pages" ->
      let kind = get_str args "kind" "all" in
      let filter_q = String.trim (get_str args "search" "") in
      let limit = max 1 (min 200 (Option.value (get_int_opt args "limit") ~default:50)) in
      let pages =
        Doc.all_pages doc
        |> List.filter (fun (p : Doc.page) ->
               let kind_ok =
                 match kind with
                 | "all" -> true
                 | "normal" -> p.kind = Doc.Normal
                 | "daily" -> (match p.kind with Doc.Daily _ -> true | _ -> false)
                 | "pinned" -> p.pinned
                 | "template" -> p.kind = Doc.Template
                 | _ -> true
               in
               kind_ok
               && (filter_q = "" || Doc.contains_ci ~needle:filter_q p.title))
      in
      let total = List.length pages in
      let rec take n acc = function
        | [] -> List.rev acc
        | _ when n <= 0 -> List.rev acc
        | x :: r -> take (n - 1) (x :: acc) r
      in
      let items =
        take limit [] pages
        |> List.map (fun (p : Doc.page) ->
               `Assoc
                 [
                   ("page_id", `String p.id);
                   ("title", `String p.title);
                   ("kind", `String (page_kind_str p.kind));
                   ("pinned", `Bool p.pinned);
                   ("top_blocks", `Int (List.length p.children));
                 ])
      in
      cb
        (tool_ok
           (`Assoc [ ("total", `Int total); ("pages", `List items) ]))
  | "get_page" -> (
      let spec = String.trim (get_str args "page" "") in
      if spec = "" then cb (tool_err "Missing required parameter: page")
      else
        match resolve_page doc spec with
        | None ->
            cb
              (tool_err
                 (Printf.sprintf
                    "Page not found: %S. Try list_pages or get_workspace_overview."
                    spec))
        | Some page ->
            let headings_only =
              Option.value (get_bool_opt args "headings_only") ~default:false
            in
            if headings_only then
              let headings = collect_headings_json ~now ~max_level:3 doc page in
              cb
                (tool_ok
                   (`Assoc
                     [
                       ("page_id", `String page.id);
                       ("title", `String page.title);
                       ("kind", `String (page_kind_str page.kind));
                       ("headings", `List headings);
                     ]))
            else
              let include_archived =
                Option.value (get_bool_opt args "include_archived")
                  ~default:false
              in
              let max_depth =
                max 0 (min 20 (Option.value (get_int_opt args "max_depth") ~default:8))
              in
              let max_blocks =
                max 1 (min 1000 (Option.value (get_int_opt args "max_blocks") ~default:250))
              in
              let format = get_str args "format" "outline" in
              let cursor = get_str_opt args "cursor" in
              let nodes =
                collect_preorder_nodes doc ~include_archived ~max_depth
                  ~root_parent_id:None page.children
              in
              match
                paginate_nodes ~scope_key:("page:" ^ page.id) ~max_depth
                  ~include_archived ~max_blocks ~cursor nodes
              with
              | Error (code, msg) ->
                  cb
                    (tool_err_json
                       (`Assoc
                         [
                           ("ok", `Bool false);
                           ("error", `String code);
                           ("message", `String msg);
                         ]))
              | Ok pg ->
                  let payload_field =
                    match format with
                    | "tree" -> ("tree", render_slice_tree ~now doc pg.slice)
                    | "flat" -> ("blocks", render_slice_flat ~now doc pg.slice)
                    | _ ->
                        ("outline", `String (render_slice_outline ~now doc pg.slice))
                  in
                  cb
                    (tool_ok
                       (`Assoc
                         ([
                            ("page_id", `String page.id);
                            ("title", `String page.title);
                            ("kind", `String (page_kind_str page.kind));
                            ("pinned", `Bool page.pinned);
                            ("children_revision", `String (children_revision page.children));
                            ("page_url", make_page_url public_origin page.id);
                            ("format", `String format);
                            ("blocks_shown", `Int pg.returned_count);
                            ("returned_count", `Int pg.returned_count);
                            ("total_in_scope", `Int pg.total_in_scope);
                            ("truncated", `Bool pg.truncated);
                            ("depth_limited", `Bool pg.depth_limited);
                            ( "next_cursor",
                              match pg.next_cursor with
                              | Some c -> `String c
                              | None -> `Null );
                          ]
                         @ (if pg.doc_changed_since_cursor then
                              [ ("document_changed_since_cursor", `Bool true) ]
                            else [])
                         @ [ payload_field ]))))
  | "get_block" -> (
      let bid = String.trim (get_str args "block_id" "") in
      if bid = "" then cb (tool_err "Missing required parameter: block_id")
      else
        match Doc.get_block doc bid with
        | None -> cb (tool_err ("Block not found: " ^ bid))
        | Some blk ->
            let pid, ptitle, crumb = breadcrumb_of_block doc bid in
            let include_archived =
              Option.value (get_bool_opt args "include_archived") ~default:false
            in
            let max_depth =
              max 0 (min 20 (Option.value (get_int_opt args "max_depth") ~default:6))
            in
            let max_blocks =
              max 1 (min 1000 (Option.value (get_int_opt args "max_blocks") ~default:200))
            in
            let format = get_str args "format" "outline" in
            let cursor = get_str_opt args "cursor" in
            let nodes =
              collect_preorder_nodes doc ~include_archived ~max_depth
                ~root_parent_id:(parent_id_of_block doc bid) [ bid ]
            in
            match
              paginate_nodes ~scope_key:("block:" ^ bid) ~max_depth
                ~include_archived ~max_blocks ~cursor nodes
            with
            | Error (code, msg) ->
                cb
                  (tool_err_json
                     (`Assoc
                       [
                         ("ok", `Bool false);
                         ("error", `String code);
                         ("message", `String msg);
                       ]))
            | Ok pg ->
                (* Find blocks referencing ((bid)) *)
                let refs =
                  Doc.blocks_with_link doc ("ref:" ^ bid)
                  |> Doc.StringSet.elements
                  |> List.filter_map (fun rid ->
                         match Doc.get_block doc rid with
                         | None -> None
                         | Some rb ->
                             let rpid, rptitle, rcrumb =
                               breadcrumb_of_block doc rid
                             in
                             Some
                               (`Assoc
                                 [
                                   ("block_id", `String rid);
                                   ("page_id", `String rpid);
                                   ("page_title", `String rptitle);
                                   ("breadcrumb", `String rcrumb);
                                   ("content", `String rb.content);
                                   ("revision", `String (block_revision doc rb));
                                 ]))
                in
                let payload_field =
                  match format with
                  | "tree" -> ("tree", render_slice_tree ~now doc pg.slice)
                  | "flat" -> ("blocks", render_slice_flat ~now doc pg.slice)
                  | _ ->
                      ("subtree", `String (render_slice_outline ~now doc pg.slice))
                in
                cb
                  (tool_ok
                     (`Assoc
                       ([
                          ("block_id", `String blk.id);
                          ("page_id", `String pid);
                          ("page_title", `String ptitle);
                          ("breadcrumb", `String crumb);
                          ( "parent_id",
                            match parent_id_of_block doc bid with
                            | Some p -> `String p
                            | None -> `Null );
                          ("content", `String blk.content);
                          ("revision", `String (block_revision doc blk));
                          ("children_revision", `String (children_revision blk.children));
                          ( "block_url",
                            make_block_url public_origin ~page_id:pid
                              ~block_id:blk.id );
                          ("archived", `Bool blk.archived);
                          ("snoozed", `Bool (Doc.is_block_snoozed ~now_ms:now blk));
                          ("pomo_done", `Int blk.pomo_done);
                          ("created_at", `Float blk.created_at);
                          ("updated_at", `Float blk.updated_at);
                          ("format", `String format);
                          ("blocks_shown", `Int pg.returned_count);
                          ("returned_count", `Int pg.returned_count);
                          ("total_in_scope", `Int pg.total_in_scope);
                          ("truncated", `Bool pg.truncated);
                          ("depth_limited", `Bool pg.depth_limited);
                          ( "next_cursor",
                            match pg.next_cursor with
                            | Some c -> `String c
                            | None -> `Null );
                        ]
                       @ (if pg.doc_changed_since_cursor then
                            [ ("document_changed_since_cursor", `Bool true) ]
                          else [])
                       @ [ payload_field; ("references", `List refs) ]))))
  | "create_blocks" -> (
      let specs =
        match assoc_opt "blocks" args with
        | Some (`List xs) -> List.filter_map parse_block_spec xs
        | _ -> (
            match get_str_opt args "content" with
            | Some s -> [ { spec_content = s; spec_children = [] } ]
            | None -> [])
      in
      if specs = [] then
        cb
          (tool_err
             "Provide either \"content\" (string) or \"blocks\" (non-empty array of {content, children?}).")
      else
        let position = get_str args "position" "bottom" in
        let after_id = get_str_opt args "after_block_id" in
        let t_mut0 = perf_now_ms () in
        let (target_res_and_doc, dirty) =
          Doc.track_mutations (fun () ->
              let target_res =
                match get_str_opt args "parent_block_id" with
                | Some pbid when String.trim pbid <> "" -> (
                    match Doc.get_block doc pbid with
                    | None -> Error ("parent_block_id not found: " ^ pbid)
                    | Some _ -> Ok (doc, Doc.Block_parent pbid))
                | _ -> (
                    match get_str_opt args "page" with
                    | Some pspec when String.trim pspec <> "" -> (
                        match ensure_target_page ~now doc pspec with
                        | Error e -> Error e
                        | Ok (doc', page) -> Ok (doc', Doc.Page_root page.id))
                    | _ ->
                        Error
                          "Specify either parent_block_id (recommended for categorized todos) or page.")
              in
              match target_res with
              | Error msg -> Error (`Msg msg)
              | Ok (doc1, parent_ref) -> (
                  match check_expected_children_revision doc1 args parent_ref with
                  | Error err_json -> Error (`Json err_json)
                  | Ok () ->
                  let doc2, root_ids_rev, all_ids_rev =
                    List.fold_left
                      (fun (d, rids, aids) sp ->
                        let d', rid, sub = insert_spec_tree ~now d sp in
                        (d', rid :: rids, List.rev_append sub aids))
                      (doc1, [], []) specs
                  in
                  let root_ids = List.rev root_ids_rev in
                  let all_ids = List.rev all_ids_rev in
                  let existing = Ops.get_children doc2 parent_ref in
                  let new_children =
                    match position with
                    | "top" -> root_ids @ existing
                    | "after" -> (
                        match after_id with
                        | Some aid -> (
                            match Ops.list_index_of aid existing with
                            | Some idx ->
                                let rec insert_after i acc = function
                                  | [] -> List.rev acc @ root_ids
                                  | x :: xs when i = 0 ->
                                      List.rev (x :: acc) @ root_ids @ xs
                                  | x :: xs -> insert_after (i - 1) (x :: acc) xs
                                in
                                insert_after idx [] existing
                            | None -> existing @ root_ids)
                        | None -> existing @ root_ids)
                    | _ -> existing @ root_ids
                  in
                  let doc3 =
                    Ops.list_replace_children doc2 parent_ref new_children
                  in
                  (* Uncollapse parent block if we inserted inside a collapsed heading *)
                  let doc4 =
                    match parent_ref with
                    | Doc.Block_parent pbid -> (
                        match Doc.get_block doc3 pbid with
                        | Some pb when pb.collapsed ->
                            Ops.put_block doc3 { pb with collapsed = false }
                        | _ -> doc3)
                    | Doc.Page_root _ -> doc3
                  in
                  Ok (doc4, parent_ref, root_ids, all_ids)))
        in
        tm.mutation_ms <- tm.mutation_ms +. (perf_now_ms () -. t_mut0);
        match target_res_and_doc with
        | Error (`Msg msg) -> cb (tool_err msg)
        | Error (`Json err_json) -> cb err_json
        | Ok (doc4, parent_ref, root_ids, all_ids) ->
            commit_tracked ~prev:doc ~next:doc4 ~dirty;
            let parent_crev =
              children_revision (Ops.get_children doc4 parent_ref)
            in
            let first_id = List.hd root_ids in
            let pid, ptitle, crumb = breadcrumb_of_block doc4 first_id in
            let first_content = (List.hd specs).spec_content in
            let default_summary =
              if List.length all_ids = 1 then first_content
              else
                Printf.sprintf "%s (+%d more)" first_content
                  (List.length all_ids - 1)
            in
            let summary =
              match get_str_opt args "reason" with
              | Some r when String.trim r <> "" -> String.trim r
              | _ -> default_summary
            in
            let action =
              match todo_status_of_content first_content with
              | Some _ ->
                  if List.length all_ids = 1 then "Added todo"
                  else Printf.sprintf "Added %d blocks" (List.length all_ids)
              | None ->
                  if List.length all_ids = 1 then "Added block"
                  else Printf.sprintf "Added %d blocks" (List.length all_ids)
            in
            let entry =
              Agent_log.record ctx.agent_log ~tool:"create_blocks" ~action
                ~summary ~page_id:pid ~page_title:ptitle ~block_id:first_id
                ~breadcrumb:crumb ~after_content:first_content
                ~created_block_ids:all_ids ()
            in
            let first_rev =
              match Doc.get_block doc4 first_id with
              | Some b -> block_revision doc4 b
              | None -> ""
            in
            cb
              (tool_ok
                 (`Assoc
                   ([
                      ("ok", `Bool true);
                      ("edit_id", `String entry.id);
                      ("page_id", `String pid);
                      ("page_title", `String ptitle);
                      ("breadcrumb", `String crumb);
                      ("block_id", `String first_id);
                      ("revision", `String first_rev);
                      ("parent_children_revision", `String parent_crev);
                      ( "created_block_ids",
                        `List (List.map (fun s -> `String s) all_ids) );
                    ]
                   @ receipt_url_fields ~public_origin ~page_id:pid
                       ~block_id:first_id ~root_ids ()))))
  | "update_block" -> (
      let bid = String.trim (get_str args "block_id" "") in
      if bid = "" then cb (tool_err "Missing required parameter: block_id")
      else
        match Doc.get_block doc bid with
        | None -> cb (tool_err ("Block not found: " ^ bid))
        | Some orig -> (
            match check_expected_revision doc args orig with
            | Error err_json -> cb err_json
            | Ok () -> (
            let snooze_res =
              match get_str_opt args "snoozed_until" with
              | None -> Ok None
              | Some raw ->
                  Result.map (fun v -> Some v) (parse_snooze_ms raw)
            in
            match snooze_res with
            | Error msg -> cb (tool_err msg)
            | Ok snooze_update ->
                let c0 =
                  match get_str_opt args "content" with
                  | Some s -> s
                  | None -> orig.content
                in
                let c1 =
                  match get_str_opt args "todo_status" with
                  | Some "TODO" -> Syntax.set_todo_state c0 Syntax.Todo
                  | Some "DOING" -> Syntax.set_todo_state c0 Syntax.Doing
                  | Some "DONE" -> Syntax.set_todo_state c0 Syntax.Done
                  | Some "none" -> strip_todo_prefix c0
                  | _ -> c0
                in
                let c2 =
                  List.fold_left
                    (fun acc tag -> Syntax.add_tag ~tag acc)
                    c1 (get_str_list args "add_tags")
                in
                let c3 =
                  List.fold_left
                    (fun acc tag -> Syntax.remove_tag ~tag acc)
                    c2 (get_str_list args "remove_tags")
                in
                let c4 =
                  match get_int_opt args "pomo_minutes" with
                  | Some m when m > 0 -> Syntax.ensure_pomo ~minutes:m c3
                  | _ -> c3
                in
                let t_mut0 = perf_now_ms () in
                let doc3, dirty =
                  Doc.track_mutations (fun () ->
                      let doc1 =
                        if c4 <> orig.content then
                          Ops.update_block_content ~now doc bid c4
                        else doc
                      in
                      let doc2 =
                        match snooze_update with
                        | None -> doc1
                        | Some until_opt ->
                            Ops.set_snoozed ~now ~until:until_opt doc1 [ bid ]
                      in
                      match get_bool_opt args "archived" with
                      | None -> doc2
                      | Some arch ->
                          if arch <> orig.archived then
                            Ops.set_archived ~now ~archived:arch doc2 [ bid ]
                          else doc2)
                in
                tm.mutation_ms <- tm.mutation_ms +. (perf_now_ms () -. t_mut0);
                if doc3 == doc then
                  let pid, _, _ = breadcrumb_of_block doc bid in
                  cb
                    (tool_ok
                       (`Assoc
                         ([
                            ("ok", `Bool true);
                            ("changed", `Bool false);
                            ("block_id", `String bid);
                            ("content", `String orig.content);
                            ("revision", `String (block_revision doc orig));
                          ]
                         @ receipt_url_fields ~public_origin ~page_id:pid
                             ~block_id:bid ())))
                else (
                  commit_tracked ~prev:doc ~next:doc3 ~dirty;
                  let updated =
                    Option.value (Doc.get_block doc3 bid) ~default:orig
                  in
                  let pid, ptitle, crumb = breadcrumb_of_block doc3 bid in
                  let action =
                    if updated.archived <> orig.archived then
                      if updated.archived then "Archived block"
                      else "Unarchived block"
                    else if
                      todo_status_of_content updated.content = Some "DONE"
                      && todo_status_of_content orig.content <> Some "DONE"
                    then "Completed todo"
                    else "Updated block"
                  in
                  let summary =
                    match get_str_opt args "reason" with
                    | Some r when String.trim r <> "" -> String.trim r
                    | _ -> updated.content
                  in
                  let entry =
                    Agent_log.record ctx.agent_log ~tool:"update_block" ~action
                      ~summary ~page_id:pid ~page_title:ptitle ~block_id:bid
                      ~breadcrumb:crumb ~before_content:orig.content
                      ~after_content:updated.content
                      ~before_archived:orig.archived
                      ~after_archived:updated.archived ()
                  in
                  cb
                    (tool_ok
                       (`Assoc
                         ([
                            ("ok", `Bool true);
                            ("changed", `Bool true);
                            ("edit_id", `String entry.id);
                            ("block_id", `String bid);
                            ("page_id", `String pid);
                            ("page_title", `String ptitle);
                            ("breadcrumb", `String crumb);
                            ("content", `String updated.content);
                            ("archived", `Bool updated.archived);
                            ("revision", `String (block_revision doc3 updated));
                          ]
                         @ receipt_url_fields ~public_origin ~page_id:pid
                             ~block_id:bid ())))))))
  | "move_block" -> (
      let src_id = String.trim (get_str args "source_block_id" "") in
      let tgt_id = String.trim (get_str args "target_block_id" "") in
      if src_id = "" || tgt_id = "" then
        cb (tool_err "Missing source_block_id or target_block_id")
      else
        match (Doc.get_block doc src_id, Doc.get_block doc tgt_id) with
        | None, _ -> cb (tool_err ("source_block_id not found: " ^ src_id))
        | _, None -> cb (tool_err ("target_block_id not found: " ^ tgt_id))
        | Some src_blk, Some _ -> (
            match check_expected_revision doc args src_blk with
            | Error err_json -> cb err_json
            | Ok () ->
            let placement =
              match get_str args "placement" "inside" with
              | "before" -> Ops.Before
              | "after" -> Ops.After
              | _ -> Ops.Inside
            in
            let dest_parent_opt =
              match placement with
              | Ops.Inside -> Some (Doc.Block_parent tgt_id)
              | Ops.Before | Ops.After -> Doc.find_parent doc tgt_id
            in
            let crev_check =
              match dest_parent_opt with
              | Some dp -> check_expected_children_revision doc args dp
              | None -> Ok ()
            in
            match crev_check with
            | Error err_json -> cb err_json
            | Ok () ->
            let _, _, old_crumb = breadcrumb_of_block doc src_id in
            let move_undo =
              match capture_position_undo doc src_id with
              | Some u -> [ u ]
              | None -> []
            in
            let t_mut0 = perf_now_ms () in
            let next_doc, dirty =
              Doc.track_mutations (fun () ->
                  Ops.move_block_to ~now doc ~source_id:src_id ~target_id:tgt_id
                    ~placement)
            in
            tm.mutation_ms <- tm.mutation_ms +. (perf_now_ms () -. t_mut0);
            if next_doc == doc then
              cb
                (tool_err
                   "Move had no effect (target may be inside source subtree).")
            else (
              commit_tracked ~prev:doc ~next:next_doc ~dirty;
              let pid, ptitle, new_crumb = breadcrumb_of_block next_doc src_id in
              let moved_blk =
                Option.value (Doc.get_block next_doc src_id) ~default:src_blk
              in
              let summary =
                match get_str_opt args "reason" with
                | Some r when String.trim r <> "" -> String.trim r
                | _ ->
                    Printf.sprintf "Moved from %s to %s"
                      (if old_crumb = "" then "root" else old_crumb)
                      (if new_crumb = "" then ptitle else new_crumb)
              in
              let entry =
                Agent_log.record ctx.agent_log ~tool:"move_block"
                  ~action:"Moved block" ~summary ~page_id:pid ~page_title:ptitle
                  ~block_id:src_id ~breadcrumb:new_crumb
                  ~before_content:src_blk.content
                  ~after_content:src_blk.content ~undo_ops:move_undo ()
              in
              cb
                (tool_ok
                   (`Assoc
                     ([
                        ("ok", `Bool true);
                        ("edit_id", `String entry.id);
                        ("block_id", `String src_id);
                        ("page_id", `String pid);
                        ("page_title", `String ptitle);
                        ("breadcrumb", `String new_crumb);
                        ("revision", `String (block_revision next_doc moved_blk));
                      ]
                     @ receipt_url_fields ~public_origin ~page_id:pid
                         ~block_id:src_id ()))))))
  | "archive_block" -> (
      let bid = String.trim (get_str args "block_id" "") in
      let permanent =
        Option.value (get_bool_opt args "permanent") ~default:false
      in
      if bid = "" then cb (tool_err "Missing required parameter: block_id")
      else
        match Doc.get_block doc bid with
        | None -> cb (tool_err ("Block not found: " ^ bid))
        | Some orig -> (
            match check_expected_revision doc args orig with
            | Error err_json -> cb err_json
            | Ok () ->
            let pid, ptitle, crumb = breadcrumb_of_block doc bid in
            if permanent then (
              let t_mut0 = perf_now_ms () in
              let (next_doc, _), dirty =
                Doc.track_mutations (fun () -> Ops.delete_block ~now doc bid)
              in
              tm.mutation_ms <- tm.mutation_ms +. (perf_now_ms () -. t_mut0);
              commit_tracked ~prev:doc ~next:next_doc ~dirty;
              let summary =
                match get_str_opt args "reason" with
                | Some r when String.trim r <> "" -> String.trim r
                | _ -> orig.content
              in
              let entry =
                Agent_log.record ctx.agent_log ~tool:"archive_block"
                  ~action:"Deleted block" ~summary ~page_id:pid
                  ~page_title:ptitle ~block_id:bid ~breadcrumb:crumb
                  ~before_content:orig.content ()
              in
              cb
                (tool_ok
                   (`Assoc
                     ([
                        ("ok", `Bool true);
                        ("deleted", `Bool true);
                        ("edit_id", `String entry.id);
                        ("block_id", `String bid);
                        ("page_id", `String pid);
                      ]
                     @ receipt_url_fields ~public_origin ~page_id:pid ()))))
            else (
              let t_mut0 = perf_now_ms () in
              let next_doc, dirty =
                Doc.track_mutations (fun () ->
                    Ops.set_archived ~now ~archived:true doc [ bid ])
              in
              tm.mutation_ms <- tm.mutation_ms +. (perf_now_ms () -. t_mut0);
              commit_tracked ~prev:doc ~next:next_doc ~dirty;
              let updated =
                Option.value (Doc.get_block next_doc bid) ~default:orig
              in
              let summary =
                match get_str_opt args "reason" with
                | Some r when String.trim r <> "" -> String.trim r
                | _ -> orig.content
              in
              let entry =
                Agent_log.record ctx.agent_log ~tool:"archive_block"
                  ~action:"Archived block" ~summary ~page_id:pid
                  ~page_title:ptitle ~block_id:bid ~breadcrumb:crumb
                  ~before_content:orig.content ~after_content:orig.content
                  ~before_archived:orig.archived ~after_archived:true ()
              in
              cb
                (tool_ok
                   (`Assoc
                     ([
                        ("ok", `Bool true);
                        ("archived", `Bool true);
                        ("edit_id", `String entry.id);
                        ("block_id", `String bid);
                        ("page_id", `String pid);
                        ("revision", `String (block_revision next_doc updated));
                      ]
                     @ receipt_url_fields ~public_origin ~page_id:pid
                         ~block_id:bid ()))))))
  | "import_markdown" -> (
      let raw_md = get_str args "markdown" "" in
      if String.trim raw_md = "" then
        cb (tool_err "Missing required parameter: markdown")
      else
        let mode = get_str args "mode" "outline" in
        let table_mode =
          if get_str args "table_mode" "markdown" = "list" then
            Markdown.Table_list
          else Markdown.Table_markdown
        in
        let rec spec_of_node (n : Markdown.parsed_node) : block_spec =
          {
            spec_content = n.text;
            spec_children = List.map spec_of_node n.children;
          }
        in
        let specs =
          if mode = "raw" then
            [ { spec_content = String.trim raw_md; spec_children = [] } ]
          else
            Markdown.parse_document_md ~table_mode raw_md
            |> List.map spec_of_node
        in
        if specs = [] then
          cb (tool_err "Markdown contained no non-empty blocks to import.")
        else
          let position = get_str args "position" "bottom" in
          let after_id = get_str_opt args "after_block_id" in
          let t_mut0 = perf_now_ms () in
          let target_res_and_doc, dirty =
            Doc.track_mutations (fun () ->
                let target_res =
                  match get_str_opt args "parent_block_id" with
                  | Some pbid when String.trim pbid <> "" -> (
                      match Doc.get_block doc pbid with
                      | None -> Error ("parent_block_id not found: " ^ pbid)
                      | Some _ -> Ok (doc, Doc.Block_parent pbid))
                  | _ -> (
                      match get_str_opt args "page" with
                      | Some pspec when String.trim pspec <> "" -> (
                          match ensure_target_page ~now doc pspec with
                          | Error e -> Error e
                          | Ok (doc', page) -> Ok (doc', Doc.Page_root page.id))
                      | _ ->
                          Error
                            "Specify either parent_block_id or page for import_markdown.")
                in
                match target_res with
                | Error msg -> Error msg
                | Ok (doc1, parent_ref) ->
                    let doc2, root_ids_rev, all_ids_rev =
                      List.fold_left
                        (fun (d, rids, aids) sp ->
                          let d', rid, sub = insert_spec_tree ~now d sp in
                          (d', rid :: rids, List.rev_append sub aids))
                        (doc1, [], []) specs
                    in
                    let root_ids = List.rev root_ids_rev in
                    let all_ids = List.rev all_ids_rev in
                    let existing = Ops.get_children doc2 parent_ref in
                    let new_children =
                      match position with
                      | "top" -> root_ids @ existing
                      | "after" -> (
                          match after_id with
                          | Some aid -> (
                              match Ops.list_index_of aid existing with
                              | Some idx ->
                                  let rec insert_after i acc = function
                                    | [] -> List.rev acc @ root_ids
                                    | x :: xs when i = 0 ->
                                        List.rev (x :: acc) @ root_ids @ xs
                                    | x :: xs ->
                                        insert_after (i - 1) (x :: acc) xs
                                  in
                                  insert_after idx [] existing
                              | None -> existing @ root_ids)
                          | None -> existing @ root_ids)
                      | _ -> existing @ root_ids
                    in
                    let doc3 =
                      Ops.list_replace_children doc2 parent_ref new_children
                    in
                    let doc4 =
                      match parent_ref with
                      | Doc.Block_parent pbid -> (
                          match Doc.get_block doc3 pbid with
                          | Some pb when pb.collapsed ->
                              Ops.put_block doc3 { pb with collapsed = false }
                          | _ -> doc3)
                      | Doc.Page_root _ -> doc3
                    in
                    Ok (doc4, root_ids, all_ids))
          in
          tm.mutation_ms <- tm.mutation_ms +. (perf_now_ms () -. t_mut0);
          match target_res_and_doc with
          | Error msg -> cb (tool_err msg)
          | Ok (doc4, root_ids, all_ids) ->
              commit_tracked ~prev:doc ~next:doc4 ~dirty;
              let first_id = List.hd root_ids in
              let pid, ptitle, crumb = breadcrumb_of_block doc4 first_id in
              let first_content = (List.hd specs).spec_content in
              let summary =
                match get_str_opt args "reason" with
                | Some r when String.trim r <> "" -> String.trim r
                | _ ->
                    Printf.sprintf "Imported Markdown (%d blocks): %s"
                      (List.length all_ids) first_content
              in
              let action =
                Printf.sprintf "Imported %d blocks" (List.length all_ids)
              in
              let entry =
                Agent_log.record ctx.agent_log ~tool:"import_markdown" ~action
                  ~summary ~page_id:pid ~page_title:ptitle ~block_id:first_id
                  ~breadcrumb:crumb ~after_content:first_content
                  ~created_block_ids:all_ids ()
              in
              let first_rev =
                match Doc.get_block doc4 first_id with
                | Some b -> block_revision doc4 b
                | None -> ""
              in
              cb
                (tool_ok
                   (`Assoc
                     ([
                        ("ok", `Bool true);
                        ("edit_id", `String entry.id);
                        ("mode", `String mode);
                        ("page_id", `String pid);
                        ("page_title", `String ptitle);
                        ("breadcrumb", `String crumb);
                        ("block_id", `String first_id);
                        ("revision", `String first_rev);
                        ("blocks_created", `Int (List.length all_ids));
                        ( "created_block_ids",
                          `List (List.map (fun s -> `String s) all_ids) );
                      ]
                     @ receipt_url_fields ~public_origin ~page_id:pid
                         ~block_id:first_id ~root_ids ()))))
  | "export_markdown" -> (
      let fmt_str = get_str args "format" "document" in
      let format =
        if fmt_str = "outline" then Markdown.Export_outline
        else Markdown.Export_document
      in
      let include_archived =
        Option.value (get_bool_opt args "include_archived") ~default:false
      in
      let max_depth =
        max 0 (min 20 (Option.value (get_int_opt args "max_depth") ~default:12))
      in
      match get_str_opt args "block_id" with
      | Some bid when String.trim bid <> "" -> (
          let bid = String.trim bid in
          match Doc.get_block doc bid with
          | None -> cb (tool_err ("Block not found: " ^ bid))
          | Some _ ->
              let pid, ptitle, crumb = breadcrumb_of_block doc bid in
              let md =
                Markdown.export_subtree_md ~format ~include_archived ~max_depth
                  doc [ bid ]
              in
              cb
                (tool_ok
                   (`Assoc
                     [
                       ("page_id", `String pid);
                       ("page_title", `String ptitle);
                       ("block_id", `String bid);
                       ("breadcrumb", `String crumb);
                       ("format", `String fmt_str);
                       ("markdown", `String md);
                     ])))
      | _ -> (
          let spec = String.trim (get_str args "page" "") in
          if spec = "" then
            cb (tool_err "Provide either \"page\" or \"block_id\" to export_markdown.")
          else
            match resolve_page doc spec with
            | None -> cb (tool_err ("Page not found: " ^ spec))
            | Some page ->
                let md =
                  Markdown.export_subtree_md ~format ~include_archived
                    ~max_depth doc page.children
                in
                cb
                  (tool_ok
                     (`Assoc
                       [
                         ("page_id", `String page.id);
                         ("title", `String page.title);
                         ("format", `String fmt_str);
                         ("markdown", `String md);
                       ]))))
  | "apply_edits" -> (
      let ops_list =
        match assoc_opt "operations" args with
        | Some (`List xs) -> xs
        | _ -> []
      in
      let dry_run = Option.value (get_bool_opt args "dry_run") ~default:false in
      if ops_list = [] then
        cb (tool_err "Provide a non-empty \"operations\" array for apply_edits.")
      else
        let id_map : (string, string) Hashtbl.t = Hashtbl.create 16 in
        let id_map_order : (string * string) list ref = ref [] in
        let resolve_ref raw =
          let s = String.trim raw in
          match Hashtbl.find_opt id_map s with Some real -> real | None -> s
        in
        let resolve_opt_ref = function
          | Some s when String.trim s <> "" -> Some (resolve_ref s)
          | _ -> None
        in
        let undo_rev : Agent_log.undo_op list ref = ref [] in
        let created_ids_rev : string list ref = ref [] in
        let root_created_rev : string list ref = ref [] in
        let touched_ids_rev : string list ref = ref [] in
        let op_fail idx op_name code msg =
          Error
            (tool_err_json
               (`Assoc
                 [
                   ("ok", `Bool false);
                   ("error", `String code);
                   ("failed_index", `Int idx);
                   ("failed_op", `String op_name);
                   ("message", `String msg);
                 ]))
        in
        let t_mut0 = perf_now_ms () in
        let sim_res, dirty =
          Doc.track_mutations (fun () ->
              let rec run_ops idx cur_doc = function
                | [] -> Ok cur_doc
                | op_json :: rest -> (
                    let op_name = String.trim (get_str op_json "op" "") in
                    match op_name with
                    | "create_block" -> (
                        let temp_id_opt =
                          match get_str_opt op_json "temp_id" with
                          | Some t when String.trim t <> "" -> Some (String.trim t)
                          | _ -> None
                        in
                        match temp_id_opt with
                        | Some tid when Hashtbl.mem id_map tid ->
                            op_fail idx op_name "duplicate_temp_id"
                              ("Duplicate temp_id: " ^ tid)
                        | _ -> (
                            match parse_block_spec op_json with
                            | None ->
                                op_fail idx op_name "invalid_operation"
                                  "create_block requires a string \"content\" field."
                            | Some spec -> (
                                let position = get_str op_json "position" "bottom" in
                                let after_id =
                                  resolve_opt_ref (get_str_opt op_json "after_block_id")
                                in
                                let target_res =
                                  match
                                    resolve_opt_ref (get_str_opt op_json "parent_block_id")
                                  with
                                  | Some pbid -> (
                                      match Doc.get_block cur_doc pbid with
                                      | None ->
                                          Error
                                            ("parent_block_id not found: " ^ pbid)
                                      | Some _ ->
                                          Ok (cur_doc, Doc.Block_parent pbid))
                                  | None -> (
                                      match get_str_opt op_json "page" with
                                      | Some pspec when String.trim pspec <> "" -> (
                                          match ensure_target_page ~now cur_doc pspec with
                                          | Error e -> Error e
                                          | Ok (d', p) -> Ok (d', Doc.Page_root p.id))
                                      | _ ->
                                          Error
                                            "create_block requires parent_block_id or page.")
                                in
                                match target_res with
                                | Error e ->
                                    op_fail idx op_name "missing_reference" e
                                | Ok (d1, parent_ref) ->
                                    let d2, rid, sub_ids =
                                      insert_spec_tree ~now d1 spec
                                    in
                                    let existing = Ops.get_children d2 parent_ref in
                                    let new_children =
                                      match position with
                                      | "top" -> rid :: existing
                                      | "after" -> (
                                          match after_id with
                                          | Some aid -> (
                                              match Ops.list_index_of aid existing with
                                              | Some pos ->
                                                  Ops.list_insert_at (pos + 1) rid
                                                    existing
                                              | None -> existing @ [ rid ])
                                          | None -> existing @ [ rid ])
                                      | _ -> existing @ [ rid ]
                                    in
                                    let d3 =
                                      Ops.list_replace_children d2 parent_ref
                                        new_children
                                    in
                                    let d4 =
                                      match parent_ref with
                                      | Doc.Block_parent pbid -> (
                                          match Doc.get_block d3 pbid with
                                          | Some pb when pb.collapsed ->
                                              Ops.put_block d3
                                                { pb with collapsed = false }
                                          | _ -> d3)
                                      | Doc.Page_root _ -> d3
                                    in
                                    (match temp_id_opt with
                                    | Some tid ->
                                        Hashtbl.replace id_map tid rid;
                                        id_map_order := (tid, rid) :: !id_map_order
                                    | None -> ());
                                    created_ids_rev :=
                                      List.rev_append sub_ids !created_ids_rev;
                                    root_created_rev := rid :: !root_created_rev;
                                    touched_ids_rev := rid :: !touched_ids_rev;
                                    undo_rev :=
                                      Agent_log.Undo_delete_blocks sub_ids
                                      :: !undo_rev;
                                    run_ops (idx + 1) d4 rest)))
                    | "update_block" -> (
                        let bid =
                          resolve_ref (get_str op_json "block_id" "")
                        in
                        if bid = "" then
                          op_fail idx op_name "invalid_operation"
                            "update_block requires block_id."
                        else
                          match Doc.get_block cur_doc bid with
                          | None ->
                              op_fail idx op_name "missing_reference"
                                ("block_id not found: " ^ bid)
                          | Some orig -> (
                              match check_expected_revision cur_doc op_json orig with
                              | Error err_json -> Error err_json
                              | Ok () -> (
                                  let snooze_res =
                                    match get_str_opt op_json "snoozed_until" with
                                    | None -> Ok None
                                    | Some raw ->
                                        Result.map (fun v -> Some v)
                                          (parse_snooze_ms raw)
                                  in
                                  match snooze_res with
                                  | Error e ->
                                      op_fail idx op_name "invalid_operation" e
                                  | Ok snooze_update ->
                                      let c0 =
                                        match get_str_opt op_json "content" with
                                        | Some s -> s
                                        | None -> orig.content
                                      in
                                      let c1 =
                                        match get_str_opt op_json "todo_status" with
                                        | Some "TODO" ->
                                            Syntax.set_todo_state c0 Syntax.Todo
                                        | Some "DOING" ->
                                            Syntax.set_todo_state c0 Syntax.Doing
                                        | Some "DONE" ->
                                            Syntax.set_todo_state c0 Syntax.Done
                                        | Some "none" -> strip_todo_prefix c0
                                        | _ -> c0
                                      in
                                      let c2 =
                                        List.fold_left
                                          (fun acc tag -> Syntax.add_tag ~tag acc)
                                          c1 (get_str_list op_json "add_tags")
                                      in
                                      let c3 =
                                        List.fold_left
                                          (fun acc tag ->
                                            Syntax.remove_tag ~tag acc)
                                          c2 (get_str_list op_json "remove_tags")
                                      in
                                      let c4 =
                                        match get_int_opt op_json "pomo_minutes" with
                                        | Some m when m > 0 ->
                                            Syntax.ensure_pomo ~minutes:m c3
                                        | _ -> c3
                                      in
                                      let d1 =
                                        if c4 <> orig.content then
                                          Ops.update_block_content ~now cur_doc
                                            bid c4
                                        else cur_doc
                                      in
                                      let d2 =
                                        match snooze_update with
                                        | None -> d1
                                        | Some u ->
                                            Ops.set_snoozed ~now ~until:u d1
                                              [ bid ]
                                      in
                                      let d3 =
                                        match get_bool_opt op_json "archived" with
                                        | None -> d2
                                        | Some a when a <> orig.archived ->
                                            Ops.set_archived ~now ~archived:a d2
                                              [ bid ]
                                        | _ -> d2
                                      in
                                      if d3 != cur_doc then (
                                        let updated_b =
                                          Option.value (Doc.get_block d3 bid)
                                            ~default:orig
                                        in
                                        undo_rev :=
                                          Agent_log.Undo_restore_block
                                            {
                                              block_id = bid;
                                              content = orig.content;
                                              archived = orig.archived;
                                              snoozed_until = orig.snoozed_until;
                                              after_content =
                                                Some updated_b.content;
                                              after_archived =
                                                Some updated_b.archived;
                                            }
                                          :: !undo_rev;
                                        touched_ids_rev := bid :: !touched_ids_rev);
                                      run_ops (idx + 1) d3 rest)))
                    | "move_block" -> (
                        let src_id =
                          resolve_ref (get_str op_json "source_block_id" "")
                        in
                        let tgt_id =
                          resolve_ref (get_str op_json "target_block_id" "")
                        in
                        if src_id = "" || tgt_id = "" then
                          op_fail idx op_name "invalid_operation"
                            "move_block requires source_block_id and target_block_id."
                        else if src_id = tgt_id then
                          op_fail idx op_name "cycle_detected"
                            "Cannot move a block relative to itself."
                        else
                          match
                            ( Doc.get_block cur_doc src_id,
                              Doc.get_block cur_doc tgt_id )
                          with
                          | None, _ ->
                              op_fail idx op_name "missing_reference"
                                ("source_block_id not found: " ^ src_id)
                          | _, None ->
                              op_fail idx op_name "missing_reference"
                                ("target_block_id not found: " ^ tgt_id)
                          | Some src_blk, Some _ -> (
                              match check_expected_revision cur_doc op_json src_blk with
                              | Error err_json -> Error err_json
                              | Ok () ->
                                  if
                                    is_ancestor_block cur_doc ~ancestor:src_id
                                      ~descendant:tgt_id
                                  then
                                    op_fail idx op_name "cycle_detected"
                                      (Printf.sprintf
                                         "Cycle detected: target %s is inside source %s subtree."
                                         tgt_id src_id)
                                  else
                                    let placement =
                                      match get_str op_json "placement" "inside" with
                                      | "before" -> Ops.Before
                                      | "after" -> Ops.After
                                      | _ -> Ops.Inside
                                    in
                                    let pos_undo =
                                      capture_position_undo cur_doc src_id
                                    in
                                    let d1 =
                                      Ops.move_block_to ~now cur_doc
                                        ~source_id:src_id ~target_id:tgt_id
                                        ~placement
                                    in
                                    if d1 == cur_doc then
                                      op_fail idx op_name "invalid_move"
                                        "Move had no effect."
                                    else (
                                      (match pos_undo with
                                      | Some u -> undo_rev := u :: !undo_rev
                                      | None -> ());
                                      touched_ids_rev :=
                                        src_id :: !touched_ids_rev;
                                      run_ops (idx + 1) d1 rest)))
                    | "archive_block" -> (
                        let bid = resolve_ref (get_str op_json "block_id" "") in
                        let permanent =
                          Option.value (get_bool_opt op_json "permanent")
                            ~default:false
                        in
                        if bid = "" then
                          op_fail idx op_name "invalid_operation"
                            "archive_block requires block_id."
                        else
                          match Doc.get_block cur_doc bid with
                          | None ->
                              op_fail idx op_name "missing_reference"
                                ("block_id not found: " ^ bid)
                          | Some orig -> (
                              match check_expected_revision cur_doc op_json orig with
                              | Error err_json -> Error err_json
                              | Ok () ->
                                  if permanent then
                                    op_fail idx op_name "unsupported_operation"
                                      "Permanent delete is not supported inside reversible apply_edits (omit permanent or archive instead)."
                                  else
                                    let d1 =
                                      Ops.set_archived ~now ~archived:true
                                        cur_doc [ bid ]
                                    in
                                    undo_rev :=
                                      Agent_log.Undo_restore_block
                                        {
                                          block_id = bid;
                                          content = orig.content;
                                          archived = orig.archived;
                                          snoozed_until = orig.snoozed_until;
                                          after_content = Some orig.content;
                                          after_archived = Some true;
                                        }
                                      :: !undo_rev;
                                    touched_ids_rev := bid :: !touched_ids_rev;
                                    run_ops (idx + 1) d1 rest))
                    | other ->
                        op_fail idx other "invalid_operation"
                          ("Unknown apply_edits op: " ^ other))
              in
              run_ops 0 doc ops_list)
        in
        tm.mutation_ms <- tm.mutation_ms +. (perf_now_ms () -. t_mut0);
        match sim_res with
        | Error err_json -> cb err_json
        | Ok next_doc ->
            let id_map_json =
              `Assoc
                (List.rev !id_map_order
                |> List.map (fun (k, v) -> (k, `String v)))
            in
            let created_ids = List.rev !created_ids_rev in
            let root_ids = List.rev !root_created_rev in
            let touched_ids = List.rev !touched_ids_rev in
            if dry_run then
              cb
                (tool_ok
                   (`Assoc
                     [
                       ("ok", `Bool true);
                       ("dry_run", `Bool true);
                       ("operations_validated", `Int (List.length ops_list));
                       ("id_map", id_map_json);
                       ( "created_block_ids",
                         `List (List.map (fun s -> `String s) created_ids) );
                     ]))
            else (
              commit_tracked ~prev:doc ~next:next_doc ~dirty;
              let primary_bid =
                match root_ids @ touched_ids with hd :: _ -> hd | [] -> ""
              in
              let pid, ptitle, crumb =
                if primary_bid <> "" then breadcrumb_of_block next_doc primary_bid
                else ("", "", "")
              in
              let summary =
                match get_str_opt args "reason" with
                | Some r when String.trim r <> "" -> String.trim r
                | _ ->
                    Printf.sprintf "Applied %d outline edits"
                      (List.length ops_list)
              in
              let undo_ops = List.rev !undo_rev in
              let entry =
                Agent_log.record ctx.agent_log ~tool:"apply_edits"
                  ~action:(Printf.sprintf "Applied %d edits" (List.length ops_list))
                  ~summary ~page_id:pid ~page_title:ptitle ~block_id:primary_bid
                  ~breadcrumb:crumb ~created_block_ids:created_ids ~undo_ops ()
              in
              let revisions =
                `Assoc
                  (touched_ids
                  |> List.filter_map (fun bid ->
                         match Doc.get_block next_doc bid with
                         | Some b -> Some (bid, `String (block_revision next_doc b))
                         | None -> None))
              in
              cb
                (tool_ok
                   (`Assoc
                     ([
                        ("ok", `Bool true);
                        ("edit_id", `String entry.id);
                        ("operations_applied", `Int (List.length ops_list));
                        ("page_id", `String pid);
                        ("page_title", `String ptitle);
                        ("breadcrumb", `String crumb);
                        ("id_map", id_map_json);
                        ( "created_block_ids",
                          `List (List.map (fun s -> `String s) created_ids) );
                        ("revisions", revisions);
                      ]
                     @ receipt_url_fields ~public_origin ~page_id:pid
                         ?block_id:(if primary_bid <> "" then Some primary_bid else None)
                         ?root_ids:(if root_ids <> [] then Some root_ids else None)
                         ())))))
  | "create_email_draft" -> (
      let body_txt = get_str args "body" "" in
      let thread_bid_opt =
        match get_str_opt args "thread_block_id" with
        | Some s when String.trim s <> "" -> Some (String.trim s)
        | _ -> None
      in
      let reply_all = Option.value (get_bool_opt args "reply_all") ~default:false in
      let to_override = String.trim (get_str args "to" "") in
      let cc_override = String.trim (get_str args "cc" "") in
      let from_override = String.trim (get_str args "from" "") in
      let subj_override = String.trim (get_str args "subject" "") in
      let ensure_re s =
        let low = String.lowercase_ascii (String.trim s) in
        if String.length low >= 3 && String.sub low 0 3 = "re:" then s
        else "Re: " ^ s
      in
      let setup_res =
        match thread_bid_opt with
        | Some tbid -> (
            match Doc.get_block doc tbid with
            | Some ({ mail = Some tm; _ } as _tblk) ->
                let to_addrs =
                  if to_override <> "" then to_override else tm.from_addr
                in
                let cc_addrs =
                  if cc_override <> "" then cc_override
                  else if reply_all then tm.cc_addrs
                  else ""
                in
                let from_addr =
                  if from_override <> "" then from_override else tm.delivered_to
                in
                let subject =
                  if subj_override <> "" then subj_override
                  else ensure_re tm.subject
                in
                Ok
                  ( Some tbid,
                    {
                      Doc.kind = Doc.Mail_draft;
                      thread_id = tm.thread_id;
                      message_id = "";
                      rfc_message_id = tm.rfc_message_id;
                      subject;
                      from_addr;
                      to_addrs;
                      cc_addrs;
                      delivered_to = tm.delivered_to;
                      date_ms = now;
                      unread = false;
                      in_inbox = false;
                      has_html = false;
                      message_count = 1;
                      attachments = [];
                    } )
            | Some _ -> Error ("Block is not an email thread: " ^ tbid)
            | None -> Error ("Thread block not found: " ^ tbid))
        | None ->
            if to_override = "" then
              Error "Provide either thread_block_id or \"to\" for create_email_draft."
            else
              Ok
                ( None,
                  {
                    Doc.kind = Doc.Mail_draft;
                    thread_id = "";
                    message_id = "";
                    rfc_message_id = "";
                    subject =
                      (if subj_override <> "" then subj_override else "(No subject)");
                    from_addr = from_override;
                    to_addrs = to_override;
                    cc_addrs = cc_override;
                    delivered_to = from_override;
                    date_ms = now;
                    unread = false;
                    in_inbox = false;
                    has_html = false;
                    message_count = 1;
                    attachments = [];
                  } )
      in
      match setup_res with
      | Error msg -> cb (tool_err msg)
      | Ok (parent_tbid_opt, draft_meta) ->
          let t_mut0 = perf_now_ms () in
          let (next_doc, draft_bid, pid, ptitle, crumb), dirty =
            Doc.track_mutations (fun () ->
                let draft_blk =
                  Ops.make_block ~now ~mail:(Some draft_meta) body_txt
                in
                match parent_tbid_opt with
                | Some tbid ->
                    let d1 = Ops.put_block doc draft_blk in
                    let d2 =
                      match Doc.get_block d1 tbid with
                      | Some tb ->
                          Ops.put_block d1
                            {
                              tb with
                              children = tb.children @ [ draft_blk.id ];
                              collapsed = false;
                              updated_at = now;
                            }
                      | None -> d1
                    in
                    let pid, ptitle, crumb = breadcrumb_of_block d2 draft_blk.id in
                    (d2, draft_blk.id, pid, ptitle, crumb)
                | None ->
                    let d1, inbox_p = Ops.ensure_inbox_page ~now doc in
                    let d2 = Ops.put_block d1 draft_blk in
                    let d3 =
                      Ops.put_page d2
                        { inbox_p with children = draft_blk.id :: inbox_p.children }
                    in
                    (d3, draft_blk.id, inbox_p.id, inbox_p.title, ""))
          in
          tm.mutation_ms <- tm.mutation_ms +. (perf_now_ms () -. t_mut0);
          let t_c0 = perf_now_ms () in
          ctx.commit_doc ~dirty ~prev:doc ~next:next_doc ();
          tm.commit_ms <- tm.commit_ms +. (perf_now_ms () -. t_c0);
          let reason = String.trim (get_str args "reason" "") in
          let summary =
            if reason <> "" then reason
            else Printf.sprintf "Draft email to %s: %s" draft_meta.to_addrs draft_meta.subject
          in
          let entry =
            Agent_log.record ctx.agent_log ~tool:"create_email_draft"
              ~action:"Created email draft" ~summary ~page_id:pid
              ~page_title:ptitle ~block_id:draft_bid ~breadcrumb:crumb
              ~created_block_ids:[ draft_bid ]
              ~undo_ops:[ Agent_log.Undo_delete_blocks [ draft_bid ] ]
              ()
          in
          let gmail_connected, gmail_email, send_as =
            Mail.send_as_info ctx.mail
          in
          let thread_context =
            let tbid_opt =
              match parent_tbid_opt with
              | Some id -> Some id
              | None ->
                  if draft_meta.thread_id <> "" then
                    Some (Doc.mail_thread_block_id draft_meta.thread_id)
                  else None
            in
            match tbid_opt with
            | Some tbid -> (
                match Doc.get_block next_doc tbid with
                | Some { mail = Some tm; _ } ->
                    let tpid, _, _ = breadcrumb_of_block next_doc tbid in
                    `Assoc
                      [
                        ("thread_block_id", `String tbid);
                        ("thread_id", `String tm.thread_id);
                        ("subject", `String tm.subject);
                        ("from", `String tm.from_addr);
                        ("message_count", `Int tm.message_count);
                        ( "thread_url",
                          make_block_url public_origin ~page_id:tpid
                            ~block_id:tbid );
                      ]
                | _ -> `Null)
            | None -> `Null
          in
          let base_fields =
            [
              ("ok", `Bool true);
              ("edit_id", `String entry.id);
              ("block_id", `String draft_bid);
              ("page_id", `String pid);
              ("page_title", `String ptitle);
              ("mail", Codec.json_of_mail_meta draft_meta);
            ]
            @ receipt_url_fields ~public_origin ~page_id:pid
                ~block_id:draft_bid ()
          in
          let ui_token =
            email_draft_ui_token ~secret:ctx.ui_secret ~block_id:draft_bid
          in
          let structured_fields =
            base_fields
            @ [
                ("status", `String "draft");
                ("body", `String body_txt);
                ("gmail_connected", `Bool gmail_connected);
                ("gmail_email", `String gmail_email);
                ("send_as", send_as);
                ("thread_context", thread_context);
                ("ui_token", `String ui_token);
              ]
          in
          cb
            (tool_ok_structured ~tm ~content_json:(`Assoc base_fields)
               ~structured_json:(`Assoc structured_fields) ()))
  | "app_get_email_draft" -> (
      let bid = String.trim (get_str args "block_id" "") in
      if bid = "" then cb (tool_err "Missing block_id.")
      else
        let gmail_connected, gmail_email, send_as =
          Mail.send_as_info ctx.mail
        in
        match Doc.get_block doc bid with
        | Some ({ mail = Some ({ kind = Doc.Mail_draft; _ } as dm); _ } as blk)
          ->
            let pid, ptitle, _ = breadcrumb_of_block doc bid in
            let thread_context =
              if dm.thread_id = "" then `Null
              else
                let tbid = Doc.mail_thread_block_id dm.thread_id in
                match Doc.get_block doc tbid with
                | Some { mail = Some tm; _ } ->
                    let tpid, _, _ = breadcrumb_of_block doc tbid in
                    `Assoc
                      [
                        ("thread_block_id", `String tbid);
                        ("thread_id", `String tm.thread_id);
                        ("subject", `String tm.subject);
                        ("from", `String tm.from_addr);
                        ("message_count", `Int tm.message_count);
                        ( "thread_url",
                          make_block_url public_origin ~page_id:tpid
                            ~block_id:tbid );
                      ]
                | _ -> `Null
            in
            let payload =
              `Assoc
                ([
                   ("ok", `Bool true);
                   ("status", `String "draft");
                   ("block_id", `String bid);
                   ("page_id", `String pid);
                   ("page_title", `String ptitle);
                   ("body", `String blk.content);
                   ("mail", Codec.json_of_mail_meta dm);
                   ("gmail_connected", `Bool gmail_connected);
                   ("gmail_email", `String gmail_email);
                   ("send_as", send_as);
                   ("thread_context", thread_context);
                 ]
                @ receipt_url_fields ~public_origin ~page_id:pid ~block_id:bid
                    ())
            in
            cb
              (tool_ok_structured ~tm ~content_json:payload
                 ~structured_json:payload ())
        | _ -> (
            match Hashtbl.find_opt ctx.sent_drafts bid with
            | Some sd ->
                let thread_url =
                  if sd.sd_thread_block_id = "" then `Null
                  else
                    let tpid, _, _ =
                      breadcrumb_of_block doc sd.sd_thread_block_id
                    in
                    make_block_url public_origin ~page_id:tpid
                      ~block_id:sd.sd_thread_block_id
                in
                let payload =
                  `Assoc
                    [
                      ("ok", `Bool true);
                      ("status", `String "sent");
                      ("block_id", `String bid);
                      ("message_id", `String sd.sd_message_id);
                      ("thread_id", `String sd.sd_thread_id);
                      ("sent_at", `Float sd.sd_sent_at);
                      ("from_addr", `String sd.sd_from_addr);
                      ("to_addrs", `String sd.sd_to_addrs);
                      ("cc_addrs", `String sd.sd_cc_addrs);
                      ("subject", `String sd.sd_subject);
                      ("body", `String sd.sd_body);
                      ("thread_url", thread_url);
                      ("gmail_connected", `Bool gmail_connected);
                      ("gmail_email", `String gmail_email);
                      ("send_as", send_as);
                    ]
                in
                cb
                  (tool_ok_structured ~tm ~content_json:payload
                     ~structured_json:payload ())
            | None ->
                let payload =
                  `Assoc
                    [
                      ("ok", `Bool true);
                      ("status", `String "missing");
                      ("block_id", `String bid);
                      ("gmail_connected", `Bool gmail_connected);
                      ("gmail_email", `String gmail_email);
                      ("send_as", send_as);
                    ]
                in
                cb
                  (tool_ok_structured ~tm ~content_json:payload
                     ~structured_json:payload ())))
  | "app_save_email_draft" -> (
      let bid = String.trim (get_str args "block_id" "") in
      let token = get_str args "ui_token" "" in
      if bid = "" then cb (tool_err "Missing block_id.")
      else if
        not
          (verify_email_draft_ui_token ~secret:ctx.ui_secret ~block_id:bid
             ~token)
      then cb (tool_err "Invalid or missing UI token for saving email draft.")
      else
        match Doc.get_block doc bid with
        | Some ({ mail = Some ({ kind = Doc.Mail_draft; _ } as dm); _ } as blk)
          ->
            let next_from =
              match get_str_opt args "from" with
              | Some s -> String.trim s
              | None -> dm.from_addr
            in
            let next_to =
              match get_str_opt args "to" with
              | Some s -> String.trim s
              | None -> dm.to_addrs
            in
            let next_cc =
              match get_str_opt args "cc" with
              | Some s -> String.trim s
              | None -> dm.cc_addrs
            in
            let next_subject =
              match get_str_opt args "subject" with
              | Some s -> String.trim s
              | None -> dm.subject
            in
            let next_body =
              match get_str_opt args "body" with
              | Some s -> s
              | None -> blk.content
            in
            let next_dm =
              {
                dm with
                from_addr = next_from;
                to_addrs = next_to;
                cc_addrs = next_cc;
                subject = next_subject;
              }
            in
            let t_mut0 = perf_now_ms () in
            let next_doc, dirty =
              Doc.track_mutations (fun () ->
                  Ops.put_block doc
                    {
                      blk with
                      content = next_body;
                      mail = Some next_dm;
                      updated_at = now;
                    })
            in
            tm.mutation_ms <- tm.mutation_ms +. (perf_now_ms () -. t_mut0);
            commit_tracked ~prev:doc ~next:next_doc ~dirty;
            let payload =
              `Assoc
                [
                  ("ok", `Bool true);
                  ("status", `String "draft");
                  ("block_id", `String bid);
                  ("saved_at", `Float now);
                  ("body", `String next_body);
                  ("mail", Codec.json_of_mail_meta next_dm);
                ]
            in
            cb
              (tool_ok_structured ~tm ~content_json:payload
                 ~structured_json:payload ())
        | Some _ -> cb (tool_err ("Block is not an email draft: " ^ bid))
        | None -> cb (tool_err ("Email draft block not found: " ^ bid)))
  | "app_send_email_draft" -> (
      let bid = String.trim (get_str args "block_id" "") in
      let token = get_str args "ui_token" "" in
      if bid = "" then cb (tool_err "Missing block_id.")
      else if
        not
          (verify_email_draft_ui_token ~secret:ctx.ui_secret ~block_id:bid
             ~token)
      then cb (tool_err "Invalid or missing UI token for sending email draft.")
      else if Hashtbl.mem ctx.sent_drafts bid then
        cb (tool_err "This email draft has already been sent.")
      else if Hashtbl.mem ctx.sending_drafts bid then
        cb (tool_err "This email draft is already being sent.")
      else
        match Doc.get_block doc bid with
        | Some ({ mail = Some ({ kind = Doc.Mail_draft; _ } as dm); _ } as blk)
          ->
            let from_addr =
              match get_str_opt args "from" with
              | Some s -> String.trim s
              | None -> dm.from_addr
            in
            let to_addrs =
              match get_str_opt args "to" with
              | Some s -> String.trim s
              | None -> dm.to_addrs
            in
            let cc_addrs =
              match get_str_opt args "cc" with
              | Some s -> String.trim s
              | None -> dm.cc_addrs
            in
            let subject =
              match get_str_opt args "subject" with
              | Some s -> String.trim s
              | None -> dm.subject
            in
            let body_txt =
              match get_str_opt args "body" with
              | Some s -> s
              | None -> blk.content
            in
            if to_addrs = "" then
              cb (tool_err "Recipient (To) is required before sending.")
            else (
              Hashtbl.replace ctx.sending_drafts bid ();
              Mail.send_draft ctx.mail ~draft_block_id:bid ~from_addr ~to_addrs
                ~cc_addrs ~subject ~body:body_txt ~thread_id:dm.thread_id
                ~in_reply_to:dm.rfc_message_id ~references:dm.rfc_message_id
                (function
                | Error err ->
                    Hashtbl.remove ctx.sending_drafts bid;
                    cb (tool_err err)
                | Ok res_json ->
                    Hashtbl.remove ctx.sending_drafts bid;
                    let sent_at = now_ms () in
                    let message_id = get_str res_json "messageId" "" in
                    let thread_id = get_str res_json "threadId" dm.thread_id in
                    let thread_bid =
                      if thread_id <> "" then
                        Doc.mail_thread_block_id thread_id
                      else ""
                    in
                    Hashtbl.replace ctx.sent_drafts bid
                      {
                        sd_message_id = message_id;
                        sd_thread_id = thread_id;
                        sd_sent_at = sent_at;
                        sd_from_addr = from_addr;
                        sd_to_addrs = to_addrs;
                        sd_cc_addrs = cc_addrs;
                        sd_subject = subject;
                        sd_body = body_txt;
                        sd_thread_block_id = thread_bid;
                      };
                    let live_doc = ctx.get_doc () in
                    let thread_url =
                      if thread_bid = "" then `Null
                      else
                        let tpid, _, _ =
                          breadcrumb_of_block live_doc thread_bid
                        in
                        make_block_url public_origin ~page_id:tpid
                          ~block_id:thread_bid
                    in
                    let payload =
                      `Assoc
                        [
                          ("ok", `Bool true);
                          ("status", `String "sent");
                          ("block_id", `String bid);
                          ("message_id", `String message_id);
                          ("thread_id", `String thread_id);
                          ("sent_at", `Float sent_at);
                          ("thread_url", thread_url);
                        ]
                    in
                    cb
                      (tool_ok_structured ~tm ~content_json:payload
                         ~structured_json:payload ())))
        | Some _ -> cb (tool_err ("Block is not an email draft: " ^ bid))
        | None -> cb (tool_err ("Email draft block not found: " ^ bid)))
  | "app_discard_email_draft" -> (
      let bid = String.trim (get_str args "block_id" "") in
      let token = get_str args "ui_token" "" in
      if bid = "" then cb (tool_err "Missing block_id.")
      else if
        not
          (verify_email_draft_ui_token ~secret:ctx.ui_secret ~block_id:bid
             ~token)
      then
        cb (tool_err "Invalid or missing UI token for discarding email draft.")
      else
        match Doc.get_block doc bid with
        | Some { mail = Some { kind = Doc.Mail_draft; _ }; _ } ->
            let t_mut0 = perf_now_ms () in
            let next_doc, dirty =
              Doc.track_mutations (fun () -> fst (Ops.delete_block doc bid ~now))
            in
            tm.mutation_ms <- tm.mutation_ms +. (perf_now_ms () -. t_mut0);
            commit_tracked ~prev:doc ~next:next_doc ~dirty;
            let payload =
              `Assoc
                [
                  ("ok", `Bool true);
                  ("status", `String "discarded");
                  ("block_id", `String bid);
                ]
            in
            cb
              (tool_ok_structured ~tm ~content_json:payload
                 ~structured_json:payload ())
        | Some _ -> cb (tool_err ("Block is not an email draft: " ^ bid))
        | None -> cb (tool_err ("Email draft block not found: " ^ bid)))
  | "propose_outline_edit" -> (
      let raw_block_id = String.trim (get_str args "block_id" "") in
      let mode_str =
        match get_str_opt args "mode" with
        | Some s when String.lowercase_ascii (String.trim s) = "edit" -> "edit"
        | Some s when String.lowercase_ascii (String.trim s) = "insert" ->
            "insert"
        | _ -> if raw_block_id <> "" then "edit" else "insert"
      in
      let reason = String.trim (get_str args "reason" "") in
      let apply_text_mods base_text =
        let c1 =
          match get_str_opt args "todo_status" with
          | Some "TODO" -> Syntax.set_todo_state base_text Syntax.Todo
          | Some "DOING" -> Syntax.set_todo_state base_text Syntax.Doing
          | Some "DONE" -> Syntax.set_todo_state base_text Syntax.Done
          | Some "none" -> strip_todo_prefix base_text
          | _ -> base_text
        in
        let c2 =
          List.fold_left
            (fun acc tag -> Syntax.add_tag ~tag acc)
            c1 (get_str_list args "add_tags")
        in
        List.fold_left
          (fun acc tag -> Syntax.remove_tag ~tag acc)
          c2 (get_str_list args "remove_tags")
      in
      let sib_json (bid : string) =
        match Doc.get_block doc bid with
        | None -> None
        | Some b when b.archived -> None
        | Some b ->
            let vis_kids =
              List.filter
                (fun cid ->
                  match Doc.get_block doc cid with
                  | Some cb -> not cb.archived
                  | None -> false)
                b.children
            in
            Some
              (`Assoc
                [
                  ("block_id", `String b.id);
                  ("content", `String b.content);
                  ("child_count", `Int (List.length vis_kids));
                ])
      in
      let slice_neighbors ~vis_ids ~idx_before_end ~idx_after_start =
        let arr = Array.of_list vis_ids in
        let n = Array.length arr in
        let before_start = max 0 (idx_before_end - 3) in
        let more_before = before_start in
        let before_rev = ref [] in
        for i = before_start to min (n - 1) (idx_before_end - 1) do
          match sib_json arr.(i) with
          | Some j -> before_rev := j :: !before_rev
          | None -> ()
        done;
        let after_end = min n (idx_after_start + 3) in
        let more_after = max 0 (n - after_end) in
        let after_rev = ref [] in
        for i = max 0 idx_after_start to after_end - 1 do
          match sib_json arr.(i) with
          | Some j -> after_rev := j :: !after_rev
          | None -> ()
        done;
        (List.rev !before_rev, List.rev !after_rev, more_before, more_after)
      in
      let page_titles =
        Doc.all_pages doc
        |> List.map (fun (p : Doc.page) -> p.title)
        |> List.sort_uniq String.compare
        |> take_list 150
        |> List.map (fun s -> `String s)
      in
      let proposal_id = Id.fresh ~prefix:"prop" () in
      let ui_token =
        outline_proposal_ui_token ~secret:ctx.ui_secret ~proposal_id
      in
      if mode_str = "edit" then
        if raw_block_id = "" then
          cb (tool_err "Provide block_id when mode=\"edit\".")
        else
          match Doc.get_block doc raw_block_id with
          | None -> cb (tool_err ("Block not found: " ^ raw_block_id))
          | Some orig_blk ->
              let pid, ptitle, crumb_parent =
                breadcrumb_of_block doc raw_block_id
              in
              let breadcrumb =
                if crumb_parent <> "" then ptitle ^ " > " ^ crumb_parent
                else ptitle
              in
              let parent_ref_opt = Doc.find_parent doc raw_block_id in
              let parent_bid_opt, parent_content, all_sibs =
                match parent_ref_opt with
                | Some (Doc.Block_parent pbid) ->
                    let pc =
                      match Doc.get_block doc pbid with
                      | Some pb -> pb.content
                      | None -> ""
                    in
                    (Some pbid, pc, Ops.get_children doc (Doc.Block_parent pbid))
                | Some (Doc.Page_root rpid) ->
                    (None, "", Ops.get_children doc (Doc.Page_root rpid))
                | None -> (None, "", [])
              in
              let vis_sibs =
                List.filter
                  (fun sid ->
                    sid = raw_block_id
                    ||
                    match Doc.get_block doc sid with
                    | Some sb -> not sb.archived
                    | None -> false)
                  all_sibs
              in
              let self_idx =
                Option.value (Ops.list_index_of raw_block_id vis_sibs)
                  ~default:0
              in
              let sibs_before, sibs_after, more_before, more_after =
                slice_neighbors ~vis_ids:vis_sibs ~idx_before_end:self_idx
                  ~idx_after_start:(self_idx + 1)
              in
              let base_content =
                match get_str_opt args "content" with
                | Some s -> s
                | None -> orig_blk.content
              in
              let proposed_content = apply_text_mods base_content in
              let proposed_children, children_truncated, truncated_count =
                match assoc_opt "children" args with
                | Some (`List xs) ->
                    let specs = List.filter_map parse_block_spec xs in
                    (List.map collect_spec_json specs, false, 0)
                | _ ->
                    collect_existing_subtree_for_proposal doc ~max_depth:4
                      ~max_nodes:40 raw_block_id
              in
              let proposed_block_json =
                `Assoc
                  [
                    ("block_id", `String raw_block_id);
                    ("content", `String proposed_content);
                    ("children", `List proposed_children);
                  ]
              in
              Hashtbl.replace ctx.outline_proposals proposal_id
                {
                  op_status = "pending";
                  op_edit_id = "";
                  op_block_id = raw_block_id;
                  op_page_id = pid;
                  op_block_url =
                    make_block_url public_origin ~page_id:pid
                      ~block_id:raw_block_id;
                };
              let content_fields =
                [
                  ("ok", `Bool true);
                  ("proposal_id", `String proposal_id);
                  ("status", `String "pending");
                  ("mode", `String "edit");
                  ("block_id", `String raw_block_id);
                  ("page_id", `String pid);
                  ("page_title", `String ptitle);
                  ("breadcrumb", `String breadcrumb);
                  ("original_content", `String orig_blk.content);
                  ("proposed_content", `String proposed_content);
                  ("reason", `String reason);
                ]
                @ receipt_url_fields ~public_origin ~page_id:pid
                    ~block_id:raw_block_id ()
              in
              let structured_fields =
                content_fields
                @ [
                    ("target_block_id", `String raw_block_id);
                    ( "parent_block_id",
                      match parent_bid_opt with
                      | Some p -> `String p
                      | None -> `Null );
                    ("parent_content", `String parent_content);
                    ("position", `String "in_place");
                    ("siblings_before", `List sibs_before);
                    ("siblings_after", `List sibs_after);
                    ("more_before", `Int more_before);
                    ("more_after", `Int more_after);
                    ("proposed_block", proposed_block_json);
                    ("children_truncated", `Bool children_truncated);
                    ("truncated_child_count", `Int truncated_count);
                    ("page_titles", `List page_titles);
                    ("ui_token", `String ui_token);
                  ]
              in
              cb
                (tool_ok_structured ~tm
                   ~content_json:(`Assoc content_fields)
                   ~structured_json:(`Assoc structured_fields) ())
      else
        let raw_specs =
          match assoc_opt "blocks" args with
          | Some (`List xs) when xs <> [] -> List.filter_map parse_block_spec xs
          | _ -> (
              match get_str_opt args "content" with
              | Some c -> [ { spec_content = apply_text_mods c; spec_children = [] } ]
              | None -> [])
        in
        if raw_specs = [] then
          cb (tool_err "Provide \"content\" or \"blocks\" for propose_outline_edit.")
        else
          let before_bid = String.trim (get_str args "before_block_id" "") in
          let after_bid = String.trim (get_str args "after_block_id" "") in
          let parent_bid_arg = String.trim (get_str args "parent_block_id" "") in
          let page_arg = String.trim (get_str args "page" "") in
          let pos_arg = String.lowercase_ascii (String.trim (get_str args "position" "bottom")) in
          let anchor_bid =
            if before_bid <> "" then Some (`Before, before_bid)
            else if after_bid <> "" then Some (`After, after_bid)
            else None
          in
          let target_res =
            match anchor_bid with
            | Some (dir, abid) -> (
                match Doc.find_parent doc abid with
                | None -> Error ("Anchor sibling block not found: " ^ abid)
                | Some (Doc.Block_parent pbid) ->
                    let pid, ptitle, crumb = breadcrumb_of_block doc pbid in
                    let pcontent =
                      match Doc.get_block doc pbid with
                      | Some pb -> pb.content
                      | None -> ""
                    in
                    let p_label = String.trim (Syntax.plain_label pcontent) in
                    let full_crumb =
                      let parts =
                        List.filter (fun s -> s <> "") [ ptitle; crumb; p_label ]
                      in
                      String.concat " > " parts
                    in
                    Ok
                      ( pid,
                        ptitle,
                        full_crumb,
                        Some pbid,
                        pcontent,
                        Ops.get_children doc (Doc.Block_parent pbid),
                        Some (dir, abid) )
                | Some (Doc.Page_root pid) ->
                    let ptitle =
                      match Doc.get_page doc pid with
                      | Some p -> p.title
                      | None -> pid
                    in
                    Ok
                      ( pid,
                        ptitle,
                        ptitle,
                        None,
                        "",
                        Ops.get_children doc (Doc.Page_root pid),
                        Some (dir, abid) ))
            | None ->
                if parent_bid_arg <> "" then
                  match Doc.get_block doc parent_bid_arg with
                  | None -> Error ("Parent block not found: " ^ parent_bid_arg)
                  | Some pb ->
                      let pid, ptitle, crumb =
                        breadcrumb_of_block doc parent_bid_arg
                      in
                      let p_label = String.trim (Syntax.plain_label pb.content) in
                      let full_crumb =
                        let parts =
                          List.filter (fun s -> s <> "") [ ptitle; crumb; p_label ]
                        in
                        String.concat " > " parts
                      in
                      Ok
                        ( pid,
                          ptitle,
                          full_crumb,
                          Some parent_bid_arg,
                          pb.content,
                          pb.children,
                          None )
                else if page_arg <> "" then
                  match resolve_page doc page_arg with
                  | Some p ->
                      Ok (p.id, p.title, p.title, None, "", p.children, None)
                  | None ->
                      Ok (page_arg, page_arg, page_arg, None, "", [], None)
                else
                  Error
                    "Provide parent_block_id, before_block_id, after_block_id, or page."
          in
          match target_res with
          | Error msg -> cb (tool_err msg)
          | Ok (pid, ptitle, breadcrumb, parent_bid_opt, parent_content, all_sibs, anchor_opt) ->
              let vis_sibs =
                List.filter
                  (fun sid ->
                    match Doc.get_block doc sid with
                    | Some sb -> not sb.archived
                    | None -> false)
                  all_sibs
              in
              let ins_idx, eff_pos =
                match anchor_opt with
                | Some (`Before, abid) ->
                    let idx =
                      Option.value (Ops.list_index_of abid vis_sibs) ~default:0
                    in
                    (idx, "before")
                | Some (`After, abid) ->
                    let idx =
                      match Ops.list_index_of abid vis_sibs with
                      | Some i -> i + 1
                      | None -> List.length vis_sibs
                    in
                    (idx, "after")
                | None ->
                    if pos_arg = "top" then (0, "top")
                    else (List.length vis_sibs, "bottom")
              in
              let sibs_before, sibs_after, more_before, more_after =
                slice_neighbors ~vis_ids:vis_sibs ~idx_before_end:ins_idx
                  ~idx_after_start:ins_idx
              in
              let proposed_blocks_json = List.map collect_spec_json raw_specs in
              Hashtbl.replace ctx.outline_proposals proposal_id
                {
                  op_status = "pending";
                  op_edit_id = "";
                  op_block_id = "";
                  op_page_id = pid;
                  op_block_url = make_page_url public_origin pid;
                };
              let content_fields =
                [
                  ("ok", `Bool true);
                  ("proposal_id", `String proposal_id);
                  ("status", `String "pending");
                  ("mode", `String "insert");
                  ("page_id", `String pid);
                  ("page_title", `String ptitle);
                  ("breadcrumb", `String breadcrumb);
                  ("position", `String eff_pos);
                  ("reason", `String reason);
                ]
                @ receipt_url_fields ~public_origin ~page_id:pid
                    ?block_id:parent_bid_opt ()
              in
              let structured_fields =
                content_fields
                @ [
                    ( "parent_block_id",
                      match parent_bid_opt with
                      | Some p -> `String p
                      | None -> `Null );
                    ("parent_content", `String parent_content);
                    ("siblings_before", `List sibs_before);
                    ("siblings_after", `List sibs_after);
                    ("more_before", `Int more_before);
                    ("more_after", `Int more_after);
                    ("proposed_blocks", `List proposed_blocks_json);
                    ("page_titles", `List page_titles);
                    ("ui_token", `String ui_token);
                  ]
              in
              cb
                (tool_ok_structured ~tm
                   ~content_json:(`Assoc content_fields)
                   ~structured_json:(`Assoc structured_fields) ()))
  | "app_get_outline_proposal" -> (
      let pid = String.trim (get_str args "proposal_id" "") in
      if pid = "" then cb (tool_err "Missing proposal_id.")
      else
        let payload =
          match Hashtbl.find_opt ctx.outline_proposals pid with
          | Some st ->
              `Assoc
                [
                  ("ok", `Bool true);
                  ("proposal_id", `String pid);
                  ("status", `String st.op_status);
                  ("edit_id", `String st.op_edit_id);
                  ("block_id", `String st.op_block_id);
                  ("page_id", `String st.op_page_id);
                  ("block_url", st.op_block_url);
                ]
          | None ->
              `Assoc
                [
                  ("ok", `Bool true);
                  ("proposal_id", `String pid);
                  ("status", `String "pending");
                ]
        in
        cb
          (tool_ok_structured ~tm ~content_json:payload
             ~structured_json:payload ()))
  | "app_apply_outline_proposal" -> (
      let proposal_id = String.trim (get_str args "proposal_id" "") in
      let token = get_str args "ui_token" "" in
      let mode_str = String.lowercase_ascii (String.trim (get_str args "mode" "insert")) in
      let reason = String.trim (get_str args "reason" "") in
      if proposal_id = "" then cb (tool_err "Missing proposal_id.")
      else if
        not
          (verify_outline_proposal_ui_token ~secret:ctx.ui_secret ~proposal_id
             ~token)
      then cb (tool_err "Invalid or missing UI token for applying outline proposal.")
      else
        match Hashtbl.find_opt ctx.outline_proposals proposal_id with
        | Some { op_status = "applied"; _ } ->
            cb (tool_err "This outline proposal has already been applied.")
        | Some { op_status = "discarded"; _ } ->
            cb (tool_err "This outline proposal was discarded.")
        | _ ->
            if mode_str = "insert" then (
              let specs =
                match assoc_opt "blocks" args with
                | Some (`List xs) -> List.filter_map parse_block_spec xs
                | _ -> []
              in
              if specs = [] then cb (tool_err "No blocks to insert.")
              else
                let parent_bid_opt =
                  match get_str_opt args "parent_block_id" with
                  | Some s when String.trim s <> "" -> Some (String.trim s)
                  | _ -> None
                in
                let page_spec = String.trim (get_str args "page_id" "") in
                let before_bid = String.trim (get_str args "before_block_id" "") in
                let after_bid = String.trim (get_str args "after_block_id" "") in
                let pos_str =
                  String.lowercase_ascii (String.trim (get_str args "position" "bottom"))
                in
                let target_res =
                  match parent_bid_opt with
                  | Some pbid -> (
                      match Doc.get_block doc pbid with
                      | None -> Error ("Parent block not found: " ^ pbid)
                      | Some _ ->
                          let pid, ptitle, _ = breadcrumb_of_block doc pbid in
                          Ok (doc, Doc.Block_parent pbid, pid, ptitle))
                  | None -> (
                      match ensure_target_page ~now doc page_spec with
                      | Error e -> Error e
                      | Ok (d', p) -> Ok (d', Doc.Page_root p.id, p.id, p.title))
                in
                match target_res with
                | Error e -> cb (tool_err e)
                | Ok (doc0, parent_ref, pid, ptitle) ->
                    let t_mut0 = perf_now_ms () in
                    let (next_doc, root_ids, all_created), dirty =
                      Doc.track_mutations (fun () ->
                          let d_after, rids_rev, all_rev =
                            List.fold_left
                              (fun (d, rids, all_ids) sp ->
                                let d', rid, sub = insert_spec_tree ~now d sp in
                                (d', rid :: rids, List.rev_append sub all_ids))
                              (doc0, [], []) specs
                          in
                          let root_ids = List.rev rids_rev in
                          let all_created = List.rev all_rev in
                          let cur_kids = Ops.get_children d_after parent_ref in
                          let rec drop n xs =
                            if n <= 0 then xs
                            else match xs with [] -> [] | _ :: r -> drop (n - 1) r
                          in
                          let next_kids =
                            if before_bid <> "" then
                              match Ops.list_index_of before_bid cur_kids with
                              | Some idx ->
                                  take_list idx cur_kids @ root_ids @ drop idx cur_kids
                              | None -> root_ids @ cur_kids
                            else if after_bid <> "" then
                              match Ops.list_index_of after_bid cur_kids with
                              | Some idx ->
                                  take_list (idx + 1) cur_kids @ root_ids @ drop (idx + 1) cur_kids
                              | None -> cur_kids @ root_ids
                            else if pos_str = "top" then root_ids @ cur_kids
                            else cur_kids @ root_ids
                          in
                          let d_final =
                            Ops.list_replace_children d_after parent_ref next_kids
                          in
                          let d_final =
                            match parent_ref with
                            | Doc.Block_parent pbid -> (
                                match Doc.get_block d_final pbid with
                                | Some pb when pb.collapsed ->
                                    Ops.put_block d_final
                                      { pb with collapsed = false; updated_at = now }
                                | _ -> d_final)
                            | Doc.Page_root _ -> d_final
                          in
                          (d_final, root_ids, all_created))
                    in
                    tm.mutation_ms <- tm.mutation_ms +. (perf_now_ms () -. t_mut0);
                    commit_tracked ~prev:doc ~next:next_doc ~dirty;
                    let primary_bid =
                      match root_ids with hd :: _ -> hd | [] -> ""
                    in
                    let _, _, crumb =
                      if primary_bid <> "" then
                        breadcrumb_of_block next_doc primary_bid
                      else (pid, ptitle, "")
                    in
                    let summary =
                      if reason <> "" then reason
                      else
                        Printf.sprintf "Added %d proposed block(s) to %s"
                          (List.length all_created) ptitle
                    in
                    let entry =
                      Agent_log.record ctx.agent_log
                        ~tool:"propose_outline_edit"
                        ~action:"Applied proposed outline addition" ~summary
                        ~page_id:pid ~page_title:ptitle ~block_id:primary_bid
                        ~breadcrumb:crumb ~created_block_ids:all_created
                        ~undo_ops:[ Agent_log.Undo_delete_blocks all_created ]
                        ()
                    in
                    let block_url =
                      make_block_url public_origin ~page_id:pid
                        ~block_id:primary_bid
                    in
                    Hashtbl.replace ctx.outline_proposals proposal_id
                      {
                        op_status = "applied";
                        op_edit_id = entry.id;
                        op_block_id = primary_bid;
                        op_page_id = pid;
                        op_block_url = block_url;
                      };
                    let payload =
                      `Assoc
                        ([
                           ("ok", `Bool true);
                           ("status", `String "applied");
                           ("proposal_id", `String proposal_id);
                           ("edit_id", `String entry.id);
                           ("block_id", `String primary_bid);
                           ("page_id", `String pid);
                           ("page_title", `String ptitle);
                           ("created_count", `Int (List.length all_created));
                         ]
                        @ receipt_url_fields ~public_origin ~page_id:pid
                            ~block_id:primary_bid ~root_ids ())
                    in
                    cb
                      (tool_ok_structured ~tm ~content_json:payload
                         ~structured_json:payload ()))
            else
              let target_bid = String.trim (get_str args "target_block_id" "") in
              let children_truncated =
                Option.value (get_bool_opt args "children_truncated") ~default:false
              in
              let before_bid = String.trim (get_str args "before_block_id" "") in
              let after_bid = String.trim (get_str args "after_block_id" "") in
              let edited_opt =
                match assoc_opt "edited_block" args with
                | Some eb -> parse_edited_node_spec eb
                | None -> None
              in
              match (Doc.get_block doc target_bid, edited_opt) with
              | None, _ -> cb (tool_err ("Target block not found: " ^ target_bid))
              | _, None -> cb (tool_err "Missing edited_block payload.")
              | Some orig_blk, Some { en_content = new_root_content; en_children = new_children_specs; _ } ->
                  let orig_descendants = Hashtbl.create 32 in
                  let rec collect_desc bid =
                    match Doc.get_block doc bid with
                    | None -> ()
                    | Some b ->
                        List.iter
                          (fun cid ->
                            Hashtbl.replace orig_descendants cid ();
                            collect_desc cid)
                          b.children
                  in
                  collect_desc target_bid;
                  let used_ids = Hashtbl.create 32 in
                  let created_ids = ref [] in
                  let undo_ops = ref [] in
                  let t_mut0 = perf_now_ms () in
                  let next_doc, dirty =
                    Doc.track_mutations (fun () ->
                        let rec reconcile_children d specs =
                          List.fold_left
                            (fun (acc_d, ids_rev) { en_id = bid_opt; en_content = c_txt; en_children = sub_specs } ->
                              let acc_d1, sub_ids =
                                reconcile_children acc_d sub_specs
                              in
                              match bid_opt with
                              | Some eid
                                when Hashtbl.mem orig_descendants eid
                                     && not (Hashtbl.mem used_ids eid) -> (
                                  Hashtbl.replace used_ids eid ();
                                  match Doc.get_block acc_d1 eid with
                                  | Some ob ->
                                      if ob.content <> c_txt then
                                        undo_ops :=
                                          Agent_log.Undo_restore_block
                                            {
                                              block_id = eid;
                                              content = ob.content;
                                              archived = ob.archived;
                                              snoozed_until = ob.snoozed_until;
                                              after_content = Some c_txt;
                                              after_archived = None;
                                            }
                                          :: !undo_ops;
                                      let d_u =
                                        if ob.content <> c_txt then
                                          Ops.update_block_content ~now acc_d1
                                            eid c_txt
                                        else acc_d1
                                      in
                                      let d_c =
                                        match Doc.get_block d_u eid with
                                        | Some ob2 when ob2.children <> sub_ids ->
                                            Ops.put_block d_u
                                              { ob2 with children = sub_ids; updated_at = now }
                                        | _ -> d_u
                                      in
                                      (d_c, eid :: ids_rev)
                                  | None ->
                                      let nb =
                                        Ops.make_block ~now ~children:sub_ids c_txt
                                      in
                                      created_ids := nb.id :: !created_ids;
                                      (Ops.put_block acc_d1 nb, nb.id :: ids_rev))
                              | _ ->
                                  let nb =
                                    Ops.make_block ~now ~children:sub_ids c_txt
                                  in
                                  created_ids := nb.id :: !created_ids;
                                  (Ops.put_block acc_d1 nb, nb.id :: ids_rev))
                            (d, []) specs
                          |> fun (d_out, ids_rev) -> (d_out, List.rev ids_rev)
                        in
                        if orig_blk.content <> new_root_content then
                          undo_ops :=
                            Agent_log.Undo_restore_block
                              {
                                block_id = target_bid;
                                content = orig_blk.content;
                                archived = orig_blk.archived;
                                snoozed_until = orig_blk.snoozed_until;
                                after_content = Some new_root_content;
                                after_archived = None;
                              }
                            :: !undo_ops;
                        let d1 =
                          if orig_blk.content <> new_root_content then
                            Ops.update_block_content ~now doc target_bid
                              new_root_content
                          else doc
                        in
                        let d2 =
                          if children_truncated then d1
                          else
                            let d_rec, new_child_ids =
                              reconcile_children d1 new_children_specs
                            in
                            let archived_kids =
                              List.filter
                                (fun cid ->
                                  match Doc.get_block doc cid with
                                  | Some cb -> cb.archived
                                  | None -> false)
                                orig_blk.children
                            in
                            let final_kids = new_child_ids @ archived_kids in
                            let d_put =
                              match Doc.get_block d_rec target_bid with
                              | Some tb when tb.children <> final_kids ->
                                  Ops.put_block d_rec
                                    { tb with children = final_kids; updated_at = now }
                              | _ -> d_rec
                            in
                            let to_delete =
                              Hashtbl.fold
                                (fun cid () acc ->
                                  if Hashtbl.mem used_ids cid then acc
                                  else
                                    match Doc.get_block doc cid with
                                    | Some cb when not cb.archived -> cid :: acc
                                    | _ -> acc)
                                orig_descendants []
                            in
                            if to_delete <> [] then
                              Ops.remove_blocks d_put to_delete
                            else d_put
                        in
                        let d3 =
                          if before_bid = "" && after_bid = "" then d2
                          else
                            match Doc.find_parent d2 target_bid with
                            | None -> d2
                            | Some pref ->
                                let cur_kids = Ops.get_children d2 pref in
                                let without_self =
                                  Ops.list_remove target_bid cur_kids
                                in
                                let target_idx_opt =
                                  if before_bid <> "" then
                                    Ops.list_index_of before_bid without_self
                                  else
                                    match Ops.list_index_of after_bid without_self with
                                    | Some i -> Some (i + 1)
                                    | None -> None
                                in
                                match target_idx_opt with
                                | None -> d2
                                | Some idx ->
                                    let reordered =
                                      Ops.list_insert_at idx target_bid
                                        without_self
                                    in
                                    if reordered = cur_kids then d2
                                    else (
                                      (match capture_position_undo doc target_bid with
                                      | Some uo -> undo_ops := uo :: !undo_ops
                                      | None -> ());
                                      Ops.list_replace_children d2 pref reordered)
                        in
                        d3)
                  in
                  tm.mutation_ms <- tm.mutation_ms +. (perf_now_ms () -. t_mut0);
                  commit_tracked ~prev:doc ~next:next_doc ~dirty;
                  let pid, ptitle, crumb =
                    breadcrumb_of_block next_doc target_bid
                  in
                  let final_undo =
                    (if !created_ids <> [] then
                       [ Agent_log.Undo_delete_blocks (List.rev !created_ids) ]
                     else [])
                    @ List.rev !undo_ops
                  in
                  let summary =
                    if reason <> "" then reason
                    else Printf.sprintf "Updated block on %s" ptitle
                  in
                  let entry =
                    Agent_log.record ctx.agent_log ~tool:"propose_outline_edit"
                      ~action:"Applied proposed outline edit" ~summary
                      ~page_id:pid ~page_title:ptitle ~block_id:target_bid
                      ~breadcrumb:crumb ~before_content:orig_blk.content
                      ~after_content:new_root_content
                      ~created_block_ids:(List.rev !created_ids)
                      ~undo_ops:final_undo ()
                  in
                  let block_url =
                    make_block_url public_origin ~page_id:pid
                      ~block_id:target_bid
                  in
                  Hashtbl.replace ctx.outline_proposals proposal_id
                    {
                      op_status = "applied";
                      op_edit_id = entry.id;
                      op_block_id = target_bid;
                      op_page_id = pid;
                      op_block_url = block_url;
                    };
                  let payload =
                    `Assoc
                      ([
                         ("ok", `Bool true);
                         ("status", `String "applied");
                         ("proposal_id", `String proposal_id);
                         ("edit_id", `String entry.id);
                         ("block_id", `String target_bid);
                         ("page_id", `String pid);
                         ("page_title", `String ptitle);
                       ]
                      @ receipt_url_fields ~public_origin ~page_id:pid
                          ~block_id:target_bid ())
                  in
                  cb
                    (tool_ok_structured ~tm ~content_json:payload
                       ~structured_json:payload ()))
  | "app_revert_outline_proposal" -> (
      let proposal_id = String.trim (get_str args "proposal_id" "") in
      let token = get_str args "ui_token" "" in
      let edit_id = String.trim (get_str args "edit_id" "") in
      if proposal_id = "" || edit_id = "" then
        cb (tool_err "Missing proposal_id or edit_id.")
      else if
        not
          (verify_outline_proposal_ui_token ~secret:ctx.ui_secret ~proposal_id
             ~token)
      then cb (tool_err "Invalid or missing UI token for reverting proposal.")
      else
        match !revert_edit_hook ctx edit_id with
        | Ok msg ->
            (match Hashtbl.find_opt ctx.outline_proposals proposal_id with
            | Some st ->
                Hashtbl.replace ctx.outline_proposals proposal_id
                  { st with op_status = "reverted" }
            | None -> ());
            let payload =
              `Assoc
                [
                  ("ok", `Bool true);
                  ("status", `String "reverted");
                  ("proposal_id", `String proposal_id);
                  ("message", `String msg);
                ]
            in
            cb
              (tool_ok_structured ~tm ~content_json:payload
                 ~structured_json:payload ())
        | Error (`Msg err) -> cb (tool_err err)
        | Error (`Conflict _) ->
            cb (tool_err "Block was modified since applying; revert manually in Recent AI Edits."))
  | "app_discard_outline_proposal" -> (
      let proposal_id = String.trim (get_str args "proposal_id" "") in
      let token = get_str args "ui_token" "" in
      if proposal_id = "" then cb (tool_err "Missing proposal_id.")
      else if
        not
          (verify_outline_proposal_ui_token ~secret:ctx.ui_secret ~proposal_id
             ~token)
      then cb (tool_err "Invalid or missing UI token for discarding proposal.")
      else (
        Hashtbl.replace ctx.outline_proposals proposal_id
          {
            op_status = "discarded";
            op_edit_id = "";
            op_block_id = "";
            op_page_id = "";
            op_block_url = `Null;
          };
        let payload =
          `Assoc
            [
              ("ok", `Bool true);
              ("status", `String "discarded");
              ("proposal_id", `String proposal_id);
            ]
        in
        cb
          (tool_ok_structured ~tm ~content_json:payload
             ~structured_json:payload ())))
  | other -> (
      match
        List.find_opt (fun (dt : dynamic_tool) -> dt.dt_name = other) ctx.dynamic_tools
      with
      | Some dt -> dt.dt_handler args cb
      | None -> cb (tool_err ("Unknown tool: " ^ other)))

(* ---------- Revert an agent edit (used by UI /api/agent-edits/revert) ---------- *)

let rescue_and_delete_blocks ~now (doc : Doc.t) ~(created_set : Doc.StringSet.t)
    (ids : Doc.block_id list) : Doc.t * int =
  let rescued = ref 0 in
  (* Before deleting any agent-created container, reparent any children NOT in
     created_set (e.g. human-added blocks) to the container's parent so human
     work is never lost! *)
  let d_rescued =
    List.fold_left
      (fun acc_doc bid ->
        match Doc.get_block acc_doc bid with
        | None -> acc_doc
        | Some blk ->
            let external_kids =
              List.filter
                (fun cid ->
                  (not (Doc.StringSet.mem cid created_set))
                  && Option.is_some (Doc.get_block acc_doc cid))
                blk.children
            in
            if external_kids = [] then acc_doc
            else
              match Doc.find_parent acc_doc bid with
              | None -> acc_doc
              | Some parent_ref ->
                  let p_kids = Ops.get_children acc_doc parent_ref in
                  let idx =
                    Option.value (Ops.list_index_of bid p_kids)
                      ~default:(List.length p_kids)
                  in
                  (* Detach external_kids from container, insert into parent right after container *)
                  let remaining =
                    List.filter
                      (fun cid -> not (List.mem cid external_kids))
                      blk.children
                  in
                  let d1 = Ops.put_block acc_doc { blk with children = remaining } in
                  let p_kids' =
                    let rec insert_at i acc = function
                      | [] -> List.rev acc @ external_kids
                      | x :: xs when i <= 0 ->
                          List.rev acc @ external_kids @ (x :: xs)
                      | x :: xs -> insert_at (i - 1) (x :: acc) xs
                    in
                    insert_at (idx + 1) [] p_kids
                  in
                  rescued := !rescued + List.length external_kids;
                  Ops.list_replace_children d1 parent_ref p_kids')
      doc ids
  in
  (Ops.delete_blocks ~now d_rescued ids, !rescued)

let apply_undo_op ~now ~(created_set : Doc.StringSet.t) (doc : Doc.t)
    (op : Agent_log.undo_op) : Doc.t * int =
  match op with
  | Agent_log.Undo_delete_blocks ids ->
      rescue_and_delete_blocks ~now doc ~created_set ids
  | Agent_log.Undo_restore_block
      { block_id; content; archived; snoozed_until; _ } -> (
      match Doc.get_block doc block_id with
      | None -> (doc, 0)
      | Some cur ->
          let d1 =
            if cur.content <> content then
              Ops.update_block_content ~now doc block_id content
            else doc
          in
          let d2 =
            if cur.archived <> archived then
              Ops.set_archived ~now ~archived d1 [ block_id ]
            else d1
          in
          let d3 =
            if cur.snoozed_until <> snoozed_until then
              Ops.set_snoozed ~now ~until:snoozed_until d2 [ block_id ]
            else d2
          in
          (d3, 0))
  | Agent_log.Undo_restore_position { block_id; parent_kind; parent_id; index }
    -> (
      match Doc.get_block doc block_id with
      | None -> (doc, 0)
      | Some _ ->
          let dest_parent_opt =
            if parent_kind = "page" then
              if Option.is_some (Doc.get_page doc parent_id) then
                Some (Doc.Page_root parent_id)
              else None
            else if
              Option.is_some (Doc.get_block doc parent_id)
              && parent_id <> block_id
              && not (is_ancestor_block doc ~ancestor:block_id ~descendant:parent_id)
            then Some (Doc.Block_parent parent_id)
            else None
          in
          match dest_parent_opt with
          | None -> (doc, 0)
          | Some dest_parent ->
              let d1 =
                match Doc.find_parent doc block_id with
                | None -> doc
                | Some cur_parent ->
                    let cur_kids = Ops.get_children doc cur_parent in
                    Ops.list_replace_children doc cur_parent
                      (Ops.list_remove block_id cur_kids)
              in
              let dest_kids =
                Ops.list_remove block_id (Ops.get_children d1 dest_parent)
              in
              let clamped = max 0 (min index (List.length dest_kids)) in
              ( Ops.list_replace_children d1 dest_parent
                  (Ops.list_insert_at clamped block_id dest_kids),
                0 ))

let synthesize_undo_ops (e : Agent_log.entry) : Agent_log.undo_op list =
  if e.undo_ops <> [] then e.undo_ops
  else if
    (e.tool = "create_blocks" || e.tool = "import_markdown")
    && e.created_block_ids <> []
  then [ Agent_log.Undo_delete_blocks e.created_block_ids ]
  else if
    e.tool = "update_block"
    || (e.tool = "archive_block" && e.after_archived = Some true)
  then
    match (e.before_content, e.before_archived) with
    | None, None -> []
    | bc, ba ->
        [
          Agent_log.Undo_restore_block
            {
              block_id = e.block_id;
              content = Option.value bc ~default:(Option.value e.after_content ~default:"");
              archived = Option.value ba ~default:false;
              snoozed_until = None;
              after_content = e.after_content;
              after_archived = e.after_archived;
            };
        ]
  else []

let revert_edit ?(force = false) (ctx : ctx) (edit_id : string) :
    (string, [ `Conflict of Yojson.Safe.t | `Msg of string ]) result =
  match Agent_log.find ctx.agent_log edit_id with
  | None -> Error (`Msg ("Edit not found: " ^ edit_id))
  | Some e when e.reverted -> Error (`Msg "Edit was already reverted")
  | Some e -> (
      let ops = synthesize_undo_ops e in
      if ops = [] then
        Error
          (`Msg
            "This edit type cannot be auto-reverted in place (use git backup history in ~/cocyrus-data if needed)")
      else
        let now = now_ms () in
        let doc = ctx.get_doc () in
        let rev_ops = List.rev ops in
        let created_set =
          List.fold_left
            (fun acc op ->
              match op with
              | Agent_log.Undo_delete_blocks ids ->
                  List.fold_left (fun s id -> Doc.StringSet.add id s) acc ids
              | _ -> acc)
            Doc.StringSet.empty rev_ops
        in
        (* Pre-flight conflict detection: never silently overwrite later human
           edits or silently delete human-added children inside created containers! *)
        let conflicts = ref [] in
        if not force then (
          (* 1. Check blocks modified by the agent for later human edits *)
          let checked_blocks = Hashtbl.create 16 in
          List.iter
            (function
              | Agent_log.Undo_restore_block
                  { block_id; content; after_content; after_archived; _ }
                when not (Hashtbl.mem checked_blocks block_id) -> (
                  Hashtbl.replace checked_blocks block_id ();
                  match Doc.get_block doc block_id with
                  | None -> ()
                  | Some cur ->
                      let content_changed =
                        match after_content with
                        | Some ac -> cur.content <> ac
                        | None -> false
                      in
                      let arch_changed =
                        match after_archived with
                        | Some aa -> cur.archived <> aa
                        | None -> false
                      in
                      if content_changed || arch_changed then
                        conflicts :=
                          `Assoc
                            [
                              ("kind", `String "modified_after_edit");
                              ("block_id", `String block_id);
                              ( "agent_after_content",
                                match after_content with
                                | Some s -> `String s
                                | None -> `Null );
                              ("current_content", `String cur.content);
                              ("revert_target_content", `String content);
                            ]
                          :: !conflicts)
              | _ -> ())
            rev_ops;
          (* 2. Simulate Undo_restore_position first so moved tasks leave created
                containers, then check if any human-added children remain inside! *)
          let sim_after_moves =
            List.fold_left
              (fun acc op ->
                match op with
                | Agent_log.Undo_restore_position _ ->
                    fst (apply_undo_op ~now ~created_set acc op)
                | _ -> acc)
              doc rev_ops
          in
          Doc.StringSet.iter
            (fun cid ->
              match Doc.get_block sim_after_moves cid with
              | None -> ()
              | Some blk ->
                  let external_kids =
                    List.filter
                      (fun kid ->
                        (not (Doc.StringSet.mem kid created_set))
                        && Option.is_some (Doc.get_block sim_after_moves kid))
                      blk.children
                  in
                  if external_kids <> [] then
                    conflicts :=
                      `Assoc
                        [
                          ("kind", `String "untracked_children");
                          ("container_block_id", `String cid);
                          ("container_content", `String blk.content);
                          ("child_count", `Int (List.length external_kids));
                          ( "child_block_ids",
                            `List (List.map (fun s -> `String s) external_kids) );
                        ]
                      :: !conflicts)
            created_set);
        if !conflicts <> [] && not force then
          let conflict_list = List.rev !conflicts in
          Error
            (`Conflict
              (`Assoc
                [
                  ("ok", `Bool false);
                  ("error", `String "revert_conflict");
                  ( "message",
                    `String
                      "Revert paused to preserve later edits or human-added children. Review conflicts or retry with force=true (which rescues human-added children to the parent before removing created containers)."
                  );
                  ("edit_id", `String edit_id);
                  ("conflicts", `List conflict_list);
                ]))
        else
          let (next_doc, total_rescued), dirty =
            Doc.track_mutations (fun () ->
                List.fold_left
                  (fun (acc_doc, rescued_n) op ->
                    let d', r = apply_undo_op ~now ~created_set acc_doc op in
                    (d', rescued_n + r))
                  (doc, 0) rev_ops)
          in
          ctx.commit_doc ~dirty ~prev:doc ~next:next_doc ();
          Agent_log.mark_reverted ctx.agent_log edit_id;
          if total_rescued > 0 then
            Ok
              (Printf.sprintf
                 "Reverted AI edit (rescued %d human-added child block(s) to parent)"
                 total_rescued)
          else Ok "Reverted AI edit")

let () = revert_edit_hook := fun ctx edit_id -> revert_edit ~force:false ctx edit_id

(* ---------- Dynamic tools, sessions, & SSE notifications/tools/list_changed ---------- *)

let tools_list_json_for (ctx : ctx) : Yojson.Safe.t =
  match (tools_list_json, ctx.dynamic_tools) with
  | `List base, [] -> `List base
  | `List base, extras ->
      `List (base @ List.map (fun (dt : dynamic_tool) -> dt.dt_def) extras)
  | other, _ -> other

let compute_tools_fingerprint (ctx : ctx) : string =
  let open Js_of_ocaml in
  let serialized = Yojson.Safe.to_string (tools_list_json_for ctx) in
  let h =
    Js.Unsafe.meth_call (crypto_mod ()) "createHash"
      [| Js.Unsafe.inject (Js.string "sha256") |]
  in
  ignore (Js.Unsafe.meth_call h "update" [| Js.Unsafe.inject (Js.string serialized) |]);
  let full_hex =
    Js.to_string
      (Js.Unsafe.meth_call h "digest" [| Js.Unsafe.inject (Js.string "hex") |])
  in
  if String.length full_hex >= 16 then String.sub full_hex 0 16 else full_hex

let init_tools_fingerprint (ctx : ctx) : unit =
  let cur_fp = compute_tools_fingerprint ctx in
  let prev_opt =
    match read_file_utf8 ctx.tools_fp_path with
    | Some s ->
        let t = String.trim s in
        if t <> "" && t <> cur_fp then Some t else None
    | None -> None
  in
  ctx.tools_fingerprint <- cur_fp;
  ctx.prev_boot_tools_fingerprint <- prev_opt;
  if ctx.tools_fp_path <> "" then (
    try write_file_atomic_utf8 ctx.tools_fp_path (cur_fp ^ "\n")
    with _ -> ())

let close_sse_stream (ctx : ctx) (s : sse_stream) : unit =
  if not s.sse_closed then (
    s.sse_closed <- true;
    (match s.sse_keepalive with
    | Some tid ->
        clear_timeout tid;
        s.sse_keepalive <- None
    | None -> ());
    Hashtbl.remove ctx.sse_streams s.sse_id;
    (try s.sse_close () with _ -> ()))

let close_all_streams (ctx : ctx) : unit =
  let all =
    Hashtbl.fold (fun _ s acc -> s :: acc) ctx.sse_streams []
  in
  List.iter (close_sse_stream ctx) all

let format_tools_list_changed_sse (ctx : ctx) : string =
  ctx.sse_event_seq <- ctx.sse_event_seq + 1;
  let ev_id = Printf.sprintf "%s:%d" ctx.tools_fingerprint ctx.sse_event_seq in
  let payload =
    Yojson.Safe.to_string
      (`Assoc
        [
          ("jsonrpc", `String "2.0");
          ("method", `String "notifications/tools/list_changed");
        ])
  in
  Printf.sprintf "id: %s\nevent: message\ndata: %s\n\n" ev_id payload

let emit_tools_list_changed ?(target_session_id : string option) (ctx : ctx) : int =
  let frame = format_tools_list_changed_sse ctx in
  let streams =
    Hashtbl.fold (fun _ s acc -> s :: acc) ctx.sse_streams []
  in
  let notified = ref 0 in
  List.iter
    (fun s ->
      let matches =
        match target_session_id with
        | None -> true
        | Some sid -> s.sse_session_id = Some sid
      in
      if matches && not s.sse_closed then
        if s.sse_write frame then (
          incr notified;
          match s.sse_session_id with
          | Some sid -> (
              match Hashtbl.find_opt ctx.sessions sid with
              | Some sess -> sess.sess_tools_fp <- ctx.tools_fingerprint
              | None -> ())
          | None -> ())
        else close_sse_stream ctx s)
    streams;
  !notified

let sync_tools_list_changed (ctx : ctx) : bool * int =
  let next_fp = compute_tools_fingerprint ctx in
  if next_fp = ctx.tools_fingerprint then (false, 0)
  else (
    ctx.tools_fingerprint <- next_fp;
    if ctx.tools_fp_path <> "" then (
      try write_file_atomic_utf8 ctx.tools_fp_path (next_fp ^ "\n")
      with _ -> ());
    let n = emit_tools_list_changed ctx in
    (true, n))

let register_dynamic_tool (ctx : ctx) (dt : dynamic_tool) : int =
  let without =
    List.filter (fun (x : dynamic_tool) -> x.dt_name <> dt.dt_name) ctx.dynamic_tools
  in
  ctx.dynamic_tools <- without @ [ dt ];
  snd (sync_tools_list_changed ctx)

let unregister_dynamic_tool (ctx : ctx) (name : string) : int =
  ctx.dynamic_tools <-
    List.filter (fun (x : dynamic_tool) -> x.dt_name <> name) ctx.dynamic_tools;
  snd (sync_tools_list_changed ctx)

let create_session (ctx : ctx) : string =
  let open Js_of_ocaml in
  let buf =
    Js.Unsafe.meth_call (crypto_mod ()) "randomBytes" [| Js.Unsafe.inject 16 |]
  in
  let hex =
    Js.to_string
      (Js.Unsafe.meth_call buf "toString" [| Js.Unsafe.inject (Js.string "hex") |])
  in
  let sid = "mcps_" ^ hex in
  if ctx.tools_fingerprint = "" then ctx.tools_fingerprint <- compute_tools_fingerprint ctx;
  Hashtbl.replace ctx.sessions sid
    {
      sess_id = sid;
      sess_tools_fp = ctx.tools_fingerprint;
      sess_last_seen_ms = now_ms ();
    };
  sid

let touch_session_tools_listed (ctx : ctx) (sid_opt : string option) : unit =
  match sid_opt with
  | None -> ()
  | Some sid when String.trim sid = "" -> ()
  | Some sid ->
      if ctx.tools_fingerprint = "" then
        ctx.tools_fingerprint <- compute_tools_fingerprint ctx;
      Hashtbl.replace ctx.sessions sid
        {
          sess_id = sid;
          sess_tools_fp = ctx.tools_fingerprint;
          sess_last_seen_ms = now_ms ();
        }

let handle_http_get_sse (ctx : ctx) ~(accept : string)
    ?(session_id : string option) ?(last_event_id : string option)
    ~(extra_headers : (string * string) list) (req : Js_of_ocaml.Js.Unsafe.any)
    (res : Js_of_ocaml.Js.Unsafe.any) : unit =
  let open Js_of_ocaml in
  let low_accept = String.lowercase_ascii accept in
  let accepts_sse =
    Doc.contains_ci ~needle:"text/event-stream" low_accept
  in
  if not accepts_sse then (
    let body =
      {|{"jsonrpc":"2.0","error":{"code":-32000,"message":"Not Acceptable: Accept header must include text/event-stream for GET /mcp"}}|}
    in
    let hdrs =
      ("Content-Type", "application/json; charset=utf-8") :: extra_headers
    in
    let h_obj = Js.Unsafe.obj [||] in
    List.iter (fun (k, v) -> Js.Unsafe.set h_obj (Js.string k) (Js.string v)) hdrs;
    ignore (Js.Unsafe.meth_call res "writeHead" [| Js.Unsafe.inject 406; h_obj |]);
    ignore (Js.Unsafe.meth_call res "end" [| Js.Unsafe.inject (Js.string body) |]))
  else (
    if ctx.tools_fingerprint = "" then
      ctx.tools_fingerprint <- compute_tools_fingerprint ctx;
    let sid_opt =
      match session_id with
      | Some s when String.trim s <> "" -> Some (String.trim s)
      | _ -> None
    in
    let hdrs =
      [
        ("Content-Type", "text/event-stream; charset=utf-8");
        ("Cache-Control", "no-cache, no-transform");
        ("Connection", "keep-alive");
        ("X-Accel-Buffering", "no");
      ]
      @ (match sid_opt with Some sid -> [ ("Mcp-Session-Id", sid) ] | None -> [])
      @ extra_headers
    in
    let h_obj = Js.Unsafe.obj [||] in
    List.iter (fun (k, v) -> Js.Unsafe.set h_obj (Js.string k) (Js.string v)) hdrs;
    ignore (Js.Unsafe.meth_call res "writeHead" [| Js.Unsafe.inject 200; h_obj |]);
    let write_chunk (s : string) : bool =
      try
        let destroyed =
          try Js.to_bool (Js.Unsafe.get res (Js.string "writableEnded"))
          with _ -> false
        in
        if destroyed then false
        else (
          ignore (Js.Unsafe.meth_call res "write" [| Js.Unsafe.inject (Js.string s) |]);
          true)
      with _ -> false
    in
    let close_res () =
      try ignore (Js.Unsafe.meth_call res "end" [||]) with _ -> ()
    in
    let stream_id = Id.fresh ~prefix:"sse" () in
    let stream : sse_stream =
      {
        sse_id = stream_id;
        sse_session_id = sid_opt;
        sse_write = write_chunk;
        sse_close = close_res;
        sse_keepalive = None;
        sse_closed = false;
      }
    in
    Hashtbl.replace ctx.sse_streams stream_id stream;
    let on_close = Js.wrap_callback (fun () -> close_sse_stream ctx stream) in
    ignore
      (Js.Unsafe.meth_call req "on"
         [| Js.Unsafe.inject (Js.string "close"); Js.Unsafe.inject on_close |]);
    ignore
      (Js.Unsafe.meth_call res "on"
         [| Js.Unsafe.inject (Js.string "close"); Js.Unsafe.inject on_close |]);
    (* Initial SSE priming comment + reconnect retry interval *)
    if not (write_chunk "retry: 5000\n: connected\n\n") then
      close_sse_stream ctx stream
    else (
      (* Emit immediate catch-up notifications/tools/list_changed if the
         reconnecting client had a stale Last-Event-ID or stale session toolset *)
      let stale_last_event =
        match last_event_id with
        | Some raw when String.trim raw <> "" -> (
            let s = String.trim raw in
            match String.index_opt s ':' with
            | Some idx when idx > 0 ->
                let fp = String.sub s 0 idx in
                fp <> ctx.tools_fingerprint
            | _ -> false)
        | _ -> false
      in
      let stale_session =
        match sid_opt with
        | Some sid -> (
            match Hashtbl.find_opt ctx.sessions sid with
            | Some sess -> sess.sess_tools_fp <> ctx.tools_fingerprint
            | None -> Option.is_some ctx.prev_boot_tools_fingerprint)
        | None -> false
      in
      if stale_last_event || stale_session then (
        let frame = format_tools_list_changed_sse ctx in
        if not (write_chunk frame) then close_sse_stream ctx stream
        else touch_session_tools_listed ctx sid_opt);
      (* Periodic keepalive comment every 25s so reverse proxies (nginx 60s default)
         never drop idle SSE streams *)
      let rec schedule_ping () =
        if not stream.sse_closed then
          stream.sse_keepalive <-
            Some
              (set_timeout 25_000 (fun () ->
                   if not stream.sse_closed then
                     if write_chunk ": keepalive\n\n" then schedule_ping ()
                     else close_sse_stream ctx stream))
      in
      schedule_ping ()))

let handle_http_delete_session (ctx : ctx) ?(session_id : string option) () :
    int * Yojson.Safe.t =
  match session_id with
  | Some sid when String.trim sid <> "" ->
      let sid = String.trim sid in
      let matching =
        Hashtbl.fold
          (fun _ s acc -> if s.sse_session_id = Some sid then s :: acc else acc)
          ctx.sse_streams []
      in
      List.iter (close_sse_stream ctx) matching;
      Hashtbl.remove ctx.sessions sid;
      (200, `Assoc [ ("ok", `Bool true); ("closed", `Bool true) ])
  | _ -> (200, `Assoc [ ("ok", `Bool true); ("closed", `Bool false) ])

(* ---------- JSON-RPC 2.0 MCP message handler ---------- *)

let rpc_result id result =
  `Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ]

let rpc_error id code message =
  `Assoc
    [
      ("jsonrpc", `String "2.0");
      ("id", id);
      ("error", `Assoc [ ("code", `Int code); ("message", `String message) ]);
    ]

let handle_rpc_message ?(tm = make_timing ()) ?public_origin
    ?(caller_id = "anonymous") ?(session_id : string option)
    ?(on_session_created : (string -> unit) option) (ctx : ctx)
    (msg : Yojson.Safe.t) (cb : Yojson.Safe.t option -> unit) : unit =
  let id_opt = assoc_opt "id" msg in
  let method_ = get_str msg "method" "" in
  tm.rpc_method <- method_;
  let params = Option.value (assoc_opt "params" msg) ~default:(`Assoc []) in
  (match assoc_opt "_meta" params with
  | Some meta ->
      (match get_str_opt meta "trace_id" with
      | Some tid when String.trim tid <> "" -> tm.trace_id <- String.trim tid
      | _ -> ());
      (match get_bool_opt meta "include_timing" with
      | Some b -> tm.include_timing <- b
      | None -> ())
  | None -> ());
  (* Notifications have no "id" — acknowledge with 202 Accepted (None) *)
  match id_opt with
  | None -> cb None
  | Some id -> (
      match method_ with
      | "initialize" ->
          let client_ver = get_str params "protocolVersion" protocol_version in
          let negotiated =
            if
              client_ver = "2024-11-05" || client_ver = "2025-03-26"
              || client_ver = "2025-06-18" || client_ver = "2025-11-25"
            then client_ver
            else protocol_version
          in
          let sid = create_session ctx in
          (match on_session_created with Some f -> f sid | None -> ());
          cb
            (Some
               (rpc_result id
                  (`Assoc
                    [
                      ("protocolVersion", `String negotiated);
                      ( "capabilities",
                        `Assoc
                          [
                            ("tools", `Assoc [ ("listChanged", `Bool true) ]);
                            ( "resources",
                              `Assoc
                                [
                                  ("subscribe", `Bool false);
                                  ("listChanged", `Bool false);
                                ] );
                          ] );
                      ( "serverInfo",
                        `Assoc
                          [
                            ("name", `String server_name);
                            ("version", `String server_version);
                          ] );
                      ("instructions", `String server_instructions);
                    ])))
      | "ping" -> cb (Some (rpc_result id (`Assoc [])))
      | "tools/list" ->
          touch_session_tools_listed ctx session_id;
          cb (Some (rpc_result id (`Assoc [ ("tools", tools_list_json_for ctx) ])))
      | "tools/call" ->
          let tool_name = get_str params "name" "" in
          let tool_args =
            Option.value (assoc_opt "arguments" params) ~default:(`Assoc [])
          in
          call_tool ~tm ?public_origin ~caller_id ctx ~name:tool_name
            ~args:tool_args (fun res -> cb (Some (rpc_result id res)))
      | "resources/list" ->
          cb
            (Some
               (rpc_result id
                  (`Assoc
                    [
                      ( "resources",
                        `List
                          [
                            `Assoc
                              [
                                ("uri", `String "cocyrus://guide");
                                ("name", `String "Cocyrus Workspace Guide");
                                ( "description",
                                  `String
                                    "Live guide explaining cocyrus conventions, query syntax, and your current Long-Term Todos H1/H2 category tree."
                                );
                                ("mimeType", `String "text/markdown");
                              ];
                            `Assoc
                              [
                                ("uri", `String email_draft_app_uri);
                                ("name", `String "Email Draft Composer");
                                ( "description",
                                  `String
                                    "Interactive inline email draft editor with wired Save, Discard, and Send actions."
                                );
                                ("mimeType", `String email_draft_app_mime);
                                ("_meta", email_draft_app_resource_meta);
                              ];
                            `Assoc
                              [
                                ("uri", `String outline_proposal_app_uri);
                                ("name", `String "Cocyrus Outline Proposal");
                                ( "description",
                                  `String
                                    "Interactive inline Cocyrus outliner preview for proposed additions and edits with wired Apply, Undo, and Discard actions."
                                );
                                ("mimeType", `String outline_proposal_app_mime);
                                ("_meta", email_draft_app_resource_meta);
                              ];
                          ] );
                    ])))
      | "resources/read" -> (
          let uri = get_str params "uri" "" in
          if uri = "cocyrus://guide" then
            let t_doc0 = perf_now_ms () in
            let doc = ctx.get_doc () in
            tm.doc_ms <- tm.doc_ms +. (perf_now_ms () -. t_doc0);
            let txt = build_live_guide ~now:(now_ms ()) doc in
            cb
              (Some
                 (rpc_result id
                    (`Assoc
                      [
                        ( "contents",
                          `List
                            [
                              `Assoc
                                [
                                  ("uri", `String "cocyrus://guide");
                                  ("mimeType", `String "text/markdown");
                                  ("text", `String txt);
                                ];
                            ] );
                      ])))
          else if uri = email_draft_app_uri then
            match ctx.read_email_draft_app_html () with
            | Some html when String.trim html <> "" ->
                cb
                  (Some
                     (rpc_result id
                        (`Assoc
                          [
                            ( "contents",
                              `List
                                [
                                  `Assoc
                                    [
                                      ("uri", `String email_draft_app_uri);
                                      ("mimeType", `String email_draft_app_mime);
                                      ("text", `String html);
                                      ("_meta", email_draft_app_resource_meta);
                                    ];
                                ] );
                          ])))
            | _ ->
                cb
                  (Some
                     (rpc_error id (-32603)
                        "Email draft MCP App bundle (mcp_email_draft.html) not found. Run `make build`."
                     ))
          else if uri = outline_proposal_app_uri then
            match ctx.read_outline_proposal_app_html () with
            | Some html when String.trim html <> "" ->
                cb
                  (Some
                     (rpc_result id
                        (`Assoc
                          [
                            ( "contents",
                              `List
                                [
                                  `Assoc
                                    [
                                      ("uri", `String outline_proposal_app_uri);
                                      ("mimeType", `String outline_proposal_app_mime);
                                      ("text", `String html);
                                      ("_meta", email_draft_app_resource_meta);
                                    ];
                                ] );
                          ])))
            | _ ->
                cb
                  (Some
                     (rpc_error id (-32603)
                        "Outline proposal MCP App bundle (mcp_outline_proposal.html) not found. Run `make build`."
                     ))
          else cb (Some (rpc_error id (-32602) ("Unknown resource URI: " ^ uri))))
      | "prompts/list" ->
          cb (Some (rpc_result id (`Assoc [ ("prompts", `List []) ])))
      | other ->
          cb (Some (rpc_error id (-32601) ("Method not found: " ^ other))))

let handle_http_post ?trace_id ?public_origin ?(caller_id = "anonymous")
    ?(session_id : string option) (ctx : ctx) (body : string)
    (cb : int * Yojson.Safe.t option * (string * string) list -> unit) : unit =
  let tm = make_timing ?trace_id () in
  let created_sid : string option ref = ref None in
  let on_session_created sid = created_sid := Some sid in
  let finish status resp_opt =
    maybe_log_timing tm status;
    let sid_hdr =
      match !created_sid with
      | Some sid -> [ ("Mcp-Session-Id", sid) ]
      | None -> (
          match session_id with
          | Some sid when String.trim sid <> "" ->
              [ ("Mcp-Session-Id", String.trim sid) ]
          | _ -> [])
    in
    let hdrs =
      [
        ("X-Trace-Id", tm.trace_id);
        ("Server-Timing", server_timing_header tm);
      ]
      @ sid_hdr
    in
    cb (status, resp_opt, hdrs)
  in
  let t_parse0 = perf_now_ms () in
  let parsed =
    try Ok (Yojson.Safe.from_string body)
    with exn -> Error (Printexc.to_string exn)
  in
  tm.parse_ms <- perf_now_ms () -. t_parse0;
  match parsed with
  | Error e ->
      finish 400 (Some (rpc_error `Null (-32700) ("Parse error: " ^ e)))
  | Ok (`List msgs) ->
      (* JSON-RPC batch *)
      let total = List.length msgs in
      if total = 0 then
        finish 400 (Some (rpc_error `Null (-32600) "Empty JSON-RPC batch"))
      else
        let results = Array.make total None in
        let remaining = ref total in
        List.iteri
          (fun i m ->
            handle_rpc_message ~tm ?public_origin ~caller_id ?session_id
              ~on_session_created ctx m (fun resp ->
                results.(i) <- resp;
                decr remaining;
                if !remaining = 0 then
                  let out =
                    Array.to_list results |> List.filter_map (fun x -> x)
                  in
                  if out = [] then finish 202 None
                  else finish 200 (Some (`List out))))
          msgs
  | Ok msg ->
      handle_rpc_message ~tm ?public_origin ~caller_id ?session_id
        ~on_session_created ctx msg (function
        | None -> finish 202 None
        | Some resp -> finish 200 (Some resp))
