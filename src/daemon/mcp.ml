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

type ctx = {
  get_doc : unit -> Doc.t;
  commit_doc : ?dirty:Doc.dirty_set -> prev:Doc.t -> next:Doc.t -> unit -> unit;
  search_index : Search_index.t;
  agent_log : Agent_log.t;
}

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
                  ]
                :: !acc;
              label :: path)
            else path
          in
          if depth < 4 then List.iter (walk (depth + 1) next_path) blk.children
  in
  List.iter (walk 0 []) page.children;
  List.rev !acc

let render_outline_tree ~now (doc : Doc.t) ~(include_archived : bool)
    ~(max_depth : int) ~(max_blocks : int) (root_ids : Doc.block_id list) :
    string * int * bool =
  let buf = Buffer.create 1024 in
  let count = ref 0 in
  let truncated = ref false in
  let rec walk depth bid =
    if !count >= max_blocks then truncated := true
    else
      match Doc.get_block doc bid with
      | None -> ()
      | Some blk ->
          if blk.archived && not include_archived then ()
          else (
            incr count;
            for _ = 1 to depth do
              Buffer.add_string buf "  "
            done;
            Buffer.add_string buf "- [";
            Buffer.add_string buf blk.id;
            Buffer.add_string buf "] ";
            Buffer.add_string buf blk.content;
            let flags = ref [] in
            if blk.archived then flags := "archived" :: !flags;
            if Doc.is_block_snoozed ~now_ms:now blk then
              flags := "snoozed" :: !flags;
            if blk.pomo_done > 0 then
              flags :=
                Printf.sprintf "pomo_done:%d" blk.pomo_done :: !flags;
            if !flags <> [] then (
              Buffer.add_string buf "  {";
              Buffer.add_string buf (String.concat ", " (List.rev !flags));
              Buffer.add_char buf '}');
            Buffer.add_char buf '\n';
            if depth < max_depth then
              List.iter (walk (depth + 1)) blk.children
            else if blk.children <> [] then (
              for _ = 1 to depth + 1 do
                Buffer.add_string buf "  "
              done;
              Buffer.add_string buf
                (Printf.sprintf "... (%d nested child blocks)\n"
                   (List.length blk.children))))
  in
  List.iter (walk 0) root_ids;
  (Buffer.contents buf, !count, !truncated)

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

let tool_def ~name ~description ~properties ?(required = []) () : Yojson.Safe.t =
  `Assoc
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
          "Start here when orienting yourself or deciding where to place a new todo. Returns today's date, the full H1/H2 category hierarchy (with block_ids and open todo counts) of Long-Term Todos, pinned pages, recent daily pages, and search index status."
        ~properties:[] ();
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
            ("limit", prop_int "Max results to return (1-50, default: 15).");
          ]
        ~required:[ "query" ] ();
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
          "Read a page as an indented outline with block_ids. Accepts page_id, exact/unique title, \"today\", \"yesterday\", \"long-term-todos\", or \"YYYY-MM-DD\". Set headings_only=true to quickly inspect H1/H2 sections."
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
            ( "include_archived",
              prop_bool "Include archived blocks (default: false)." );
            ("max_depth", prop_int "Max nesting depth (default: 8).");
            ("max_blocks", prop_int "Max blocks to include (default: 250).");
          ]
        ~required:[ "page" ] ();
      tool_def ~name:"get_block"
        ~description:
          "Read a specific block's full subtree, ancestor breadcrumb path, metadata (timestamps, pomo count, archived/snoozed), and references/backlinks."
        ~properties:
          [
            ("block_id", prop_str "Target block ID.");
            ( "include_archived",
              prop_bool "Include archived child blocks (default: false)." );
            ("max_depth", prop_int "Max child depth (default: 6).");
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
            ( "reason",
              prop_str
                "Short human-readable explanation shown in the user's Recent AI Edits panel."
            );
          ]
        ();
      tool_def ~name:"update_block"
        ~description:
          "Update an existing block's content, task status, tags, Pomodoro minutes, snooze date, or archived state. Prefer structured fields (todo_status, add_tags, remove_tags, archived) to preserve existing links/tags/pomos."
        ~properties:
          [
            ("block_id", prop_str "Target block ID.");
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
            ( "reason",
              prop_str
                "Short human-readable explanation shown in the user's Recent AI Edits panel."
            );
          ]
        ~required:[ "block_id" ] ();
      tool_def ~name:"move_block"
        ~description:
          "Move a block (and its entire subtree) to a new location (inside, before, or after target_block_id — works across pages)."
        ~properties:
          [
            ("source_block_id", prop_str "Block ID to move.");
            ("target_block_id", prop_str "Destination block ID.");
            ( "placement",
              prop_enum [ "inside"; "before"; "after" ]
                "Where relative to target_block_id (default: \"inside\")." );
            ( "reason",
              prop_str
                "Short human-readable explanation shown in the user's Recent AI Edits panel."
            );
          ]
        ~required:[ "source_block_id"; "target_block_id" ] ();
      tool_def ~name:"archive_block"
        ~description:
          "Archive a block (default, non-destructive — moves it into the collapsed Archived drawer). Set permanent=true ONLY if the user explicitly asked to permanently delete it."
        ~properties:
          [
            ("block_id", prop_str "Block ID to archive or delete.");
            ( "permanent",
              prop_bool
                "If true, permanently delete the block and its subtree (default: false — archives instead)."
            );
            ( "reason",
              prop_str
                "Short human-readable explanation shown in the user's Recent AI Edits panel."
            );
          ]
        ~required:[ "block_id" ] ();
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

let call_tool ?(tm = make_timing ()) (ctx : ctx) ~(name : string)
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
      cb
        (tool_ok
           (`Assoc
             [
               ("today", `String today_iso);
               ("today_open_tasks_count", `Int today_tasks_count);
               ("total_pages", `Int (Doc.StringMap.cardinal doc.pages));
               ("total_blocks", `Int (Doc.StringMap.cardinal doc.blocks));
               ("long_term_todos", backlog_json);
               ("pinned_pages", `List pinned_json);
               ("recent_daily_pages", `List recent_daily);
               ("search_index", Search_index.status_json ctx.search_index);
             ]))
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
        (* Ensure search index reflects latest live doc before searching *)
        let t_idx0 = perf_now_ms () in
        Search_index.sync_now ctx.search_index ~now doc;
        tm.index_sync_ms <- tm.index_sync_ms +. (perf_now_ms () -. t_idx0);
        let t_srch0 = perf_now_ms () in
        Search_index.search ctx.search_index ~query ?page_id ?under ~todo_status
          ~include_archived ~limit ~mode (fun res_json ->
            tm.search_ms <- tm.search_ms +. (perf_now_ms () -. t_srch0);
            (* Enrich each hit with direct child preview count *)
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
                              match Doc.get_block doc bid with
                              | None -> []
                              | Some b ->
                                  b.children
                                  |> List.filter_map (fun cid ->
                                         match Doc.get_block doc cid with
                                         | Some cb when not cb.archived ->
                                             Some (`String cb.content)
                                         | _ -> None)
                                  |> fun cs ->
                                  let rec take n acc = function
                                    | [] -> List.rev acc
                                    | _ when n <= 0 -> List.rev acc
                                    | x :: r -> take (n - 1) (x :: acc) r
                                  in
                                  take 5 [] cs
                            in
                            match item with
                            | `Assoc fs ->
                                `Assoc
                                  (fs
                                  @ [ ("childPreviews", `List child_previews) ])
                            | other -> other)
                          xs
                    | _ -> []
                  in
                  `Assoc
                    (List.map
                       (fun (k, v) ->
                         if k = "results" then (k, `List results) else (k, v))
                       fields)
              | other -> other
            in
            cb (tool_ok enriched))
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
              let outline, shown, truncated =
                render_outline_tree ~now doc ~include_archived ~max_depth
                  ~max_blocks page.children
              in
              cb
                (tool_ok
                   (`Assoc
                     [
                       ("page_id", `String page.id);
                       ("title", `String page.title);
                       ("kind", `String (page_kind_str page.kind));
                       ("pinned", `Bool page.pinned);
                       ("blocks_shown", `Int shown);
                       ("truncated", `Bool truncated);
                       ("outline", `String outline);
                     ])))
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
            let subtree, shown, truncated =
              render_outline_tree ~now doc ~include_archived ~max_depth
                ~max_blocks:200 [ bid ]
            in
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
                             ]))
            in
            cb
              (tool_ok
                 (`Assoc
                   [
                     ("block_id", `String blk.id);
                     ("page_id", `String pid);
                     ("page_title", `String ptitle);
                     ("breadcrumb", `String crumb);
                     ("content", `String blk.content);
                     ("archived", `Bool blk.archived);
                     ("snoozed", `Bool (Doc.is_block_snoozed ~now_ms:now blk));
                     ("pomo_done", `Int blk.pomo_done);
                     ("created_at", `Float blk.created_at);
                     ("updated_at", `Float blk.updated_at);
                     ("blocks_shown", `Int shown);
                     ("truncated", `Bool truncated);
                     ("subtree", `String subtree);
                     ("references", `List refs);
                   ])))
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
            cb
              (tool_ok
                 (`Assoc
                   [
                     ("ok", `Bool true);
                     ("edit_id", `String entry.id);
                     ("page_id", `String pid);
                     ("page_title", `String ptitle);
                     ("breadcrumb", `String crumb);
                     ( "created_block_ids",
                       `List (List.map (fun s -> `String s) all_ids) );
                   ])))
  | "update_block" -> (
      let bid = String.trim (get_str args "block_id" "") in
      if bid = "" then cb (tool_err "Missing required parameter: block_id")
      else
        match Doc.get_block doc bid with
        | None -> cb (tool_err ("Block not found: " ^ bid))
        | Some orig -> (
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
                  cb
                    (tool_ok
                       (`Assoc
                         [
                           ("ok", `Bool true);
                           ("changed", `Bool false);
                           ("block_id", `String bid);
                           ("content", `String orig.content);
                         ]))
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
                         [
                           ("ok", `Bool true);
                           ("changed", `Bool true);
                           ("edit_id", `String entry.id);
                           ("block_id", `String bid);
                           ("page_id", `String pid);
                           ("page_title", `String ptitle);
                           ("breadcrumb", `String crumb);
                           ("content", `String updated.content);
                           ("archived", `Bool updated.archived);
                         ])))))
  | "move_block" -> (
      let src_id = String.trim (get_str args "source_block_id" "") in
      let tgt_id = String.trim (get_str args "target_block_id" "") in
      if src_id = "" || tgt_id = "" then
        cb (tool_err "Missing source_block_id or target_block_id")
      else
        match (Doc.get_block doc src_id, Doc.get_block doc tgt_id) with
        | None, _ -> cb (tool_err ("source_block_id not found: " ^ src_id))
        | _, None -> cb (tool_err ("target_block_id not found: " ^ tgt_id))
        | Some src_blk, Some _ ->
            let placement =
              match get_str args "placement" "inside" with
              | "before" -> Ops.Before
              | "after" -> Ops.After
              | _ -> Ops.Inside
            in
            let _, _, old_crumb = breadcrumb_of_block doc src_id in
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
                  ~after_content:src_blk.content ()
              in
              cb
                (tool_ok
                   (`Assoc
                     [
                       ("ok", `Bool true);
                       ("edit_id", `String entry.id);
                       ("block_id", `String src_id);
                       ("page_id", `String pid);
                       ("page_title", `String ptitle);
                       ("breadcrumb", `String new_crumb);
                     ]))))
  | "archive_block" -> (
      let bid = String.trim (get_str args "block_id" "") in
      let permanent =
        Option.value (get_bool_opt args "permanent") ~default:false
      in
      if bid = "" then cb (tool_err "Missing required parameter: block_id")
      else
        match Doc.get_block doc bid with
        | None -> cb (tool_err ("Block not found: " ^ bid))
        | Some orig ->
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
                     [
                       ("ok", `Bool true);
                       ("deleted", `Bool true);
                       ("edit_id", `String entry.id);
                       ("block_id", `String bid);
                     ])))
            else (
              let t_mut0 = perf_now_ms () in
              let next_doc, dirty =
                Doc.track_mutations (fun () ->
                    Ops.set_archived ~now ~archived:true doc [ bid ])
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
                  ~action:"Archived block" ~summary ~page_id:pid
                  ~page_title:ptitle ~block_id:bid ~breadcrumb:crumb
                  ~before_content:orig.content ~after_content:orig.content
                  ~before_archived:orig.archived ~after_archived:true ()
              in
              cb
                (tool_ok
                   (`Assoc
                     [
                       ("ok", `Bool true);
                       ("archived", `Bool true);
                       ("edit_id", `String entry.id);
                       ("block_id", `String bid);
                     ]))))
  | other -> cb (tool_err ("Unknown tool: " ^ other))

(* ---------- Revert an agent edit (used by UI /api/agent-edits/revert) ---------- *)

let revert_edit (ctx : ctx) (edit_id : string) : (string, string) result =
  match Agent_log.find ctx.agent_log edit_id with
  | None -> Error ("Edit not found: " ^ edit_id)
  | Some e when e.reverted -> Error "Edit was already reverted"
  | Some e ->
      let now = now_ms () in
      let doc = ctx.get_doc () in
      if e.tool = "create_blocks" && e.created_block_ids <> [] then (
        let next_doc, dirty =
          Doc.track_mutations (fun () ->
              Ops.delete_blocks ~now doc e.created_block_ids)
        in
        ctx.commit_doc ~dirty ~prev:doc ~next:next_doc ();
        Agent_log.mark_reverted ctx.agent_log edit_id;
        Ok "Removed created block(s)")
      else if e.tool = "update_block" || (e.tool = "archive_block" && e.after_archived = Some true)
      then
        match Doc.get_block doc e.block_id with
        | None -> Error "Block no longer exists"
        | Some _ ->
            let d2, dirty =
              Doc.track_mutations (fun () ->
                  let d1 =
                    match e.before_content with
                    | Some prev_c -> Ops.update_block_content ~now doc e.block_id prev_c
                    | None -> doc
                  in
                  match e.before_archived with
                  | Some prev_a -> Ops.set_archived ~now ~archived:prev_a d1 [ e.block_id ]
                  | None -> d1)
            in
            ctx.commit_doc ~dirty ~prev:doc ~next:d2 ();
            Agent_log.mark_reverted ctx.agent_log edit_id;
            Ok "Restored previous block state"
      else
        Error
          "This edit type cannot be auto-reverted in place (use git backup history in ~/cocyrus-data if needed)"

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

let handle_rpc_message ?(tm = make_timing ()) (ctx : ctx) (msg : Yojson.Safe.t)
    (cb : Yojson.Safe.t option -> unit) : unit =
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
            if client_ver = "2024-11-05" || client_ver = "2025-03-26" then
              client_ver
            else protocol_version
          in
          cb
            (Some
               (rpc_result id
                  (`Assoc
                    [
                      ("protocolVersion", `String negotiated);
                      ( "capabilities",
                        `Assoc
                          [
                            ("tools", `Assoc [ ("listChanged", `Bool false) ]);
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
          cb (Some (rpc_result id (`Assoc [ ("tools", tools_list_json) ])))
      | "tools/call" ->
          let tool_name = get_str params "name" "" in
          let tool_args =
            Option.value (assoc_opt "arguments" params) ~default:(`Assoc [])
          in
          call_tool ~tm ctx ~name:tool_name ~args:tool_args (fun res ->
              cb (Some (rpc_result id res)))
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
          else cb (Some (rpc_error id (-32602) ("Unknown resource URI: " ^ uri))))
      | "prompts/list" ->
          cb (Some (rpc_result id (`Assoc [ ("prompts", `List []) ])))
      | other ->
          cb (Some (rpc_error id (-32601) ("Method not found: " ^ other))))

let handle_http_post ?trace_id (ctx : ctx) (body : string)
    (cb : int * Yojson.Safe.t option * (string * string) list -> unit) : unit =
  let tm = make_timing ?trace_id () in
  let finish status resp_opt =
    maybe_log_timing tm status;
    let hdrs =
      [
        ("X-Trace-Id", tm.trace_id);
        ("Server-Timing", server_timing_header tm);
      ]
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
            handle_rpc_message ~tm ctx m (fun resp ->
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
      handle_rpc_message ~tm ctx msg (function
        | None -> finish 202 None
        | Some resp -> finish 200 (Some resp))
