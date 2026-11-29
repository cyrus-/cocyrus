(* Initial workspace seed demonstrating:
   - Categorized Long-Term Todos ("Professional Popcorn", "Deep Work", "Personal Projects", "Personal & Errands")
   - Daily Template with live {{query: under:"..." ...}} embeds under top-level headings
   - Inline synchronized editing right inside the Daily Note without leaving the view *)

open Doc

type node = Node of string * node list * int (* content, children, pomo_done *)

let n ?(pomo = 0) content children = Node (content, children, pomo)
let leaf ?(pomo = 0) content = Node (content, [], pomo)

let add_tree ~now doc nodes =
  let rec build acc_doc (Node (content, children, pomo_done)) =
    let acc_doc, child_ids = build_list acc_doc children in
    let blk = Ops.make_block ~now ~pomo_done ~children:child_ids content in
    (Ops.put_block acc_doc blk, blk.id)
  and build_list acc_doc ns =
    let acc_doc, rev_ids =
      List.fold_left
        (fun (d, ids) node ->
          let d, id = build d node in
          (d, id :: ids))
        (acc_doc, []) ns
    in
    (acc_doc, List.rev rev_ids)
  in
  build_list doc nodes

let add_page ~now ~id ~title ~kind ~pinned doc tree =
  let doc, root_ids = add_tree ~now doc tree in
  let page = { id; title; kind; children = root_ids; pinned; created_at = now } in
  Ops.put_page doc page

let create_initial_doc ~today ~now =
  let doc = Doc.empty in

  (* 1. Daily Routine Template — embeds tasks by category from Long-Term Todos *)
  let daily_template_id = Id.page_id_of_title Doc.default_daily_template_title in
  let doc =
    add_page ~now ~id:daily_template_id ~title:Doc.default_daily_template_title
      ~kind:Template ~pinned:false doc
      [
        n "## Morning Routine"
          [
            leaf "TODO Coffee, water & quick stretch";
            leaf "TODO Clear inbox & check calendar {{pomo:15}}";
          ];
        n "## Professional Popcorn"
          [
            leaf {|{{query: under:"Professional Popcorn" todo}}|};
          ];
        n "## Deep Work"
          [
            leaf {|{{query: under:"Deep Work" #today}}|};
          ];
        n "## Personal Projects"
          [
            leaf {|{{query: under:"Personal Projects" #today}}|};
          ];
        n "## Evening Wrap-up"
          [
            leaf "TODO Review unfinished items & unmark `#today` as needed";
            leaf "Quick note on what went well today:";
          ];
      ]
  in

  (* 2. Secondary Template: Weekly Review *)
  let weekly_template_id = Id.page_id_of_title "Weekly Review Template" in
  let doc =
    add_page ~now ~id:weekly_template_id ~title:"Weekly Review Template"
      ~kind:Template ~pinned:false doc
      [
        n "## Highlights & Wins" [ leaf "" ];
        n "## Review [[Long-Term Todos]]"
          [
            leaf "TODO Archive completed items & pick next week's priorities {{pomo:15}}";
            leaf "TODO Pick top 3 themes for next week";
          ];
        n "## Open Questions" [ leaf "" ];
      ]
  in

  (* 3. Long-Term Todos — organized by category headings *)
  let todos_id = Id.page_id_of_title Doc.default_backlog_title in
  let doc =
    add_page ~now ~id:todos_id ~title:Doc.default_backlog_title ~kind:Normal
      ~pinned:true doc
      [
        n "## Professional Popcorn"
          [
            leaf "TODO Reply to reviewer email & confirm deadline {{pomo:15}}";
            leaf "TODO Submit conference travel reimbursement #today";
            leaf "TODO Send updated slide deck to collaborator";
          ];
        n "## Deep Work"
          [
            n ~pomo:1 "TODO Draft section 3 evaluation notes #today {{pomo:25}}"
              [
                leaf "Compare latency numbers against baseline";
              ];
            leaf "TODO Read Automerge 2.0 / Peritext rich-text CRDT paper #reading";
            leaf "TODO Review student thesis outline {{pomo:25}}";
          ];
        n "## Personal Projects"
          [
            leaf ~pomo:1
              "TODO Design [[Automerge Sync]] schema for blocks & child ordering #cocyrus #today {{pomo:25}}";
            leaf
              "TODO Export existing Roam graph JSON & write importer #cocyrus #today {{pomo:25}}";
            leaf "TODO Refine mobile daily note ergonomics in [[cocyrus Roadmap]] #cocyrus";
            leaf "DONE Evaluate js_of_ocaml 6 build pipeline for cocyrus";
          ];
        n "## Personal & Errands"
          [
            leaf "TODO Book dentist appointment";
            leaf "TODO Renew domain & backup SSH keys";
            leaf "TODO Organize desk cables & external monitor arm";
          ];
      ]
  in

  (* 4. Supporting wiki pages demonstrating general {{query: ...}} embeds *)
  let roadmap_id = Id.page_id_of_title "cocyrus Roadmap" in
  let doc =
    add_page ~now ~id:roadmap_id ~title:"cocyrus Roadmap" ~kind:Normal
      ~pinned:true doc
      [
        n "## Open #cocyrus Tasks"
          [ leaf "{{query: #cocyrus todo}}" ];
        n "## Phase 1 — Local-First Prototype"
          [
            leaf "DONE Pure OCaml CRDT-ready block/page model";
            leaf "DONE Categorized [[Long-Term Todos]] + live inline-editable `{{query: ...}}` embeds";
            leaf "DONE Inline Pomodoro timers (`{{pomo:25}}`) + persistent top focus bar";
            leaf "DONE Drag-and-drop block reordering & nesting across panes";
          ];
        n "## Phase 2 — Multi-Device Sync ([[Automerge Sync]])"
          [
            leaf "TODO Bind `@automerge/automerge` via js_of_ocaml interop";
            leaf "TODO Replace localStorage JSON dump with incremental Automerge binary changes";
            leaf "TODO Add lightweight WebSocket sync relay for phone + laptop";
          ];
      ]
  in

  let automerge_id = Id.page_id_of_title "Automerge Sync" in
  let doc =
    add_page ~now ~id:automerge_id ~title:"Automerge Sync" ~kind:Normal
      ~pinned:true doc
      [
        n "## Why the current data model is already CRDT-ready"
          [
            leaf "Blocks live in a flat map keyed by stable `block_id`, never nested inline trees.";
            leaf "Each block's `children` list stores ordered child IDs — maps cleanly to an Automerge List.";
            leaf "`pomo_done` is a monotonic counter, and `content` maps directly to `Automerge.Text`.";
          ];
        n "## Integration Boundary"
          [
            leaf "All edits flow through `src/core/ops.ml` so we can swap persistence without rewriting UI code.";
            leaf "See [[cocyrus Roadmap]] for Phase 2 milestones.";
          ];
      ]
  in

  (* 5. Today's Daily Note — demonstrates category queries + inline synced editing *)
  let today_iso = Date.to_iso today in
  let today_id = Id.daily_page_id today_iso in
  let doc =
    add_page ~now ~id:today_id ~title:(Date.format_long today)
      ~kind:(Daily today_iso) ~pinned:false doc
      [
        n "## Morning Routine"
          [
            leaf "DONE Coffee, water & quick stretch";
            leaf ~pomo:1 "DONE Clear inbox & check calendar {{pomo:15}}";
          ];
        n "## Professional Popcorn"
          [
            leaf {|{{query: under:"Professional Popcorn" todo}}|};
          ];
        n "## Deep Work"
          [
            leaf {|{{query: under:"Deep Work" #today}}|};
          ];
        n "## Personal Projects"
          [
            leaf {|{{query: under:"Personal Projects" #today}}|};
          ];
        n "## Evening Wrap-up"
          [
            leaf "TODO Review unfinished items & unmark `#today` as needed";
            leaf "Tip: click any embedded task above to edit it right here in place — changes sync live with [[Long-Term Todos]].";
          ];
      ]
  in

  (* 6. Yesterday's Daily Note *)
  let yesterday = Date.prev_day today in
  let yest_iso = Date.to_iso yesterday in
  let yest_id = Id.daily_page_id yest_iso in
  let doc =
    add_page ~now ~id:yest_id ~title:(Date.format_long yesterday)
      ~kind:(Daily yest_iso) ~pinned:false doc
      [
        n "## Morning Routine"
          [
            leaf "DONE Morning coffee & daily planning";
            leaf ~pomo:1 "DONE Brainstorm daily template + category query workflow {{pomo:15}}";
          ];
        n "## Personal Projects"
          [
            leaf ~pomo:2 "DONE Kick off **cocyrus** in OCaml / js_of_ocaml — see [[cocyrus Roadmap]] {{pomo:25}}";
          ];
      ]
  in

  let settings =
    {
      Doc.default_settings with
      daily_template_id;
      backlog_page_id = todos_id;
    }
  in
  { doc with settings }
