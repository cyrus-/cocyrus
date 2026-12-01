(* Modals & notifications:
   - Cmd+K Quick Switcher & Full-Graph Search
   - Keyboard Shortcuts Cheat Sheet
   - Pomodoro Completion Banner & Subtle Toasts *)

open Js_of_ocaml
open Cocyrus_core
open Dom_util

type palette_item =
  | Open_page_item of Doc.page
  | Open_block_item of { page : Doc.page; block : Doc.block }
  | Create_page_item of string
  | Command_item of { label : string; hint : string; action : State.action }

let build_palette_items (st : State.t) query =
  let q = String.trim query in
  let commands =
    [
      Command_item
        { label = "Jump to Today's Daily Note"; hint = "View"; action = State.Open_daily (today_date ()) };
      Command_item
        { label = "Toggle Long-Term Todos Pane"; hint = "⌘\\"; action = State.Toggle_right_pane };
      Command_item
        {
          label = "Start Day (Apply Daily Template)";
          hint = "Start Day";
          action = State.Start_day { target_page_id = State.current_daily_page_id st };
        };
      Command_item
        { label = "Open Templates Studio"; hint = "View"; action = State.Open_templates };
      Command_item
        { label = "Toggle Light / Dark Theme"; hint = "Appearance"; action = State.Toggle_theme };
      Command_item
        { label = "Export Graph Backup (JSON)"; hint = "Backup"; action = State.Export_json };
      Command_item
        { label = "Reset Demo Workspace"; hint = "Reset"; action = State.Reset_demo };
    ]
  in
  if q = "" then
    let pages = Doc.all_pages st.doc |> List.map (fun p -> Open_page_item p) in
    let rec take n xs =
      if n <= 0 then [] else match xs with [] -> [] | h :: t -> h :: take (n - 1) t
    in
    take 6 pages @ commands
  else
    let hits = Doc.search st.doc q in
    let hit_items =
      List.map
        (function
          | Doc.Page_hit p -> Open_page_item p
          | Doc.Block_hit { page; block } -> Open_block_item { page; block })
        hits
    in
    let matching_cmds =
      List.filter
        (function
          | Command_item { label; _ } -> Doc.contains_ci ~needle:q label
          | _ -> false)
        commands
    in
    let exact_page = Option.is_some (Doc.find_page_by_title st.doc q) in
    let create = if not exact_page then [ Create_page_item q ] else [] in
    let rec take n xs =
      if n <= 0 then [] else match xs with [] -> [] | h :: t -> h :: take (n - 1) t
    in
    take 12 (hit_items @ matching_cmds @ create)

let exec_palette_item dispatch = function
  | Open_page_item p ->
      dispatch State.Toggle_cmd_palette;
      dispatch (State.Open_page { page_id = p.id; zoom = None })
  | Open_block_item { page; block } ->
      dispatch State.Toggle_cmd_palette;
      dispatch (State.Open_page { page_id = page.id; zoom = None });
      dispatch
        (State.Focus_block
           {
             pane = State.Main_pane;
             embed_host = None;
             block_id = block.id;
             mode = State.Wysiwyg;
             caret = `End;
           })
  | Create_page_item title ->
      dispatch State.Toggle_cmd_palette;
      dispatch (State.Create_new_page { title; kind = Doc.Normal })
  | Command_item { action; _ } ->
      dispatch State.Toggle_cmd_palette;
      dispatch action

let render_cmd_palette (st : State.t) dispatch =
  let backdrop = div ~cls:"modal-backdrop" () in
  backdrop##.onclick :=
    Dom_html.handler (fun _ ->
        dispatch State.Toggle_cmd_palette;
        Js._false);
  let modal = div ~cls:"cmd-modal" () in
  modal##.onclick :=
    Dom_html.handler (fun ev ->
        Dom_html.stopPropagation ev;
        Js._true);

  let items = build_palette_items st st.cmd_query in
  let count = List.length items in
  let selected = if count = 0 then 0 else max 0 (min (count - 1) st.cmd_selected) in

  let inp_row = div ~cls:"cmd-input-row" () in
  append inp_row (svg_icon ~cls:"icon-sm muted-ico" Icons.search);
  let inp = Dom_html.createInput ~_type:(Js.string "text") doc in
  inp##.id := Js.string "cmd-palette-input";
  set_classes inp "cmd-input";
  inp##.placeholder := Js.string "Jump to page, search blocks, or run a command...";
  inp##.value := Js.string st.cmd_query;
  inp##.oninput :=
    Dom_html.handler (fun _ ->
        dispatch (State.Set_cmd_query (Js.to_string inp##.value));
        Js._true);
  inp##.onkeydown :=
    Dom_html.handler (fun ev ->
        match event_key ev with
        | "Escape" ->
            Dom.preventDefault ev;
            dispatch State.Toggle_cmd_palette;
            Js._false
        | "ArrowDown" when count > 0 ->
            Dom.preventDefault ev;
            dispatch (State.Set_cmd_selected ((selected + 1) mod count));
            Js._false
        | "ArrowUp" when count > 0 ->
            Dom.preventDefault ev;
            dispatch (State.Set_cmd_selected ((selected - 1 + count) mod count));
            Js._false
        | "Enter" when count > 0 ->
            Dom.preventDefault ev;
            exec_palette_item dispatch (List.nth items selected);
            Js._false
        | _ -> Js._true);
  append inp_row inp;
  append modal inp_row;

  let list_el = div ~cls:"cmd-results" () in
  List.iteri
    (fun idx item ->
      let row =
        div
          ~cls:
            (Printf.sprintf "cmd-row%s"
               (if idx = selected then " is-selected" else ""))
          ()
      in
      row##.onclick :=
        Dom_html.handler (fun _ ->
            exec_palette_item dispatch item;
            Js._false);
      (match item with
      | Open_page_item p ->
          let ico =
            match p.kind with
            | Doc.Daily _ -> Icons.calendar
            | Doc.Template -> Icons.sparkles
            | Doc.Normal -> Icons.file_text
          in
          append row (svg_icon ~cls:"icon-xs muted-ico" ico);
          append row (span ~cls:"cmd-row-title" ~txt:p.title ());
          append row
            (span ~cls:"cmd-row-hint"
               ~txt:
                 (match p.kind with
                 | Doc.Daily _ -> "Daily Note"
                 | Doc.Template -> "Template"
                 | Doc.Normal -> "Page")
               ())
      | Open_block_item { page; block } ->
          append row (svg_icon ~cls:"icon-xs muted-ico" Icons.search);
          let col = div ~cls:"cmd-row-block" () in
          append col
            (span ~cls:"cmd-row-title" ~txt:(Syntax.plain_label block.content) ());
          append col (span ~cls:"cmd-row-sub" ~txt:("in " ^ page.title) ());
          append row col;
          append row (span ~cls:"cmd-row-hint" ~txt:"Block" ())
      | Create_page_item title ->
          append row (svg_icon ~cls:"icon-xs" Icons.plus);
          append row
            (span ~cls:"cmd-row-title"
               ~txt:(Printf.sprintf "Create page \"%s\"" title)
               ());
          append row (span ~cls:"cmd-row-hint" ~txt:"New" ())
      | Command_item { label; hint; _ } ->
          append row (svg_icon ~cls:"icon-xs muted-ico" Icons.sparkles);
          append row (span ~cls:"cmd-row-title" ~txt:label ());
          append row (span ~cls:"cmd-row-hint" ~txt:hint ()));
      append list_el row)
    items;
  append modal list_el;

  let foot = div ~cls:"cmd-footer" () in
  append foot (span ~txt:"↑↓ navigate · Enter open · Esc close" ());
  append modal foot;
  append backdrop modal;
  backdrop

let render_shortcuts_modal dispatch =
  let backdrop = div ~cls:"modal-backdrop" () in
  backdrop##.onclick :=
    Dom_html.handler (fun _ ->
        dispatch State.Toggle_shortcuts;
        Js._false);
  let modal = div ~cls:"shortcuts-modal" () in
  modal##.onclick :=
    Dom_html.handler (fun ev ->
        Dom_html.stopPropagation ev;
        Js._true);

  let hdr = div ~cls:"shortcuts-hdr" () in
  append hdr (span ~cls:"shortcuts-title" ~txt:"Keyboard Shortcuts & Syntax" ());
  let close_b =
    btn ~cls:"icon-btn"
      ~on_click:(fun _ -> dispatch State.Toggle_shortcuts)
      ()
  in
  append close_b (svg_icon ~cls:"icon-sm" Icons.x_mark);
  append hdr close_b;
  append modal hdr;

  let groups =
    [
      ( "Outliner Editing",
        [
          ("Left-click block", "Edit in WYSIWYG mode (checkbox, formatting & timer stay live)");
          ("Right-click / ⌘E", "Edit raw Markdown / Roam syntax");
          ("⌘B / ⌘I / Ctrl+H", "Bold / Italic / Highlight (^^...^^) while editing in WYSIWYG");
          ("Enter", "Split block / create next bullet");
          ("Shift + Enter", "New line within same block");
          ("Tab / Shift + Tab", "Indent / Outdent block(s)");
          ("Drag across blocks", "Select multiple blocks (or Shift+Click / Shift+↑↓)");
          ("Drag bullet / checkbox", "Reorder, nest, or move selected block(s) across panes");
          ("Alt + ↑ / ↓", "Move block up / down");
          ("⌘ / Ctrl + Enter", "Toggle TODO ↔ DONE on block(s)");
          ("⌘ / Ctrl + Shift + Enter", "Archive / restore block(s)");
          ("⌘ / Ctrl + .", "Collapse / expand children");
          ("Click bullet dot", "Zoom into block subtree (Shift+Click checkbox for TODOs)");
        ] );
      ( "Live Query Embeds & Pomodoros",
        [
          ("{{query: #today}}", "Live embed all #today-marked blocks");
          ("{{query: #today !#admin}}", "Combine tags, !#exclude, todo, !done, from:[[Page]], under:\"Heading\"");
          ("+ Today button", "Toggle #today on any item in Long-Term Todos");
          ("⌘ / Ctrl + Shift + P", "Attach & start 25m Pomodoro on block");
          ("{{pomo:25}}", "Inline Pomodoro timer (15, 25, 50m...)");
          ("/ (Slash menu)", "Insert /query, /todo, /pomo, /h2, /now");
          ("[[Page]]", "Link page (Shift+Click opens in right pane)");
        ] );
      ( "Navigation",
        [
          ("⌘ / Ctrl + K", "Quick Switcher & full-graph search");
          ("⌘ / Ctrl + \\", "Toggle Long-Term Todos pane");
          ("⌘ / Ctrl + Z", "Undo (Shift+Z to Redo)");
        ] );
    ]
  in
  let body = div ~cls:"shortcuts-body" () in
  List.iter
    (fun (gname, rows) ->
      let g = div ~cls:"shortcut-group" () in
      let gt = div ~cls:"shortcut-group-title" () in
      gt##.textContent := Js.some (Js.string gname);
      append g gt;
      List.iter
        (fun (k, desc) ->
          let r = div ~cls:"shortcut-row" () in
          append r (span ~cls:"shortcut-desc" ~txt:desc ());
          append r (span ~cls:"shortcut-key" ~txt:k ());
          append g r)
        rows;
      append body g)
    groups;
  append modal body;
  append backdrop modal;
  backdrop

let render_overlays (st : State.t) dispatch =
  let frag = div ~cls:"overlays-root" () in
  if st.cmd_palette_open then append frag (render_cmd_palette st dispatch);
  if st.shortcuts_open then append frag (render_shortcuts_modal dispatch);

  (* Pomodoro completion banner *)
  (match st.pomo.completed_banner with
  | Some msg ->
      let banner = div ~cls:"pomo-complete-banner" () in
      append banner (span ~cls:"pomo-banner-text" ~txt:msg ());
      let brk_btn =
        btn ~cls:"pomo-banner-btn is-primary" ~txt:"Start 5m Break"
          ~on_click:(fun _ ->
            dispatch (State.Pomo_switch_mode State.Short_break);
            dispatch State.Pomo_play_pause)
          ()
      in
      let ok_btn =
        btn ~cls:"pomo-banner-btn" ~txt:"Dismiss"
          ~on_click:(fun _ ->
            st.pomo.completed_banner <- None;
            dispatch State.Pomo_dismiss)
          ()
      in
      append_all banner [ brk_btn; ok_btn ];
      append frag banner
  | None -> ());

  (* Subtle toast *)
  (match st.toast with
  | Some msg ->
      let t = div ~cls:"toast-pill" () in
      t##.textContent := Js.some (Js.string msg);
      append frag t
  | None -> ());

  (* Compact floating action bar when multiple blocks are selected *)
  (match st.selection with
  | Some sel when sel.block_ids <> [] ->
      let bar = div ~cls:"selection-bar" () in
      bar##.onclick :=
        Dom_html.handler (fun ev ->
            Dom_html.stopPropagation ev;
            Js._true);
      append bar
        (span ~cls:"selection-count"
           ~txt:(Printf.sprintf "%d selected" (List.length sel.block_ids))
           ());
      let mk_btn ?(cls = "sel-bar-btn") ~title label action =
        btn ~cls ~title ~txt:label ~on_click:(fun _ -> dispatch action) ()
      in
      append bar
        (mk_btn ~title:"Toggle TODO / DONE (⌘Enter)" "Todo/Done"
           State.Selection_toggle_todo);
      append bar
        (mk_btn ~title:"Toggle #today on selected" "#today"
           (State.Selection_toggle_tag "today"));
      append bar
        (mk_btn ~title:"Archive selected items (⌘⇧Enter)" "Archive"
           State.Selection_archive);
      append bar
        (mk_btn ~title:"Indent selected (Tab)" "→" State.Selection_indent);
      append bar
        (mk_btn ~title:"Outdent selected (Shift+Tab)" "←" State.Selection_outdent);
      append bar
        (mk_btn ~title:"Copy selected as Markdown (⌘C)" "Copy"
           (State.Selection_copy { cut = false }));
      append bar
        (mk_btn ~cls:"sel-bar-btn is-danger" ~title:"Delete selected (Backspace)"
           "Delete" State.Selection_delete);
      let close_b =
        btn ~cls:"sel-bar-close" ~title:"Clear selection (Esc)"
          ~on_click:(fun _ -> dispatch (State.Set_selection None))
          ()
      in
      append close_b (svg_icon ~cls:"icon-xxs" Icons.x_mark);
      append bar close_b;
      append frag bar
  | _ -> ());
  frag
