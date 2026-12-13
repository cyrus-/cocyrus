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
          ("Alt + S", "Snooze block(s) until later");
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

let render_snooze_picker_modal (st : State.t) dispatch
    (sp : State.snooze_picker) =
  let now = now_ms () in
  let morning_hour = st.doc.settings.morning_hour in
  let recurrence = shared_recurrence_of_blocks st.doc sp.block_ids in
  let presets = snooze_presets ~recurrence ~morning_hour () in
  let preset_count = List.length presets in
  let sel_idx =
    if preset_count = 0 then 0 else max 0 (min (preset_count - 1) sp.selected)
  in
  let any_snoozed =
    List.exists
      (fun bid ->
        match Doc.get_block st.doc bid with
        | Some b -> Doc.is_block_snoozed ~now_ms:now b
        | None -> false)
      sp.block_ids
  in

  let backdrop = div ~cls:"modal-backdrop" () in
  backdrop##.onclick :=
    Dom_html.handler (fun ev ->
        match Js.Opt.to_option ev##.target with
        | Some t when (t :> Dom.node Js.t) == (backdrop :> Dom.node Js.t) ->
            dispatch State.Close_snooze_picker;
            Js._false
        | _ -> Js._true);

  let modal = div ~cls:"snooze-modal" () in
  let hdr = div ~cls:"snooze-hdr" () in
  let hdr_left = div ~cls:"snooze-hdr-left" () in
  append hdr_left (svg_icon ~cls:"icon-sm snooze-hdr-ico" Icons.snooze);
  let n = List.length sp.block_ids in
  let title_txt =
    if n > 1 then Printf.sprintf "Snooze %d items until…" n
    else "Snooze until…"
  in
  append hdr_left (span ~cls:"snooze-title" ~txt:title_txt ());
  append hdr hdr_left;
  let close_b =
    btn ~cls:"icon-btn" ~title:"Cancel (Esc)"
      ~on_click:(fun _ -> dispatch State.Close_snooze_picker)
      ()
  in
  append close_b (svg_icon ~cls:"icon-sm" Icons.x_mark);
  append hdr close_b;
  append modal hdr;

  let body = div ~cls:"snooze-body" () in
  if any_snoozed then (
    let unsnooze_row =
      btn ~cls:"snooze-option-row is-unsnooze"
        ~on_click:(fun _ ->
          dispatch
            (State.Snooze_blocks { block_ids = sp.block_ids; until = None }))
        ()
    in
    append unsnooze_row (span ~cls:"snooze-opt-label" ~txt:"Unsnooze now" ());
    append unsnooze_row (span ~cls:"snooze-opt-time" ~txt:"Show immediately" ());
    append body unsnooze_row);

  List.iteri
    (fun idx (label, time_str, ts_ms) ->
      let row =
        btn
          ~cls:
            (Printf.sprintf "snooze-option-row%s"
               (if idx = sel_idx then " is-selected" else ""))
          ~on_click:(fun _ ->
            dispatch
              (State.Snooze_blocks
                 { block_ids = sp.block_ids; until = Some ts_ms }))
          ()
      in
      append row (span ~cls:"snooze-opt-label" ~txt:label ());
      append row (span ~cls:"snooze-opt-time" ~txt:time_str ());
      append body row)
    presets;

  (* Custom date & time picker, pre-filled with Next morning *)
  let default_ts =
    match presets with
    | (_, _, ts) :: _ -> ts
    | [] -> now +. 3600_000.0
  in
  let def_date, def_time = iso_date_and_hhmm_of_ms default_ts in
  let custom_row = div ~cls:"snooze-custom-row" () in
  let date_inp = Dom_html.createInput ~_type:(Js.string "date") doc in
  set_classes date_inp "snooze-input";
  date_inp##.value := Js.string def_date;
  let time_inp = Dom_html.createInput ~_type:(Js.string "time") doc in
  set_classes time_inp "snooze-input";
  time_inp##.value := Js.string def_time;
  let apply_custom () =
    let d_s = Js.to_string date_inp##.value in
    let t_s = Js.to_string time_inp##.value in
    match parse_custom_snooze ~date_iso:d_s ~time_hhmm:t_s with
    | Some ts ->
        dispatch
          (State.Snooze_blocks { block_ids = sp.block_ids; until = Some ts })
    | None -> ()
  in
  let on_custom_keydown ev =
    if event_key ev = "Enter" then (
      Dom.preventDefault ev;
      apply_custom ();
      Js._false)
    else Js._true
  in
  date_inp##.onkeydown := Dom_html.handler on_custom_keydown;
  time_inp##.onkeydown := Dom_html.handler on_custom_keydown;
  let set_btn =
    btn ~cls:"primary-btn snooze-set-btn" ~txt:"Snooze"
      ~on_click:(fun _ -> apply_custom ())
      ()
  in
  append_all custom_row [ (date_inp :> Dom_html.element Js.t); (time_inp :> Dom_html.element Js.t); (set_btn :> Dom_html.element Js.t) ];
  append body custom_row;

  (* Morning hour setting right in the footer *)
  let foot = div ~cls:"snooze-footer" () in
  append foot (span ~cls:"snooze-foot-label" ~txt:"Morning starts at" ());
  let sel = Dom_html.createSelect doc in
  set_classes sel "snooze-morning-select";
  for h = 5 to 12 do
    let opt = Dom_html.createOption doc in
    opt##.value := Js.string (string_of_int h);
    opt##.textContent := Js.some (Js.string (format_time_12h ~hour:h ~minute:0));
    if h = morning_hour then opt##.selected := Js._true;
    append sel opt
  done;
  sel##.onchange :=
    Dom_html.handler (fun _ ->
        (try
           let h = int_of_string (Js.to_string sel##.value) in
           dispatch (State.Set_morning_hour h)
         with _ -> ());
        Js._true);
  append foot sel;
  append body foot;

  append modal body;
  append backdrop modal;
  backdrop

let render_lightbox_modal dispatch ~url ~alt =
  let backdrop = div ~cls:"modal-backdrop lightbox-backdrop" () in
  backdrop##.onclick :=
    Dom_html.handler (fun _ ->
        dispatch State.Close_lightbox;
        Js._false);
  let frame = div ~cls:"lightbox-frame" () in
  frame##.onclick :=
    Dom_html.handler (fun ev ->
        Dom_html.stopPropagation ev;
        Js._true);
  let img = Dom_html.createImg doc in
  set_classes img "lightbox-img";
  img##.src := Js.string url;
  img##.alt := Js.string alt;
  img##.onclick :=
    Dom_html.handler (fun _ ->
        dispatch State.Close_lightbox;
        Js._false);
  let bar = div ~cls:"lightbox-bar" () in
  let open_a = Dom_html.createA doc in
  set_classes open_a "lightbox-btn";
  open_a##.href := Js.string url;
  open_a##.target := Js.string "_blank";
  set_attr open_a "rel" "noopener noreferrer";
  open_a##.textContent := Js.some (Js.string "Open original ↗");
  let close_b =
    btn ~cls:"lightbox-btn" ~txt:"Close"
      ~on_click:(fun _ -> dispatch State.Close_lightbox)
      ()
  in
  append_all bar [ (open_a :> Dom_html.element Js.t); (close_b :> Dom_html.element Js.t) ];
  append frame img;
  append frame bar;
  append backdrop frame;
  backdrop

let render_streak_modal (st : State.t) dispatch ~key ~label ~as_of =
  let stats = Streak.stats_for_key st.doc ~as_of ~label key in
  let backdrop = div ~cls:"modal-backdrop" () in
  backdrop##.onclick :=
    Dom_html.handler (fun ev ->
        match Js.Opt.to_option ev##.target with
        | Some t when (t :> Dom.node Js.t) == (backdrop :> Dom.node Js.t) ->
            dispatch State.Close_streak_modal;
            Js._false
        | _ -> Js._true);

  let modal = div ~cls:"streak-modal" () in
  let hdr = div ~cls:"streak-hdr" () in
  let hdr_left = div ~cls:"streak-hdr-left" () in
  append hdr_left
    (svg_icon
       ~cls:
         (Printf.sprintf "icon-sm streak-hdr-ico%s"
            (if stats.done_today && stats.current > 0 then " is-lit" else ""))
       Icons.flame);
  append hdr_left (span ~cls:"streak-title" ~txt:stats.label ());
  append hdr hdr_left;
  let close_b =
    btn ~cls:"icon-btn" ~title:"Close (Esc)"
      ~on_click:(fun _ -> dispatch State.Close_streak_modal)
      ()
  in
  append close_b (svg_icon ~cls:"icon-sm" Icons.x_mark);
  append hdr close_b;
  append modal hdr;

  let body = div ~cls:"streak-body" () in

  (* 1. Hero stats grid *)
  let grid = div ~cls:"streak-stats-grid" () in
  let mk_stat ?(accent = false) ~val_txt ~lbl_txt ~sub_txt () =
    let card =
      div
        ~cls:(Printf.sprintf "streak-stat-card%s" (if accent then " is-accent" else ""))
        ()
    in
    append card (div ~cls:"streak-stat-val" ~children:[ text val_txt ] ());
    append card (div ~cls:"streak-stat-lbl" ~children:[ text lbl_txt ] ());
    if sub_txt <> "" then
      append card (div ~cls:"streak-stat-sub" ~children:[ text sub_txt ] ());
    card
  in
  let cur_sub =
    if stats.done_today && stats.current > 0 then "Done today"
    else if stats.current > 0 then "Pending today"
    else "Not started"
  in
  let pct30 = (stats.last_30_done * 100 + 15) / 30 in
  append_all grid
    [
      mk_stat ~accent:(stats.done_today && stats.current > 0)
        ~val_txt:(string_of_int stats.current)
        ~lbl_txt:"Current" ~sub_txt:cur_sub ();
      mk_stat
        ~val_txt:(string_of_int stats.best)
        ~lbl_txt:"Best"
        ~sub_txt:(if stats.best = 1 then "day" else "days")
        ();
      mk_stat
        ~val_txt:(Printf.sprintf "%d%%" pct30)
        ~lbl_txt:"Last 30d"
        ~sub_txt:(Printf.sprintf "%d / 30" stats.last_30_done)
        ();
      mk_stat
        ~val_txt:(string_of_int stats.total_done)
        ~lbl_txt:"All-time"
        ~sub_txt:(if stats.total_done = 1 then "day" else "days")
        ();
    ];
  append body grid;

  (* 2. 14-week calendar heatmap (Sun–Sat columns ending on as_of's week) *)
  let weeks = 14 in
  let end_dow = Date.day_of_week as_of in
  let end_sat = Date.add_days as_of (6 - end_dow) in
  let start_sun = Date.add_days end_sat (-((weeks * 7) - 1)) in

  let hm_sec = div ~cls:"streak-hm-section" () in
  let hm_months = div ~cls:"streak-hm-months" () in
  append hm_months (span ~cls:"streak-hm-wd-spacer" ());
  let prev_month = ref (-1) in
  for w = 0 to weeks - 1 do
    let col_sun = Date.add_days start_sun (w * 7) in
    let col_sat = Date.add_days col_sun 6 in
    let show_d =
      if col_sun.Date.month <> !prev_month then Some col_sun
      else if col_sat.Date.month <> col_sun.Date.month && col_sat.Date.day <= 7
      then Some col_sat
      else None
    in
    let lbl =
      match show_d with
      | Some d when d.Date.month <> !prev_month && Date.compare d as_of <= 0 ->
          prev_month := d.Date.month;
          Date.month_short d.Date.month
      | _ -> ""
    in
    append hm_months (span ~cls:"streak-hm-month-lbl" ~txt:lbl ())
  done;
  append hm_sec hm_months;

  let hm_row = div ~cls:"streak-hm-row" () in
  let wd_col = div ~cls:"streak-hm-wds" () in
  List.iter
    (fun s -> append wd_col (span ~cls:"streak-hm-wd" ~txt:s ()))
    [ ""; "M"; ""; "W"; ""; "F"; "" ];
  append hm_row wd_col;

  let hm_cols = div ~cls:"streak-hm-cols" () in
  for w = 0 to weeks - 1 do
    let col = div ~cls:"streak-hm-col" () in
    for dow = 0 to 6 do
      let d = Date.add_days start_sun ((w * 7) + dow) in
      let is_future = Date.compare d as_of > 0 in
      if is_future then append col (span ~cls:"streak-hm-cell is-future" ())
      else
        let iso = Date.to_iso d in
        let is_done = Doc.StringSet.mem iso stats.done_dates in
        let has_note = Doc.StringSet.mem iso stats.daily_dates in
        let is_today = Date.equal d as_of in
        let cls =
          Printf.sprintf "streak-hm-cell%s%s"
            (if is_done then " is-done"
             else if has_note then " is-missed"
             else " is-empty")
            (if is_today then " is-as-of" else "")
        in
        let status_txt =
          if is_done then "Done"
          else if has_note then "Not done"
          else "No daily note"
        in
        let cell =
          btn ~cls
            ~title:(Printf.sprintf "%s — %s" (Date.format_long d) status_txt)
            ~on_click:(fun _ ->
              dispatch State.Close_streak_modal;
              dispatch (State.Open_daily d))
            ()
        in
        append col cell
    done;
    append hm_cols col
  done;
  append hm_row hm_cols;
  append hm_sec hm_row;
  append body hm_sec;

  (* 3. Footer with best run dates & legend *)
  let foot = div ~cls:"streak-footer" () in
  let fmt_short (d : Date.t) =
    Printf.sprintf "%s %d" (Date.month_short d.Date.month) d.Date.day
  in
  let best_txt =
    match stats.best_range with
    | Some (s, e) when stats.best > 1 ->
        Printf.sprintf "Best run: %s – %s, %d" (fmt_short s) (fmt_short e)
          e.Date.year
    | Some (s, _) ->
        Printf.sprintf "Last done: %s, %d" (fmt_short s) s.Date.year
    | None -> "Check off on a daily note to start"
  in
  append foot (span ~cls:"streak-foot-info" ~txt:best_txt ());
  let legend = div ~cls:"streak-legend" () in
  append legend (span ~cls:"streak-hm-cell is-empty" ());
  append legend (span ~cls:"streak-hm-cell is-missed" ());
  append legend (span ~cls:"streak-hm-cell is-done" ());
  append legend (span ~cls:"streak-legend-lbl" ~txt:"Done" ());
  append foot legend;
  append body foot;

  append modal body;
  append backdrop modal;
  backdrop

let format_relative_time (ts_ms : float) : string * string =
  let diff_s = max 0.0 ((now_ms () -. ts_ms) /. 1000.0) in
  let js_d = new%js Js.date_fromTimeValue (Js.number_of_float ts_ms) in
  let full = Js.to_string js_d##toLocaleString in
  let rel =
    if diff_s < 45.0 then "just now"
    else if diff_s < 3600.0 then
      Printf.sprintf "%dm ago" (max 1 (int_of_float (diff_s /. 60.0)))
    else if diff_s < 86400.0 then
      Printf.sprintf "%dh ago" (int_of_float (diff_s /. 3600.0))
    else
      Printf.sprintf "%s %d"
        (Date.month_short (js_d##getMonth + 1))
        js_d##getDate
  in
  (rel, full)

let text_div ~cls s =
  let d = div ~cls () in
  d##.textContent := Js.some (Js.string s);
  d

let resolve_mcp_url () : string =
  try
    let url_ctor = Js.Unsafe.get Js.Unsafe.global (Js.string "URL") in
    let base_uri : Js.js_string Js.t =
      Js.Unsafe.get doc (Js.string "baseURI")
    in
    let u =
      Js.Unsafe.new_obj url_ctor
        [| Js.Unsafe.inject (Js.string "mcp"); Js.Unsafe.inject base_uri |]
    in
    Js.to_string (Js.Unsafe.get u (Js.string "href"))
  with _ -> "/mcp"

let render_ai_edits_tab (st : State.t) dispatch =
  let body = div ~cls:"ai-edits-body" () in
  if st.agent_edits = [] then (
    let empty = div ~cls:"ai-edits-empty" () in
    append empty (text_div ~cls:"ai-edits-empty-title" "No AI edits yet");
    append empty
      (text_div ~cls:"ai-edits-empty-sub"
         "Edits from Smart Add or connected MCP agents (Gemini, ChatGPT, Claude, Codex, Antigravity) appear here with diffs, jump, and one-click revert.");
    append body empty)
  else (
    let list_el = div ~cls:"ai-edits-list" () in
    List.iter
      (fun (e : Storage.agent_edit) ->
        let card =
          div
            ~cls:
              (Printf.sprintf "ai-edit-item%s%s"
                 (if not e.seen then " is-unseen" else "")
                 (if e.reverted then " is-reverted" else ""))
            ()
        in
        let top = div ~cls:"ai-edit-top" () in
        let meta_left = div ~cls:"ai-edit-meta-left" () in
        append meta_left
          (span
             ~cls:
               (Printf.sprintf "ai-edit-action-pill%s"
                  (if e.reverted then " is-reverted"
                   else if e.tool = "create_blocks" then " is-add"
                   else if e.tool = "archive_block" then " is-archive"
                   else " is-update"))
             ~txt:(if e.reverted then e.action ^ " · Reverted" else e.action)
             ());
        let loc_txt =
          if e.breadcrumb <> "" then
            e.page_title ^ " › " ^ e.breadcrumb
          else e.page_title
        in
        if loc_txt <> "" then
          append meta_left (span ~cls:"ai-edit-loc" ~txt:loc_txt ());
        append top meta_left;
        let rel_t, full_t = format_relative_time e.timestamp in
        let time_el = span ~cls:"ai-edit-time" ~txt:rel_t () in
        time_el##.title := Js.string full_t;
        append top time_el;
        append card top;

        let show_summary =
          e.summary <> ""
          && Some e.summary <> e.after_content
          && Some e.summary <> e.before_content
        in
        if show_summary then
          append card (text_div ~cls:"ai-edit-summary" e.summary);

        let diff_box = div ~cls:"ai-edit-diff" () in
        let has_diff = ref false in
        (match (e.before_content, e.after_content) with
        | Some b, Some a when b <> a ->
            has_diff := true;
            append diff_box (text_div ~cls:"ai-diff-line is-before" ("− " ^ b));
            append diff_box (text_div ~cls:"ai-diff-line is-after" ("+ " ^ a))
        | None, Some a ->
            has_diff := true;
            append diff_box (text_div ~cls:"ai-diff-line is-after" ("+ " ^ a))
        | Some b, None ->
            has_diff := true;
            append diff_box (text_div ~cls:"ai-diff-line is-before" ("− " ^ b))
        | Some b, Some _ ->
            has_diff := true;
            append diff_box (text_div ~cls:"ai-diff-line is-neutral" b)
        | None, None -> ());
        if !has_diff then append card diff_box;

        let actions = div ~cls:"ai-edit-actions" () in
        if e.page_id <> "" && e.block_id <> "" && Option.is_some (Doc.get_block st.doc e.block_id) then (
          let jump_btn =
            btn ~cls:"ai-edit-btn" ~txt:"Jump to item"
              ~on_click:(fun _ ->
                dispatch
                  (State.Jump_to_agent_edit
                     { page_id = e.page_id; block_id = e.block_id }))
              ()
          in
          append actions jump_btn);
        let can_revert =
          (not e.reverted)
          && (((e.tool = "create_blocks" || e.tool = "import_markdown")
              && e.created_block_ids <> [])
             || e.tool = "update_block"
             || e.tool = "move_block"
             || e.tool = "apply_edits"
             || (e.tool = "archive_block" && e.after_archived = Some true))
        in
        if can_revert then (
          let rev_btn =
            btn ~cls:"ai-edit-btn is-revert" ~txt:"Revert"
              ~on_click:(fun _ -> dispatch (State.Revert_agent_edit e.id))
              ()
          in
          append actions rev_btn);
        if actions##.childNodes##.length > 0 then append card actions;
        append list_el card)
      st.agent_edits;
    append body list_el);
  body

let render_ai_smart_add_tab (_st : State.t) dispatch (sa : State.smart_add_state) =
  let body = div ~cls:"smart-add-body" () in

  (* Step 1: Natural-language input row *)
  let input_row = div ~cls:"smart-add-input-row" () in
  let inp = Dom_html.createInput ~_type:(Js.string "text") doc in
  inp##.id := Js.string "smart-add-input";
  inp##.className := Js.string "smart-add-input";
  set_attr inp "autocomplete" "off";
  set_attr inp "aria-autocomplete" "none";
  set_attr inp "data-form-type" "other";
  inp##.placeholder :=
    Js.string
      "Add to Long-Term Todos… (e.g. review draft #today)";
  inp##.value := Js.string sa.input;
  if sa.loading || sa.committing then inp##.disabled := Js._true;
  inp##.oninput :=
    Dom_html.handler (fun _ ->
        dispatch (State.Smart_add_set_input (Js.to_string inp##.value));
        Js._true);
  inp##.onkeydown :=
    Dom_html.handler (fun ev ->
        let k = event_key ev in
        if k = "Enter" && not sa.loading && not sa.committing then (
          Dom.preventDefault ev;
          dispatch State.Smart_add_request_preview;
          Js._false)
        else if k = "Escape" then (
          Dom.preventDefault ev;
          dispatch State.Close_ai_panel;
          Js._false)
        else Js._true);
  append input_row inp;

  let go_btn =
    btn
      ~cls:
        (Printf.sprintf "smart-add-find-btn%s"
           (if Option.is_none sa.preview then " is-primary" else ""))
      ~txt:
        (if sa.loading then "Thinking…"
         else if Option.is_some sa.preview then "Re-classify"
         else "Find spot ↵")
      ~on_click:(fun _ ->
        if not sa.loading && not sa.committing then
          dispatch State.Smart_add_request_preview)
      ()
  in
  if sa.loading || sa.committing then go_btn##.disabled := Js._true;
  append input_row go_btn;
  append body input_row;

  if sa.loading then
    append body
      (text_div ~cls:"smart-add-status"
         "Finding the best category and checking for duplicates…");

  (match sa.error with
  | Some err -> append body (text_div ~cls:"smart-add-error" err)
  | None -> ());

  (* Step 2: 1-step Preview Card *)
  (match sa.preview with
  | None -> ()
  | Some pv ->
      let card = div ~cls:"smart-add-preview-card" () in

      (match pv.sa_duplicate with
      | Some dup ->
          let warn = div ~cls:"smart-add-dup-warn" () in
          let warn_txt = div ~cls:"smart-add-dup-text" () in
          append warn_txt
            (text_div ~cls:"smart-add-dup-title"
               (if dup.dup_note <> "" then "Possible duplicate: " ^ dup.dup_note
                else "Possible duplicate already exists"));
          append warn_txt
            (text_div ~cls:"smart-add-dup-item"
               (Printf.sprintf "%s (%s)" dup.dup_content dup.dup_path));
          append warn warn_txt;
          let jump =
            btn ~cls:"ai-edit-btn" ~txt:"Jump"
              ~on_click:(fun _ ->
                dispatch
                  (State.Jump_to_agent_edit
                     { page_id = pv.sa_page_id; block_id = dup.dup_block_id }))
              ()
          in
          append warn jump;
          append card warn
      | None -> ());

      let dest_sec = div ~cls:"smart-add-field" () in
      append dest_sec (text_div ~cls:"smart-add-label" "Placement in Long-Term Todos");
      let dest_row = div ~cls:"smart-add-dest-row" () in
      let sel = Dom_html.createSelect doc in
      sel##.className := Js.string "smart-add-select";
      let has_selected_in_cats =
        List.exists
          (fun (c : Storage.smart_add_category) ->
            c.cat_block_id = sa.selected_parent_id)
          pv.sa_categories
      in
      let add_opt value label =
        let o = Dom_html.createOption doc in
        o##.value := Js.string value;
        o##.textContent := Js.some (Js.string label);
        if value = sa.selected_parent_id then o##.selected := Js._true;
        append sel o
      in
      if (not has_selected_in_cats) && sa.selected_parent_id <> "" then
        add_opt sa.selected_parent_id (pv.sa_parent_path ^ " (nested under item)");
      List.iter
        (fun (c : Storage.smart_add_category) ->
          add_opt c.cat_block_id c.cat_path)
        pv.sa_categories;
      if pv.sa_categories = [] then add_opt "" pv.sa_page_title;
      sel##.onchange :=
        Dom_html.handler (fun _ ->
            dispatch (State.Smart_add_set_parent (Js.to_string sel##.value));
            Js._true);
      append dest_row sel;
      append dest_sec dest_row;

      let visible_alts =
        List.filter
          (fun (a : Storage.smart_add_alt) ->
            a.alt_block_id <> sa.selected_parent_id)
          pv.sa_alternatives
      in
      if visible_alts <> [] then (
        let alts_row = div ~cls:"smart-add-alts" () in
        append alts_row (span ~cls:"smart-add-alts-lbl" ~txt:"Or:" ());
        List.iter
          (fun (a : Storage.smart_add_alt) ->
            let chip =
              btn ~cls:"smart-add-alt-chip" ~txt:a.alt_path
                ~on_click:(fun _ ->
                  dispatch (State.Smart_add_set_parent a.alt_block_id))
                ()
            in
            append alts_row chip)
          visible_alts;
        append dest_sec alts_row);
      append card dest_sec;

      let item_sec = div ~cls:"smart-add-field" () in
      let item_hdr = div ~cls:"smart-add-item-hdr" () in
      append item_hdr (text_div ~cls:"smart-add-label" "Item to add");
      let has_today = Syntax.has_tag ~tag:"today" sa.edited_content in
      let today_chip =
        btn
          ~cls:
            (Printf.sprintf "block-action-pill %s"
               (if has_today then "is-today-on" else "is-today-off"))
          ~txt:(if has_today then "✓ Today" else "+ Today")
          ~on_click:(fun _ -> dispatch State.Smart_add_toggle_today)
          ()
      in
      append item_hdr today_chip;
      append item_sec item_hdr;

      let edit_inp = Dom_html.createInput ~_type:(Js.string "text") doc in
      edit_inp##.id := Js.string "smart-add-edit-input";
      edit_inp##.className := Js.string "smart-add-edit-input";
      set_attr edit_inp "autocomplete" "off";
      set_attr edit_inp "aria-autocomplete" "none";
      set_attr edit_inp "data-form-type" "other";
      edit_inp##.value := Js.string sa.edited_content;
      if sa.committing then edit_inp##.disabled := Js._true;
      edit_inp##.oninput :=
        Dom_html.handler (fun _ ->
            dispatch (State.Smart_add_set_content (Js.to_string edit_inp##.value));
            Js._true);
      edit_inp##.onkeydown :=
        Dom_html.handler (fun ev ->
            let k = event_key ev in
            if k = "Enter" && not sa.committing then (
              Dom.preventDefault ev;
              dispatch State.Smart_add_commit;
              Js._false)
            else if k = "Escape" then (
              Dom.preventDefault ev;
              dispatch State.Close_ai_panel;
              Js._false)
            else Js._true);
      append item_sec edit_inp;
      append card item_sec;

      if pv.sa_reason <> "" then
        append card (text_div ~cls:"smart-add-reason" pv.sa_reason);

      let foot = div ~cls:"smart-add-footer" () in
      append foot
        (span ~cls:"smart-add-model-hint"
           ~txt:
             (if pv.sa_model <> "" then "via " ^ pv.sa_model
              else "Press Enter to confirm")
           ());
      let foot_btns = div ~cls:"smart-add-footer-btns" () in
      let cancel_btn =
        btn ~cls:"ai-edit-btn" ~txt:"Cancel"
          ~on_click:(fun _ -> dispatch State.Close_ai_panel)
          ()
      in
      let confirm_btn =
        btn ~cls:"smart-add-confirm-btn"
          ~txt:(if sa.committing then "Adding…" else "Add to Todos ↵")
          ~on_click:(fun _ ->
            if not sa.committing then dispatch State.Smart_add_commit)
          ()
      in
      if sa.committing then confirm_btn##.disabled := Js._true;
      append foot_btns cancel_btn;
      append foot_btns confirm_btn;
      append foot foot_btns;
      append card foot;
      append body card);
  body

let render_ai_connect_tab (st : State.t) dispatch =
  let body = div ~cls:"ai-connect-body" () in
  let url = resolve_mcp_url () in
  let raw_tok, has_tok =
    match st.mcp_info with
    | Some info when info.mcp_token <> "" -> (info.mcp_token, true)
    | _ -> ("YOUR_TOKEN", false)
  in
  let display_tok =
    if not has_tok then "<YOUR_TOKEN>"
    else if st.mcp_show_token then raw_tok
    else "••••••••••••"
  in
  let copy_with_toast label text =
    copy_to_clipboard text;
    dispatch (State.Show_toast ("Copied " ^ label))
  in
  let claude_desktop_cfg tok =
    Printf.sprintf
      {|{
  "mcpServers": {
    "cocyrus": {
      "command": "npx",
      "args": [
        "-y",
        "mcp-remote",
        "%s",
        "--header",
        "Authorization: Bearer %s"
      ]
    }
  }
}|}
      url tok
  in
  let json_cfg tok =
    Printf.sprintf
      {|{
  "mcpServers": {
    "cocyrus": {
      "url": "%s",
      "headers": {
        "Authorization": "Bearer %s"
      }
    }
  }
}|}
      url tok
  in
  let gemini_cmd tok =
    Printf.sprintf
      {|gemini mcp add --scope user --transport http --header "Authorization: Bearer %s" cocyrus %s|}
      tok url
  in
  let claude_cmd tok =
    Printf.sprintf
      {|claude mcp add --scope user --transport http cocyrus %s --header "Authorization: Bearer %s"|}
      url tok
  in
  let codex_cmd =
    Printf.sprintf {|codex mcp add cocyrus --url %s|} url
  in

  append body
    (text_div ~cls:"ai-connect-intro"
       "Connect Claude, ChatGPT, or Gemini Web/Mobile by pasting just the MCP URL (OAuth 2.1 one-click approval), or copy a CLI/JSON snippet below for terminal and desktop tools.");

  (* Endpoint URL + Token quick row *)
  let cred_box = div ~cls:"ai-connect-card" () in
  let url_row = div ~cls:"ai-connect-kv" () in
  let url_left = div ~cls:"ai-connect-kv-left" () in
  append url_left (text_div ~cls:"smart-add-label" "MCP Endpoint URL (OAuth 2.1 + Bearer)");
  append url_left (text_div ~cls:"ai-connect-mono" url);
  append url_row url_left;
  append url_row
    (btn ~cls:"smart-add-find-btn is-primary ai-copy-btn" ~txt:"Copy URL"
       ~on_click:(fun _ -> copy_with_toast "MCP URL" url)
       ());
  append cred_box url_row;

  let web_guide = div ~cls:"ai-connect-guide" () in
  web_guide##.textContent :=
    Js.some
      (Js.string
         "Web & Mobile (Claude, ChatGPT, Gemini): open Connectors / Connected Apps → Add custom MCP server → paste the URL above → click Approve in the cocyrus popup (no token needed).");
  append cred_box web_guide;

  let tok_row = div ~cls:"ai-connect-kv" () in
  let tok_left = div ~cls:"ai-connect-kv-left" () in
  append tok_left (text_div ~cls:"smart-add-label" "Static Bearer Token (CLI / Desktop)");
  append tok_left (text_div ~cls:"ai-connect-mono" display_tok);
  append tok_row tok_left;
  let tok_btns = div ~cls:"ai-connect-btns" () in
  if has_tok then
    append tok_btns
      (btn ~cls:"ai-edit-btn"
         ~txt:(if st.mcp_show_token then "Hide" else "Show")
         ~on_click:(fun _ -> dispatch State.Toggle_mcp_show_token)
         ());
  append tok_btns
    (btn ~cls:"ai-edit-btn" ~txt:"Copy Token"
       ~on_click:(fun _ -> copy_with_toast "Bearer token" raw_tok)
       ());
  append tok_row tok_btns;
  append cred_box tok_row;
  append body cred_box;

  (* Connected OAuth apps list (if any) *)
  (match st.mcp_info with
  | Some info when info.mcp_connected_apps <> [] ->
      let apps_card = div ~cls:"ai-connect-card" () in
      append apps_card
        (text_div ~cls:"ai-connect-snip-title" "Connected OAuth Apps");
      List.iter
        (fun (app : Storage.mcp_connected_app) ->
          let row = div ~cls:"ai-connect-kv" () in
          let left = div ~cls:"ai-connect-kv-left" () in
          append left (text_div ~cls:"ai-connect-mono" app.mca_client_name);
          let rel, _ = format_relative_time app.mca_created_at in
          append left
            (text_div ~cls:"ai-connect-snip-sub" ("Connected " ^ rel));
          append row left;
          append row
            (btn ~cls:"ai-edit-btn is-revert" ~txt:"Revoke"
               ~on_click:(fun _ ->
                 dispatch (State.Revoke_mcp_app app.mca_token_id))
               ());
          append apps_card row)
        info.mcp_connected_apps;
      append body apps_card
  | _ -> ());

  (* One-click copy snippet cards *)
  let add_snippet ~title ~subtitle ~display ~copy_text ~copy_label =
    let card = div ~cls:"ai-connect-card" () in
    let top = div ~cls:"ai-connect-snip-hdr" () in
    let left = div ~cls:"ai-connect-kv-left" () in
    append left (text_div ~cls:"ai-connect-snip-title" title);
    if subtitle <> "" then
      append left (text_div ~cls:"ai-connect-snip-sub" subtitle);
    append top left;
    append top
      (btn ~cls:"ai-edit-btn" ~txt:"Copy"
         ~on_click:(fun _ -> copy_with_toast copy_label copy_text)
         ());
    append card top;
    let pre = Dom_html.createPre doc in
    pre##.className := Js.string "ai-connect-pre";
    pre##.textContent := Js.some (Js.string display);
    append card pre;
    append body card
  in

  add_snippet ~title:"Gemini CLI"
    ~subtitle:"Run once in your terminal (adds cocyrus globally)"
    ~display:(gemini_cmd display_tok) ~copy_text:(gemini_cmd raw_tok)
    ~copy_label:"Gemini CLI command";

  add_snippet ~title:"Codex (CLI & App)"
    ~subtitle:"Run once in your terminal (opens browser for 1-click OAuth approval)"
    ~display:codex_cmd ~copy_text:codex_cmd
    ~copy_label:"Codex command";

  add_snippet ~title:"Claude Code"
    ~subtitle:"Run once in your terminal"
    ~display:(claude_cmd display_tok) ~copy_text:(claude_cmd raw_tok)
    ~copy_label:"Claude Code command";

  add_snippet ~title:"Claude Desktop (claude_desktop_config.json)"
    ~subtitle:"Settings → Developer → Edit Config (works even when org Custom Connectors are grayed out; if using nvm, use the full path from `which npx`)"
    ~display:(claude_desktop_cfg display_tok)
    ~copy_text:(claude_desktop_cfg raw_tok)
    ~copy_label:"Claude Desktop config";

  add_snippet ~title:"MCP JSON Config (Remote HTTP)"
    ~subtitle:"Antigravity (~/.gemini/config/mcp_config.json), Cursor"
    ~display:(json_cfg display_tok) ~copy_text:(json_cfg raw_tok)
    ~copy_label:"MCP JSON config";
  body

let render_ai_panel (st : State.t) dispatch =
  let panel = div ~cls:"smart-add-popover ai-hub-popover" () in
  let hdr = div ~cls:"modal-header ai-hub-hdr" () in
  let left = div ~cls:"ai-hub-hdr-left" () in
  append left (svg_icon ~cls:"icon-sm ai-edits-hdr-icon" Icons.sparkles);
  let tabs = div ~cls:"ai-hub-tabs" () in
  let mk_tab (tab : State.ai_tab) label badge_opt =
    let is_active = st.ai_panel_tab = tab in
    let b =
      btn
        ~cls:(Printf.sprintf "ai-hub-tab%s" (if is_active then " is-active" else ""))
        ~on_click:(fun _ -> dispatch (State.Select_ai_tab tab))
        ()
    in
    append b (span ~cls:"ai-hub-tab-lbl" ~txt:label ());
    (match badge_opt with
    | Some (txt, is_unseen) ->
        append b
          (span
             ~cls:
               (Printf.sprintf "ai-hub-tab-badge%s"
                  (if is_unseen then " is-unseen" else ""))
             ~txt ())
    | None -> ());
    append tabs b
  in
  mk_tab State.Ai_smart_add "Smart Add" None;
  let edits_badge =
    if st.agent_edits_unseen > 0 then
      Some (string_of_int st.agent_edits_unseen, true)
    else if st.agent_edits <> [] then
      Some (string_of_int (List.length st.agent_edits), false)
    else None
  in
  mk_tab State.Ai_edits "Edits" edits_badge;
  mk_tab State.Ai_connect "Connect" None;
  append left tabs;
  append hdr left;

  let hdr_actions = div ~cls:"ai-edits-hdr-actions" () in
  if st.ai_panel_tab = State.Ai_edits then (
    let refresh_btn =
      btn ~cls:"icon-btn" ~title:"Refresh edits"
        ~on_click:(fun _ -> dispatch State.Refresh_agent_edits)
        ()
    in
    append refresh_btn (svg_icon ~cls:"icon-xs" Icons.reset);
    append hdr_actions refresh_btn);
  let close_btn =
    btn ~cls:"icon-btn" ~title:"Close (Esc)"
      ~on_click:(fun _ -> dispatch State.Close_ai_panel)
      ()
  in
  append close_btn (svg_icon ~cls:"icon-xs" Icons.x_mark);
  append hdr_actions close_btn;
  append hdr hdr_actions;
  append panel hdr;

  let body =
    match st.ai_panel_tab with
    | State.Ai_smart_add -> render_ai_smart_add_tab st dispatch st.smart_add
    | State.Ai_edits -> render_ai_edits_tab st dispatch
    | State.Ai_connect -> render_ai_connect_tab st dispatch
  in
  append panel body;
  panel

let render_mail_html_modal dispatch ~message_id ~subject ~from_addr =
  let backdrop = div ~cls:"modal-backdrop" () in
  backdrop##.onclick :=
    Dom_html.handler (fun ev ->
        if ev##.target == Js.some (backdrop :> Dom_html.element Js.t) then
          dispatch State.Close_mail_html;
        Js._true);
  let dlg = div ~cls:"modal-dialog mail-html-modal" () in
  let hdr = div ~cls:"modal-header" () in
  let titles = div ~cls:"mail-html-titles" () in
  append titles
    (span ~cls:"modal-title"
       ~txt:(if subject = "" then "(No subject)" else subject)
       ());
  if from_addr <> "" then
    append titles (span ~cls:"mail-html-from" ~txt:from_addr ());
  append hdr titles;
  let close_b =
    btn ~cls:"icon-btn" ~title:"Close (Esc)"
      ~on_click:(fun _ -> dispatch State.Close_mail_html)
      ()
  in
  append close_b (svg_icon ~cls:"icon-xs" Icons.x_mark);
  append hdr close_b;
  append dlg hdr;

  let iframe = Dom_html.createIframe doc in
  set_classes iframe "mail-html-frame";
  set_attr iframe "sandbox" "allow-same-origin";
  set_attr iframe "referrerpolicy" "no-referrer";
  iframe##.src := Js.string ("api/mail/message/" ^ message_id ^ "/html");
  append dlg iframe;
  append backdrop dlg;
  backdrop

let render_overlays (st : State.t) dispatch =
  let frag = div ~cls:"overlays-root" () in
  if st.cmd_palette_open then append frag (render_cmd_palette st dispatch);
  if st.shortcuts_open then append frag (render_shortcuts_modal dispatch);
  if st.ai_panel_open then append frag (render_ai_panel st dispatch);
  (match st.snooze_picker with
  | Some sp -> append frag (render_snooze_picker_modal st dispatch sp)
  | None -> ());
  (match st.lightbox_image with
  | Some (url, alt) -> append frag (render_lightbox_modal dispatch ~url ~alt)
  | None -> ());
  (match st.streak_modal with
  | Some (key, label, as_of) ->
      append frag (render_streak_modal st dispatch ~key ~label ~as_of)
  | None -> ());
  (match st.mail_html_modal with
  | Some (message_id, subject, from_addr) ->
      append frag
        (render_mail_html_modal dispatch ~message_id ~subject ~from_addr)
  | None -> ());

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

  (* Subtle toast (with Undo button during 5-second email Undo Send window) *)
  (match st.toast with
  | Some msg ->
      let t = div ~cls:"toast-pill" () in
      append t (span ~txt:msg ());
      (match st.pending_send with
      | Some _ ->
          let undo_b =
            btn ~cls:"toast-undo-btn" ~txt:"Undo"
              ~on_click:(fun ev ->
                Dom_html.stopPropagation ev;
                dispatch State.Mail_cancel_pending_send)
              ()
          in
          append t undo_b
      | None -> ());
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
        (mk_btn ~title:"Snooze selected items (Alt+S)" "Snooze"
           State.Selection_snooze);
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
