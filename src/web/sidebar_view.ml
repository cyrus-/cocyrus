(* Left Navigation Rail + Minimal Right Split Pane (Long-Term Todos & Reference Tabs). *)

open Js_of_ocaml
open Cocyrus_core
open Dom_util

let render_mini_calendar (st : State.t) dispatch =
  let box = div ~cls:"mini-cal" () in
  let hdr = div ~cls:"mini-cal-header" () in
  let prev_y, prev_m = Date.prev_month ~year:st.cal_year ~month:st.cal_month in
  let next_y, next_m = Date.next_month ~year:st.cal_year ~month:st.cal_month in
  let prev_b =
    btn ~cls:"mini-cal-nav" ~title:"Previous month"
      ~on_click:(fun _ -> dispatch (State.Calendar_month (prev_y, prev_m)))
      ()
  in
  append prev_b (svg_icon ~cls:"icon-xxs" Icons.chevron_left);
  let title =
    span ~cls:"mini-cal-title"
      ~txt:(Date.format_month_year ~year:st.cal_year ~month:st.cal_month)
      ()
  in
  let next_b =
    btn ~cls:"mini-cal-nav" ~title:"Next month"
      ~on_click:(fun _ -> dispatch (State.Calendar_month (next_y, next_m)))
      ()
  in
  append next_b (svg_icon ~cls:"icon-xxs" Icons.chevron_right);
  append hdr prev_b;
  append hdr title;
  append hdr next_b;
  append box hdr;

  let weekdays = div ~cls:"mini-cal-weekdays" () in
  List.iter
    (fun w -> append weekdays (span ~cls:"mini-cal-wd" ~txt:w ()))
    [ "S"; "M"; "T"; "W"; "T"; "F"; "S" ];
  append box weekdays;

  let active_daily_iso =
    match st.main_view with
    | State.Page_view { page_id; _ } -> (
        match Doc.get_page st.doc page_id with
        | Some { kind = Doc.Daily iso; _ } -> Some iso
        | _ -> None)
    | _ -> None
  in
  let dates_with_notes = Doc.daily_dates_with_content st.doc in
  let grid = div ~cls:"mini-cal-grid" () in
  List.iter
    (fun (d, in_month) ->
      let iso = Date.to_iso d in
      let is_today = Date.equal d st.today in
      let is_selected = active_daily_iso = Some iso in
      let has_note = Doc.StringSet.mem iso dates_with_notes in
      let cell =
        btn
          ~cls:
            (Printf.sprintf "mini-cal-day%s%s%s%s"
               (if not in_month then " is-outside" else "")
               (if is_today then " is-today" else "")
               (if is_selected then " is-selected" else "")
               (if has_note then " has-note" else ""))
          ~title:(Date.format_long d)
          ~on_click:(fun _ -> dispatch (State.Open_daily d))
          ()
      in
      append cell (span ~txt:(string_of_int d.Date.day) ());
      if has_note then append cell (span ~cls:"mini-cal-dot" ());
      append grid cell)
    (Date.month_calendar_grid ~year:st.cal_year ~month:st.cal_month);
  append box grid;
  box

let render_left_rail (st : State.t) dispatch =
  let rail =
    div
      ~cls:
        (Printf.sprintf "left-rail%s"
           (if st.left_open then "" else " is-collapsed"))
      ()
  in
  if not st.left_open then rail
  else (
    let nav = div ~cls:"rail-nav" () in
    let today_pid = State.current_today_page_id st in
    let today_stats =
      Query.page_stats ~now_ms:(now_ms ()) st.doc ~today:st.today today_pid
    in
    let is_today_active =
      match st.main_view with
      | State.Page_view { page_id; _ } -> page_id = today_pid
      | _ -> false
    in
    let today_btn =
      btn
        ~cls:(Printf.sprintf "rail-item%s" (if is_today_active then " is-active" else ""))
        ~on_click:(fun _ -> dispatch (State.Open_daily (today_date ())))
        ()
    in
    append today_btn (svg_icon ~cls:"icon-sm" Icons.calendar);
    append today_btn (span ~cls:"rail-item-label" ~txt:"Today" ());
    if today_stats.todos_open > 0 then
      append today_btn
        (span ~cls:"rail-count-badge"
           ~txt:(string_of_int today_stats.todos_open)
           ());
    append nav today_btn;

    let is_inbox_active =
      match st.main_view with
      | State.Page_view { page_id; _ } -> page_id = Doc.inbox_page_id
      | _ -> false
    in
    let inbox_unread = Doc.inbox_unread_count ~now_ms:(now_ms ()) st.doc in
    let inbox_btn =
      btn
        ~cls:(Printf.sprintf "rail-item%s" (if is_inbox_active then " is-active" else ""))
        ~on_click:(fun _ -> dispatch State.Open_inbox)
        ()
    in
    append inbox_btn (svg_icon ~cls:"icon-sm" Icons.mail);
    append inbox_btn (span ~cls:"rail-item-label" ~txt:"Inbox" ());
    if inbox_unread > 0 then
      append inbox_btn
        (span ~cls:"rail-count-badge is-mail-badge"
           ~txt:(string_of_int inbox_unread)
           ());
    append nav inbox_btn;

    let all_active = st.main_view = State.All_pages_view in
    let all_btn =
      btn
        ~cls:(Printf.sprintf "rail-item%s" (if all_active then " is-active" else ""))
        ~on_click:(fun _ -> dispatch State.Open_all_pages)
        ()
    in
    append all_btn (svg_icon ~cls:"icon-sm" Icons.layers);
    append all_btn (span ~cls:"rail-item-label" ~txt:"All Pages" ());
    append all_btn
      (span ~cls:"rail-count-muted"
         ~txt:(string_of_int (Doc.StringMap.cardinal st.doc.pages))
         ());
    append nav all_btn;

    let tmpl_active =
      match st.main_view with State.Templates_view _ -> true | _ -> false
    in
    let tmpl_btn =
      btn
        ~cls:(Printf.sprintf "rail-item%s" (if tmpl_active then " is-active" else ""))
        ~on_click:(fun _ -> dispatch State.Open_templates)
        ()
    in
    append tmpl_btn (svg_icon ~cls:"icon-sm" Icons.sparkles);
    append tmpl_btn (span ~cls:"rail-item-label" ~txt:"Templates" ());
    append nav tmpl_btn;
    append rail nav;

    append rail (render_mini_calendar st dispatch);

    let pinned = Doc.pinned_pages st.doc in
    let sec = div ~cls:"rail-section" () in
    let sec_hdr = div ~cls:"rail-section-title" () in
    sec_hdr##.textContent := Js.some (Js.string "Pinned Pages");
    append sec sec_hdr;
    let active_pid =
      match st.main_view with
      | State.Page_view { page_id; _ } -> Some page_id
      | _ -> None
    in
    List.iter
      (fun (p : Doc.page) ->
        let is_todos = p.id = st.doc.settings.backlog_page_id in
        let item =
          btn
            ~cls:
              (Printf.sprintf "rail-page-item%s"
                 (if active_pid = Some p.id then " is-active" else ""))
            ~title:"Click to open · Shift+Click to open in right sidebar"
            ~on_click:(fun ev ->
              let shift = Js.to_bool ev##.shiftKey in
              if shift then (
                if not st.right_open then dispatch State.Toggle_right_pane;
                dispatch (State.Select_right_tab p.id))
              else dispatch (State.Open_page { page_id = p.id; zoom = None }))
            ()
        in
        append item
          (svg_icon ~cls:"icon-xs rail-page-ico"
             (if is_todos then Icons.list_checks else Icons.file_text));
        append item (span ~cls:"rail-item-label" ~txt:p.title ());
        append sec item)
      pinned;
    append rail sec;

    let spacer = div ~cls:"rail-spacer" () in
    append rail spacer;

    let footer = div ~cls:"rail-footer" () in
    let dot_cls, sync_txt =
      match st.sync_status with
      | Storage.Dev_local -> ("sync-dot is-dev", "Dev Sandbox · localStorage")
      | Storage.Prod_connecting -> ("sync-dot is-connecting", "Automerge · Connecting…")
      | Storage.Prod_auth_required -> ("sync-dot is-offline", "Sign-in required")
      | Storage.Prod_synced -> ("sync-dot is-synced", "Automerge · Live")
      | Storage.Prod_offline _ -> ("sync-dot is-offline", "Automerge · Offline")
    in
    let sync_note = div ~cls:"rail-sync-pill" () in
    append sync_note (span ~cls:dot_cls ());
    append sync_note (span ~cls:"sync-label" ~txt:sync_txt ());
    append footer sync_note;

    let tools = div ~cls:"rail-footer-tools" () in
    let theme_btn =
      btn ~cls:"icon-btn"
        ~title:
          (match st.theme with
          | `Light -> "Switch to Dark theme"
          | `Dark -> "Switch to Warm Paper Light theme")
        ~on_click:(fun _ -> dispatch State.Toggle_theme)
        ()
    in
    append theme_btn
      (svg_icon ~cls:"icon-xs"
         (match st.theme with `Light -> Icons.moon | `Dark -> Icons.sun));

    let exp_btn =
      btn ~cls:"icon-btn" ~title:"Export graph as JSON backup"
        ~on_click:(fun _ -> dispatch State.Export_json)
        ()
    in
    append exp_btn (svg_icon ~cls:"icon-xs" Icons.download);

    let imp_btn =
      btn ~cls:"icon-btn" ~title:"Import JSON backup"
        ~on_click:(fun _ -> dispatch State.Import_json)
        ()
    in
    append imp_btn (svg_icon ~cls:"icon-xs" Icons.upload);

    let help_btn =
      btn ~cls:"icon-btn" ~title:"Keyboard shortcuts (?)"
        ~on_click:(fun _ -> dispatch State.Toggle_shortcuts)
        ()
    in
    append help_btn (svg_icon ~cls:"icon-xs" Icons.keyboard);

    append_all tools [ theme_btn; exp_btn; imp_btn; help_btn ];
    append footer tools;
    append rail footer;
    rail)

(* Draggable split-pane resize handle (supports mouse, touch finger, and stylus via Pointer Events) *)
let attach_resize_handler (handle : Dom_html.divElement Js.t)
    (pane : Dom_html.divElement Js.t) (st : State.t) dispatch =
  ignore
    (Dom_html.addEventListener handle (Dom.Event.make "pointerdown")
       (Dom_html.handler (fun ev ->
            Dom.preventDefault ev;
            Dom_html.stopPropagation ev;
            let pid : int = Js.Unsafe.get ev (Js.string "pointerId") in
            (try
               ignore
                 (Js.Unsafe.meth_call handle "setPointerCapture"
                    [| Js.Unsafe.inject pid |])
             with _ -> ());
            let client_x e =
              int_of_float
                (Js.float_of_number (Js.Unsafe.get e (Js.string "clientX")))
            in
            let start_x = client_x ev in
            let rendered_w = pane##.offsetWidth in
            let start_w = if rendered_w > 0 then rendered_w else st.right_width in
            let latest_w = ref start_w in
            let body = doc##.body in
            set_attr body "data-resizing" "true";
            handle##.classList##add (Js.string "is-dragging");
            let move_id = ref None in
            let up_id = ref None in
            let cancel_id = ref None in
            let cleanup () =
              body##removeAttribute (Js.string "data-resizing");
              handle##.classList##remove (Js.string "is-dragging");
              (try
                 ignore
                   (Js.Unsafe.meth_call handle "releasePointerCapture"
                      [| Js.Unsafe.inject pid |])
               with _ -> ());
              (match !move_id with
              | Some id -> Dom_html.removeEventListener id
              | None -> ());
              (match !up_id with
              | Some id -> Dom_html.removeEventListener id
              | None -> ());
              (match !cancel_id with
              | Some id -> Dom_html.removeEventListener id
              | None -> ());
              move_id := None;
              up_id := None;
              cancel_id := None
            in
            let on_end _ =
              cleanup ();
              dispatch (State.Set_right_width !latest_w);
              Js._true
            in
            move_id :=
              Some
                (Dom_html.addEventListener win (Dom.Event.make "pointermove")
                   (Dom_html.handler (fun mev ->
                        Dom.preventDefault mev;
                        let dx = start_x - client_x mev in
                        let max_w =
                          max 240 (Dom_html.window##.innerWidth - 220)
                        in
                        let w = max 180 (min max_w (start_w + dx)) in
                        latest_w := w;
                        pane##.style##.width :=
                          Js.string (Printf.sprintf "%dpx" w);
                        Js._false))
                   Js._false);
            up_id :=
              Some
                (Dom_html.addEventListener win (Dom.Event.make "pointerup")
                   (Dom_html.handler on_end) Js._false);
            cancel_id :=
              Some
                (Dom_html.addEventListener win
                   (Dom.Event.make "pointercancel") (Dom_html.handler on_end)
                   Js._false);
            Js._false))
       Js._false)

let render_right_pane (st : State.t) dispatch =
  let wrap =
    div
      ~cls:
        (Printf.sprintf "right-pane%s"
           (if st.right_open then "" else " is-collapsed"))
      ()
  in
  if not st.right_open then wrap
  else (
    wrap##.style##.width := Js.string (Printf.sprintf "%dpx" st.right_width);

    let handle = div ~cls:"split-resize-handle" () in
    handle##.title := Js.string "Drag to resize split pane";
    attach_resize_handler handle wrap st dispatch;
    append wrap handle;

    let inner = div ~cls:"right-pane-inner" () in

    (* Only show the right tab bar if extra reference tabs are open; Long-Term
       Todos on its own renders flush at the top with zero extra tab chrome. *)
    let todos_id = st.doc.settings.backlog_page_id in
    let show_tabbar =
      List.length st.right_tabs > 1 || st.right_active_tab <> todos_id
    in
    if show_tabbar then (
      let tabbar = div ~cls:"right-tabbar" () in
      List.iter
        (fun pid ->
          match Doc.get_page st.doc pid with
          | None -> ()
          | Some page ->
              let is_active = st.right_active_tab = pid in
              let is_todos = pid = todos_id in
              let tab =
                div
                  ~cls:
                    (Printf.sprintf "right-tab%s"
                       (if is_active then " is-active" else ""))
                  ()
              in
              tab##.onclick :=
                Dom_html.handler (fun _ ->
                    dispatch (State.Select_right_tab pid);
                    Js._false);
              if is_todos then
                append tab (svg_icon ~cls:"icon-xs tab-ico" Icons.list_checks);
              append tab (span ~cls:"right-tab-label" ~txt:page.title ());
              if is_todos then (
                let stats = Doc.page_stats ~now_ms:(now_ms ()) st.doc todos_id in
                append tab
                  (span ~cls:"tab-count" ~txt:(string_of_int stats.todos_open) ()))
              else (
                let close_b =
                  btn ~cls:"tab-close" ~title:"Close sidebar tab"
                    ~on_click:(fun ev ->
                      Dom_html.stopPropagation ev;
                      dispatch (State.Close_right_tab pid))
                    ()
                in
                append close_b (svg_icon ~cls:"icon-xxs" Icons.x_mark);
                append tab close_b);
              append tabbar tab)
        st.right_tabs;

      let open_main_btn =
        btn ~cls:"icon-btn right-tab-action" ~title:"Open this page in main pane"
          ~on_click:(fun _ ->
            dispatch
              (State.Open_page { page_id = st.right_active_tab; zoom = None }))
          ()
      in
      append open_main_btn (svg_icon ~cls:"icon-xs" Icons.external_link);
      append tabbar open_main_btn;
      append inner tabbar);

    (* Clean outliner body directly at top of right pane *)
    let active_pid = st.right_active_tab in
    let body = div ~cls:"right-pane-body" () in
    body##.id := Js.string "right-pane-scroll";
    (match Doc.get_page st.doc active_pid with
    | None -> ()
    | Some page ->
        let is_daily =
          match page.kind with Doc.Daily _ -> true | _ -> false
        in
        let opts : Outliner_view.pane_opts =
          {
            pane = State.Right_pane;
            page_id = page.id;
            zoom_block_id = None;
            is_daily_note = is_daily;
            is_template = page.kind = Doc.Template;
          }
        in
        append body (Outliner_view.render_tree st dispatch opts page.children));
    append inner body;
    append wrap inner;
    wrap)
