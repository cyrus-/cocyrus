(* Persistent top Pomodoro Focus Bar + zero-jank 1-second live DOM ticker. *)

open Js_of_ocaml
open Cocyrus_core
open Dom_util

let ring_circumference = 2.0 *. Float.pi *. 10.0 (* r = 10 *)

let progress_offset (p : State.pomo_runtime) =
  let total = max 1 p.total_secs in
  let frac = float_of_int (max 0 p.remaining_secs) /. float_of_int total in
  ring_circumference *. (1.0 -. frac)

let mode_label = function
  | State.Focus -> "Focus"
  | State.Short_break -> "Short Break"
  | State.Long_break -> "Long Break"

let sync_document_title (st : State.t) =
  if st.pomo.running then
    let t = format_mm_ss st.pomo.remaining_secs in
    let lbl = State.active_pomo_label st in
    doc##.title := Js.string (Printf.sprintf "%s · %s — cocyrus" t lbl)
  else doc##.title := Js.string "cocyrus"

(* Lightweight in-place DOM update every second while running — NEVER rebuilds the outliner! *)
let update_live_tick_dom (st : State.t) =
  sync_document_title st;
  let time_str = format_mm_ss st.pomo.remaining_secs in
  (* 1. Update top bar time & SVG progress ring *)
  (match Js.Opt.to_option (doc##getElementById (Js.string "pomo-bar-time")) with
  | Some el -> el##.textContent := Js.some (Js.string time_str)
  | None -> ());
  (match Js.Opt.to_option (doc##getElementById (Js.string "pomo-ring-fg")) with
  | Some el ->
      el##setAttribute (Js.string "stroke-dashoffset")
        (Js.string (Printf.sprintf "%.2f" (progress_offset st.pomo)))
  | None -> ());
  (* 2. Update any inline block Pomodoro pills bound to the active block *)
  match st.pomo.active_block_id with
  | Some bid when st.pomo.mode = State.Focus ->
      let sel = Printf.sprintf {|[data-pomo-time="%s"]|} bid in
      let nodes = doc##querySelectorAll (Js.string sel) in
      for i = 0 to nodes##.length - 1 do
        match Js.Opt.to_option (nodes##item i) with
        | Some el -> el##.textContent := Js.some (Js.string time_str)
        | None -> ()
      done
  | _ -> ()

let render_progress_ring (p : State.pomo_runtime) =
  let offset = progress_offset p in
  let svg_markup =
    Printf.sprintf
      {|<svg class="pomo-ring" viewBox="0 0 24 24">
          <circle class="pomo-ring-bg" cx="12" cy="12" r="10" fill="none" stroke-width="2.4"/>
          <circle id="pomo-ring-fg" class="pomo-ring-fg" cx="12" cy="12" r="10" fill="none" stroke-width="2.4"
            stroke-dasharray="%.2f" stroke-dashoffset="%.2f" transform="rotate(-90 12 12)"/>
        </svg>|}
      ring_circumference offset
  in
  svg_icon ~cls:"pomo-ring-wrap" svg_markup

let render (st : State.t) dispatch =
  let p = st.pomo in
  let is_engaged = State.is_pomo_active p in
  let bar =
    div
      ~cls:
        (Printf.sprintf "topbar%s%s"
           (if is_engaged then " pomo-engaged" else "")
           (if p.running then " pomo-running" else ""))
      ()
  in

  (* Left section: sidebar toggle + cocyrus brand + subtle sync dot *)
  let left = div ~cls:"topbar-left" () in
  let left_toggle =
    btn ~cls:"icon-btn"
      ~title:(if st.left_open then "Hide navigation sidebar" else "Show navigation sidebar")
      ~on_click:(fun _ -> dispatch State.Toggle_left_pane)
      ()
  in
  append left_toggle (svg_icon ~cls:"icon-sm" Icons.sidebar_left);
  append left left_toggle;

  let brand_btn =
    btn ~cls:"topbar-brand" ~title:"Go to Today"
      ~on_click:(fun _ -> dispatch (State.Open_daily (today_date ())))
      ()
  in
  let logo = span ~cls:"brand-mark" () in
  logo##.innerHTML :=
    Js.string
      {|<svg viewBox="0 0 24 24" fill="none"><circle cx="9" cy="12" r="5.5" stroke="currentColor" stroke-width="2.2"/><circle cx="15.5" cy="12" r="5.5" stroke="var(--accent)" stroke-width="2.2"/></svg>|};
  append brand_btn logo;
  append brand_btn (span ~cls:"topbar-brand-name" ~txt:"cocyrus" ());
  append left brand_btn;

  (* Inbox icon with unread indicator on the left (where sync dot used to sit) *)
  let is_inbox_active =
    match st.main_view with
    | State.Page_view { page_id; _ } -> page_id = Doc.inbox_page_id
    | _ -> false
  in
  let inbox_unread = Doc.inbox_unread_count ~now_ms:(now_ms ()) st.doc in
  let inbox_btn =
    btn
      ~cls:
        (Printf.sprintf "icon-btn topbar-inbox-btn%s%s"
           (if is_inbox_active then " is-active" else "")
           (if inbox_unread > 0 then " has-unread" else ""))
      ~title:
        (if inbox_unread > 0 then
           Printf.sprintf "Inbox · %d unread" inbox_unread
         else "Inbox")
      ~on_click:(fun _ -> dispatch State.Open_inbox)
      ()
  in
  append inbox_btn (svg_icon ~cls:"icon-sm" Icons.mail);
  if inbox_unread > 0 then
    append inbox_btn
      (span ~cls:"topbar-inbox-badge"
         ~txt:(if inbox_unread > 99 then "99+" else string_of_int inbox_unread)
         ());
  append left inbox_btn;

  append bar left;

  (* Center section: Pomodoro Focus Dock *)
  let center = div ~cls:"topbar-center" () in
  if is_engaged then (
    let dock =
      div
        ~cls:
          (Printf.sprintf "pomo-dock%s%s"
             (if p.running then " is-running" else "")
             (match p.mode with
             | State.Focus -> " mode-focus"
             | State.Short_break | State.Long_break -> " mode-break"))
        ()
    in
    append dock (render_progress_ring p);

    let time_el =
      span ~cls:"pomo-dock-time" ~txt:(format_mm_ss p.remaining_secs) ()
    in
    time_el##.id := Js.string "pomo-bar-time";
    append dock time_el;

    (* Mode pills *)
    let mode_btn =
      btn ~cls:"pomo-mode-pill"
        ~title:"Switch between Focus / Short Break / Long Break"
        ~txt:(mode_label p.mode)
        ~on_click:(fun _ ->
          let next =
            match p.mode with
            | State.Focus -> State.Short_break
            | State.Short_break -> State.Long_break
            | State.Long_break -> State.Focus
          in
          dispatch (State.Pomo_switch_mode next);
          dispatch State.Pomo_play_pause)
        ()
    in
    append dock mode_btn;

    let label_btn =
      btn ~cls:"pomo-dock-label"
        ~title:"Jump to focused block"
        ~txt:(State.active_pomo_label st)
        ~on_click:(fun _ -> dispatch State.Pomo_jump_to_block)
        ()
    in
    append dock label_btn;

    let play_btn =
      btn ~cls:"pomo-ctrl-btn is-primary"
        ~title:(if p.running then "Pause timer" else "Start timer")
        ~on_click:(fun _ -> dispatch State.Pomo_play_pause)
        ()
    in
    append play_btn
      (svg_icon ~cls:"icon-xs" (if p.running then Icons.pause else Icons.play));
    append dock play_btn;

    let plus5 =
      btn ~cls:"pomo-ctrl-btn" ~title:"Add 5 minutes" ~txt:"+5m"
        ~on_click:(fun _ -> dispatch State.Pomo_add_five)
        ()
    in
    append dock plus5;

    let reset_btn =
      btn ~cls:"pomo-ctrl-btn" ~title:"Reset timer"
        ~on_click:(fun _ -> dispatch State.Pomo_reset)
        ()
    in
    append reset_btn (svg_icon ~cls:"icon-xs" Icons.reset);
    append dock reset_btn;

    if p.mode = State.Focus then (
      let done_btn =
        btn ~cls:"pomo-ctrl-btn is-finish"
          ~title:"Finish Pomodoro & log completion (Shift+Click to also check off task)"
          ~on_click:(fun ev ->
            let check_todo = Js.to_bool ev##.shiftKey in
            dispatch (State.Pomo_finish_now { check_todo }))
          ()
      in
      append done_btn (svg_icon ~cls:"icon-xs" Icons.check);
      append dock done_btn);

    let mute_btn =
      btn ~cls:"pomo-ctrl-btn"
        ~title:(if p.muted then "Unmute chime" else "Mute chime")
        ~on_click:(fun _ -> dispatch State.Pomo_toggle_mute)
        ()
    in
    append mute_btn
      (svg_icon ~cls:"icon-xs"
         (if p.muted then Icons.volume_off else Icons.volume_on));
    append dock mute_btn;

    let close_btn =
      btn ~cls:"pomo-ctrl-btn" ~title:"Dismiss timer bar"
        ~on_click:(fun _ -> dispatch State.Pomo_dismiss)
        ()
    in
    append close_btn (svg_icon ~cls:"icon-xs" Icons.x_mark);
    append dock close_btn;

    append center dock);
  append bar center;

  (* Right section: Sync indicator (leftmost) + AI Hub / Quick Add (+) + Theme + Search + Todos *)
  let right = div ~cls:"topbar-right" () in
  (match st.sync_status with
  | Storage.Dev_local ->
      let dev_badge = span ~cls:"sync-dev-badge" ~txt:"DEV" () in
      dev_badge##.title :=
        Js.string "Dev sandbox (localStorage only — isolated from ~/cocyrus-data)";
      append right dev_badge
  | Storage.Prod_connecting | Storage.Prod_auth_required ->
      let sync_btn =
        btn ~cls:"sync-dot-btn is-connecting"
          ~title:"Connecting to Automerge sync server…"
          ~on_click:(fun _ -> ())
          ()
      in
      append sync_btn (span ~cls:"sync-dot" ());
      append right sync_btn
  | Storage.Prod_synced ->
      let sync_btn =
        btn ~cls:"sync-dot-btn is-synced"
          ~title:"Synced via Automerge · ~/cocyrus-data · Click to backup & push now"
          ~on_click:(fun _ -> dispatch State.Trigger_backup)
          ()
      in
      sync_btn##.onmousedown :=
        Dom_html.handler (fun ev ->
            Dom.preventDefault ev;
            Js._false);
      append sync_btn (span ~cls:"sync-dot" ());
      append right sync_btn
  | Storage.Prod_offline err ->
      let sync_btn =
        btn ~cls:"sync-dot-btn is-offline"
          ~title:("Offline (saving locally in IndexedDB) · " ^ err)
          ~on_click:(fun _ -> dispatch State.Trigger_backup)
          ()
      in
      append sync_btn (span ~cls:"sync-dot" ());
      append right sync_btn);

  if st.sync_status <> Storage.Dev_local || st.agent_edits <> [] then (
    let ai_split =
      div
        ~cls:
          (Printf.sprintf "topbar-ai-split%s%s"
             (if st.ai_panel_open then " is-active" else "")
             (if st.agent_edits_unseen > 0 then " has-unseen" else ""))
        ()
    in
    let ai_btn =
      btn
        ~cls:
          (Printf.sprintf "topbar-ai-main ai-hub-btn%s"
             (if st.ai_panel_open && st.ai_panel_tab <> State.Ai_smart_add then
                " is-seg-active"
              else ""))
        ~title:
          (if st.agent_edits_unseen > 0 then
             Printf.sprintf "AI Hub (⌘J) · %d new agent edit%s"
               st.agent_edits_unseen
               (if st.agent_edits_unseen = 1 then "" else "s")
           else "AI Hub — Smart Add, Recent Edits & MCP Connect (⌘J)")
        ~on_click:(fun _ -> dispatch (State.Toggle_ai_panel None))
        ()
    in
    append ai_btn (svg_icon ~cls:"icon-xs" Icons.sparkles);
    append ai_btn (span ~cls:"topbar-btn-label" ~txt:"AI" ());
    if st.agent_edits_unseen > 0 then
      append ai_btn
        (span ~cls:"ai-edits-badge"
           ~txt:(string_of_int st.agent_edits_unseen)
           ())
    else append ai_btn (span ~cls:"kbd-hint" ~txt:"⌘J" ());
    let quick_add_btn =
      btn
        ~cls:
          (Printf.sprintf "topbar-ai-plus%s"
             (if st.ai_panel_open && st.ai_panel_tab = State.Ai_smart_add then
                " is-seg-active"
              else ""))
        ~title:"Quick Add item with AI (⌘J)"
        ~on_click:(fun _ ->
          dispatch (State.Toggle_ai_panel (Some State.Ai_smart_add)))
        ()
    in
    append quick_add_btn (svg_icon ~cls:"icon-xs" Icons.plus);
    append_all ai_split [ ai_btn; quick_add_btn ];
    append right ai_split);
  let theme_btn =
    btn ~cls:"icon-btn"
      ~title:
        (match st.theme with
        | `Light -> "Switch to Dark Mode"
        | `Dark -> "Switch to Light Mode")
      ~on_click:(fun _ -> dispatch State.Toggle_theme)
      ()
  in
  theme_btn##.id := Js.string "topbar-theme-btn";
  theme_btn##.onmousedown :=
    Dom_html.handler (fun ev ->
        Dom.preventDefault ev;
        Js._false);
  append theme_btn
    (svg_icon ~cls:"icon-xs"
       (match st.theme with `Light -> Icons.moon | `Dark -> Icons.sun));
  append right theme_btn;

  let cmd_btn =
    btn ~cls:"topbar-pill-btn" ~title:"Search & Quick Switcher (⌘K)"
      ~on_click:(fun _ -> dispatch State.Toggle_cmd_palette)
      ()
  in
  append cmd_btn (svg_icon ~cls:"icon-xs" Icons.search);
  append cmd_btn (span ~cls:"topbar-btn-label" ~txt:"Search" ());
  append cmd_btn (span ~cls:"kbd-hint" ~txt:"⌘K" ());
  append right cmd_btn;

  let todos_toggle =
    btn
      ~cls:
        (Printf.sprintf "topbar-pill-btn%s"
           (if st.right_open then " is-active" else ""))
      ~title:"Toggle Long-Term Todos pane (⌘\\)"
      ~on_click:(fun _ -> dispatch State.Toggle_right_pane)
      ()
  in
  append todos_toggle (svg_icon ~cls:"icon-xs" Icons.sidebar_right);
  append todos_toggle (span ~cls:"topbar-btn-label" ~txt:"Todos" ());
  append right todos_toggle;

  append bar right;
  bar
