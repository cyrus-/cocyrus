(* Application UI state, Pomodoro runtime, and Action definitions. *)

open Cocyrus_core

type pane_id =
  | Main_pane
  | Right_pane

type main_view =
  | Page_view of {
      page_id : Doc.page_id;
      zoom_block_id : Doc.block_id option;
    }
  | All_pages_view
  | Templates_view of { selected_template_id : Doc.page_id option }

type edit_mode =
  | Wysiwyg
  | Raw

type caret_pos =
  [ `Start
  | `End
  | `Pos of int
  | `Point of float * float
  | `Range of int * int
  ]

type focus_state = {
  pane : pane_id;
  embed_host : Doc.block_id option;
  block_id : Doc.block_id;
  mode : edit_mode;
  caret : caret_pos;
}

type block_selection = {
  pane : pane_id;
  embed_host : Doc.block_id option;
  page_id : Doc.page_id;
  zoom : Doc.block_id option;
  anchor_id : Doc.block_id;
  head_id : Doc.block_id;
  block_ids : Doc.block_id list;
}

type pomo_mode = Doc.pomo_mode =
  | Focus
  | Short_break
  | Long_break

type pomo_runtime = {
  mutable active_block_id : Doc.block_id option;
  mutable mode : pomo_mode;
  mutable total_secs : int;
  mutable remaining_secs : int;
  mutable running : bool;
  mutable started_at_ms : float;
  mutable session_id : string;
  mutable last_completed_session_id : string;
  mutable last_chimed_session_id : string;
  mutable muted : bool;
  block_remaining : (Doc.block_id, int) Hashtbl.t;
  mutable completed_banner : string option;
}

type popup_menu = {
  pane : pane_id;
  embed_host : Doc.block_id option;
  block_id : Doc.block_id;
  query : string;
  selected : int;
  x : float;
  top_y : float;
  bottom_y : float;
}

type snooze_picker = {
  block_ids : Doc.block_id list;
  selected : int;
}

type ai_tab =
  | Ai_smart_add
  | Ai_edits
  | Ai_connect

type smart_add_state = {
  input : string;
  loading : bool;
  committing : bool;
  error : string option;
  preview : Storage.smart_add_preview option;
  selected_parent_id : string;
  edited_content : string;
  position : string;
}

let empty_smart_add : smart_add_state =
  {
    input = "";
    loading = false;
    committing = false;
    error = None;
    preview = None;
    selected_parent_id = "";
    edited_content = "";
    position = "below_hr";
  }

type t = {
  mutable doc : Doc.t;
  mutable undo_stack : Doc.t list;
  mutable redo_stack : Doc.t list;
  mutable today : Date.t;
  mutable cal_year : int;
  mutable cal_month : int;
  mutable main_view : main_view;
  mutable last_page_id : Doc.page_id option;
  mutable focused : focus_state option;
  mutable selection : block_selection option;
  mutable left_open : bool;
  mutable right_open : bool;
  mutable right_width : int;
  mutable right_tabs : Doc.page_id list;
  mutable right_active_tab : Doc.page_id;
  mutable all_pages_search : string;
  mutable theme : [ `Light | `Dark ];
  mutable cmd_palette_open : bool;
  mutable cmd_query : string;
  mutable cmd_selected : int;
  mutable shortcuts_open : bool;
  mutable snooze_picker : snooze_picker option;
  mutable lightbox_image : (string * string) option;
  mutable streak_modal : (string * string * Date.t) option;
  mutable ai_panel_open : bool;
  mutable ai_panel_tab : ai_tab;
  mutable agent_edits : Storage.agent_edit list;
  mutable agent_edits_unseen : int;
  mutable smart_add : smart_add_state;
  mutable mcp_info : Storage.mcp_info option;
  mutable mcp_show_token : bool;
  mutable slash_menu : popup_menu option;
  mutable link_menu : popup_menu option;
  mutable toast : string option;
  mutable needs_undo_checkpoint : bool;
  mutable last_edit_block_id : Doc.block_id option;
  mutable last_edit_ts : float;
  mutable is_rendering : bool;
  mutable is_loading : bool;
  mutable sync_status : Storage.sync_mode;
  mutable expanded_archives : Doc.StringSet.t;
  mutable expanded_snoozed : Doc.StringSet.t;
  mutable mail_status : Storage.mail_status option;
  mutable mail_setup_open : bool;
  mutable mail_html_modal : (string * string * string) option;
  mutable inbox_filter : [ `All | `Unread ];
  mutable inbox_visible_limit : int;
  mutable pending_send : (Doc.block_id * Js_of_ocaml.Js.Unsafe.any) option;
  pomo : pomo_runtime;
}

type action =
  | Open_daily of Date.t
  | Open_page of { page_id : Doc.page_id; zoom : Doc.block_id option }
  | Open_page_by_title of { title : string; in_right_pane : bool }
  | Open_all_pages
  | Open_templates
  | Select_template of Doc.page_id
  | Create_new_page of { title : string; kind : Doc.page_kind }
  | Calendar_month of int * int
  | Set_all_pages_search of string
  | Toggle_left_pane
  | Toggle_right_pane
  | Set_right_width of int
  | Select_right_tab of Doc.page_id
  | Close_right_tab of Doc.page_id
  | Focus_block of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      block_id : Doc.block_id;
      mode : edit_mode;
      caret : caret_pos;
    }
  | Switch_edit_mode of edit_mode
  | Blur_block of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      block_id : Doc.block_id;
    }
  | Edit_block_live of {
      pane : pane_id;
      block_id : Doc.block_id;
      content : string;
    }
  | Promote_wysiwyg_block of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      block_id : Doc.block_id;
      content : string;
      caret : caret_pos;
    }
  | Split_block of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      block_id : Doc.block_id;
      caret_pos : int;
    }
  | Split_block_explicit of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      block_id : Doc.block_id;
      at_start : bool;
      before_content : string;
      after_content : string;
    }
  | Insert_or_focus_after_block of {
      pane : pane_id;
      block_id : Doc.block_id;
    }
  | Backspace_start of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      page_id : Doc.page_id;
      zoom : Doc.block_id option;
      block_id : Doc.block_id;
    }
  | Indent_block of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      block_id : Doc.block_id;
      caret_pos : int;
    }
  | Outdent_block of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      block_id : Doc.block_id;
      zoom : Doc.block_id option;
      caret_pos : int;
    }
  | Move_block of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      block_id : Doc.block_id;
      delta : int;
      caret_pos : int;
    }
  | Drop_block of {
      source_id : Doc.block_id;
      target_id : Doc.block_id;
      placement : Ops.drop_placement;
    }
  | Move_focus_vertical of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      page_id : Doc.page_id;
      zoom : Doc.block_id option;
      block_id : Doc.block_id;
      delta : int;
    }
  | Add_block_for_query of {
      pane : pane_id;
      query_block_id : Doc.block_id;
    }
  | Set_selection of block_selection option
  | Start_selection_from_editor of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      page_id : Doc.page_id;
      zoom : Doc.block_id option;
      anchor_id : Doc.block_id;
      delta : int;
    }
  | Extend_selection_vertical of int
  | Selection_delete
  | Selection_toggle_todo
  | Selection_toggle_tag of string
  | Selection_archive
  | Selection_snooze
  | Selection_indent
  | Selection_outdent
  | Selection_copy of { cut : bool }
  | Selection_paste of string
  | Paste_outline of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      block_id : Doc.block_id;
      prefix : string;
      suffix : string;
      all_selected : bool;
      raw_text : string;
    }
  | Toggle_collapse of Doc.block_id
  | Toggle_todo of Doc.block_id
  | Toggle_archive of Doc.block_id
  | Toggle_archive_drawer of string
  | Open_snooze_picker of Doc.block_id list
  | Close_snooze_picker
  | Snooze_picker_select of int
  | Snooze_blocks of { block_ids : Doc.block_id list; until : float option }
  | Toggle_snooze_drawer of string
  | Set_morning_hour of int
  | Toggle_tag of { block_id : Doc.block_id; tag : string }
  | Delete_block of { pane : pane_id; block_id : Doc.block_id }
  | Append_block of {
      pane : pane_id;
      page_id : Doc.page_id;
      zoom : Doc.block_id option;
    }
  | Insert_pomo_and_start of { block_id : Doc.block_id; minutes : int }
  | Apply_template of { template_id : Doc.page_id; target_page_id : Doc.page_id }
  | Start_day of { target_page_id : Doc.page_id }
  | Toggle_auto_template
  | Toggle_pin_page of Doc.page_id
  | Rename_page of { page_id : Doc.page_id; title : string }
  | Export_page_md of Doc.page_id
  | Pomo_toggle_block of { block_id : Doc.block_id; minutes : int }
  | Pomo_start_free of int
  | Pomo_play_pause
  | Pomo_reset
  | Pomo_add_five
  | Pomo_switch_mode of pomo_mode
  | Pomo_finish_now of { check_todo : bool }
  | Pomo_dismiss
  | Pomo_toggle_mute
  | Pomo_jump_to_block
  | Open_slash_menu of popup_menu
  | Update_slash_selection of int
  | Close_slash_menu
  | Exec_slash_command of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      block_id : Doc.block_id;
      cmd_id : string;
    }
  | Open_link_menu of popup_menu
  | Update_link_selection of int
  | Close_link_menu
  | Exec_link_complete of {
      pane : pane_id;
      embed_host : Doc.block_id option;
      block_id : Doc.block_id;
      title : string;
    }
  | Toggle_cmd_palette
  | Set_cmd_query of string
  | Set_cmd_selected of int
  | Toggle_shortcuts
  | Toggle_theme
  | Undo
  | Redo
  | Export_json
  | Import_json
  | Reset_demo
  | Sync_remote_doc of Doc.t
  | Sync_status_changed of Storage.sync_mode
  | Trigger_backup
  | Open_lightbox of { url : string; alt : string }
  | Close_lightbox
  | Open_streak_modal of { key : string; label : string; as_of : Date.t }
  | Close_streak_modal
  | Toggle_ai_panel of ai_tab option
  | Select_ai_tab of ai_tab
  | Close_ai_panel
  | Refresh_agent_edits
  | Agent_edits_loaded of Storage.agent_edits_state
  | Revert_agent_edit of string
  | Jump_to_agent_edit of { page_id : Doc.page_id; block_id : Doc.block_id }
  | Mcp_info_loaded of Storage.mcp_info
  | Toggle_mcp_show_token
  | Revoke_mcp_app of string
  | Smart_add_set_input of string
  | Smart_add_request_preview
  | Smart_add_preview_loaded of (Storage.smart_add_preview, string) result
  | Smart_add_set_parent of string
  | Smart_add_set_content of string
  | Smart_add_toggle_today
  | Smart_add_set_position of string
  | Smart_add_commit
  | Smart_add_commit_done of (Storage.smart_add_commit_result, string) result
  | Jump_to_heading of { pane : pane_id; block_id : Doc.block_id }
  | Open_inbox
  | Refresh_mail_status
  | Mail_status_loaded of Storage.mail_status
  | Toggle_mail_setup
  | Save_mail_config of {
      client_id : string;
      client_secret : string;
      then_connect : bool;
    }
  | Save_mail_push_config of { pubsub_topic : string }
  | Start_mail_oauth
  | Disconnect_mail of { clear_credentials : bool }
  | Trigger_mail_sync of { full : bool }
  | Set_inbox_filter of [ `All | `Unread ]
  | Inbox_show_more
  | Mail_compose_new
  | Mail_start_reply of {
      thread_block_id : Doc.block_id;
      message_block_id : Doc.block_id option;
      reply_all : bool;
    }
  | Mail_update_draft_meta of {
      block_id : Doc.block_id;
      from_addr : string;
      to_addrs : string;
      cc_addrs : string;
      subject : string;
    }
  | Mail_send_draft of Doc.block_id
  | Mail_cancel_pending_send
  | Mail_discard_draft of Doc.block_id
  | Mail_toggle_unread of Doc.block_id
  | Open_mail_html of { message_id : string; subject : string; from_addr : string }
  | Close_mail_html
  | Append_image_to_block of { block_id : Doc.block_id; alt : string; url : string }
  | Show_toast of string

let current_today_page_id st = Id.daily_page_id (Date.to_iso st.today)

let current_daily_page_id st =
  match st.main_view with
  | Page_view { page_id; _ } -> (
      match Doc.get_page st.doc page_id with
      | Some { kind = Doc.Daily _; _ } -> page_id
      | _ -> (
          match Doc.latest_daily_page st.doc with
          | Some p -> p.id
          | None -> current_today_page_id st))
  | _ -> (
      match Doc.latest_daily_page st.doc with
      | Some p -> p.id
      | None -> current_today_page_id st)

let init ?(loading = false) ~(doc : Doc.t) ~prefs ~today () =
  let now = Dom_util.now_ms () in
  let doc, today_pid, todos_id =
    if loading then
      (doc, Id.daily_page_id (Date.to_iso today), doc.settings.backlog_page_id)
    else
      let doc, today_page = Ops.ensure_daily_page ~now doc today in
      let todos_id = doc.settings.backlog_page_id in
      let doc =
        if Option.is_some (Doc.get_page doc todos_id) then doc
        else
          let d, _ =
            Ops.ensure_page ~now ~pinned:true doc Doc.default_backlog_title
          in
          d
      in
      (doc, today_page.id, todos_id)
  in
  let pomo =
    {
      active_block_id = doc.pomo.active_block_id;
      mode = doc.pomo.mode;
      total_secs = doc.pomo.total_secs;
      remaining_secs = Doc.effective_pomo_remaining ~now_ms:now doc.pomo;
      running = doc.pomo.running;
      started_at_ms = doc.pomo.started_at_ms;
      session_id = doc.pomo.session_id;
      last_completed_session_id = doc.pomo.last_completed_session_id;
      last_chimed_session_id = doc.pomo.last_completed_session_id;
      muted = prefs.Storage.muted;
      block_remaining = Hashtbl.create 16;
      completed_banner = None;
    }
  in
  List.iter
    (fun (bid, rem) -> Hashtbl.replace pomo.block_remaining bid rem)
    doc.pomo.block_remaining;
  {
    doc;
    undo_stack = [];
    redo_stack = [];
    today;
    cal_year = today.Date.year;
    cal_month = today.Date.month;
    main_view = Page_view { page_id = today_pid; zoom_block_id = None };
    last_page_id = prefs.Storage.last_page_id;
    focused = None;
    selection = None;
    left_open = prefs.Storage.left_open;
    right_open = prefs.Storage.right_open;
    right_width = prefs.Storage.right_width;
    right_tabs = [ todos_id ];
    right_active_tab = todos_id;
    all_pages_search = "";
    theme = prefs.Storage.theme;
    cmd_palette_open = false;
    cmd_query = "";
    cmd_selected = 0;
    shortcuts_open = false;
    snooze_picker = None;
    lightbox_image = None;
    streak_modal = None;
    ai_panel_open = false;
    ai_panel_tab = Ai_smart_add;
    agent_edits = [];
    agent_edits_unseen = 0;
    smart_add = empty_smart_add;
    mcp_info = None;
    mcp_show_token = false;
    slash_menu = None;
    link_menu = None;
    toast = None;
    needs_undo_checkpoint = true;
    last_edit_block_id = None;
    last_edit_ts = 0.0;
    is_rendering = false;
    is_loading = loading;
    sync_status =
      (if loading then Storage.Prod_connecting else Storage.Dev_local);
    expanded_archives = Doc.StringSet.empty;
    expanded_snoozed = Doc.StringSet.empty;
    mail_status = None;
    mail_setup_open = false;
    mail_html_modal = None;
    inbox_filter = `All;
    inbox_visible_limit = 100;
    pending_send = None;
    pomo;
  }

let push_undo st =
  let rec take n xs =
    if n <= 0 then []
    else match xs with [] -> [] | hd :: tl -> hd :: take (n - 1) tl
  in
  st.undo_stack <- take 80 (st.doc :: st.undo_stack);
  st.redo_stack <- []

let persist_prefs st =
  let last_page_id =
    match st.main_view with
    | Page_view { page_id; _ } ->
        st.last_page_id <- Some page_id;
        Some page_id
    | _ -> st.last_page_id
  in
  Storage.save_prefs
    {
      Storage.theme = st.theme;
      right_open = st.right_open;
      right_width = st.right_width;
      left_open = st.left_open;
      muted = st.pomo.muted;
      last_page_id;
    }

let snapshot_pomo_to_doc ~now (st : t) : Doc.pomo_state =
  let p = st.pomo in
  let block_remaining =
    Hashtbl.fold
      (fun bid rem acc -> if rem > 0 then (bid, rem) :: acc else acc)
      p.block_remaining []
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  (* Store remaining_secs anchored at [now] whenever running, so any client
     computing [remaining_secs - floor((now' - started_at_ms)/1000)] stays
     perfectly in sync without per-second writes! *)
  let anchored_rem, anchored_start =
    if p.running then (max 0 p.remaining_secs, p.started_at_ms)
    else (max 0 p.remaining_secs, 0.0)
  in
  {
    Doc.active_block_id = p.active_block_id;
    mode = p.mode;
    total_secs = max 1 p.total_secs;
    remaining_secs = anchored_rem;
    running = p.running;
    started_at_ms = anchored_start;
    block_remaining;
    session_id = p.session_id;
    last_completed_session_id = p.last_completed_session_id;
    updated_at = now;
  }

(* Apply synced [st.doc.pomo] into live [st.pomo]. Returns [Some prev_mode] if
   another device just finished the session we were tracking so this client can
   play its local chime & show the completion banner once. *)
let sync_pomo_from_doc ~now ~initial (st : t) : pomo_mode option =
  let dp = st.doc.pomo in
  let p = st.pomo in
  let prev_mode = p.mode in
  let prev_running = p.running in
  let prev_sid = p.session_id in
  let remote_completed =
    (not initial) && dp.last_completed_session_id <> ""
    && dp.last_completed_session_id <> p.last_chimed_session_id
    && (prev_running
        || (prev_sid <> "" && prev_sid = dp.last_completed_session_id))
  in
  p.active_block_id <- dp.active_block_id;
  p.mode <- dp.mode;
  p.total_secs <- dp.total_secs;
  p.running <- dp.running;
  p.started_at_ms <- dp.started_at_ms;
  p.remaining_secs <- Doc.effective_pomo_remaining ~now_ms:now dp;
  p.session_id <- dp.session_id;
  p.last_completed_session_id <- dp.last_completed_session_id;
  if initial || remote_completed then
    p.last_chimed_session_id <- dp.last_completed_session_id;
  if dp.running then p.completed_banner <- None;
  Hashtbl.clear p.block_remaining;
  List.iter
    (fun (bid, rem) -> Hashtbl.replace p.block_remaining bid rem)
    dp.block_remaining;
  if remote_completed then Some prev_mode else None

let is_pomo_active (p : pomo_runtime) =
  p.running || (p.remaining_secs > 0 && p.remaining_secs < p.total_secs)

let block_pomo_display_secs st (blk : Doc.block) default_mins =
  match st.pomo.active_block_id with
  | Some aid when aid = blk.id && st.pomo.mode = Focus && is_pomo_active st.pomo
    ->
      st.pomo.remaining_secs
  | _ -> (
      match Hashtbl.find_opt st.pomo.block_remaining blk.id with
      | Some rem -> rem
      | None -> default_mins * 60)

let is_block_pomo_running st block_id =
  st.pomo.running && st.pomo.mode = Focus
  && st.pomo.active_block_id = Some block_id

let is_block_pomo_active st block_id =
  st.pomo.mode = Focus
  && st.pomo.active_block_id = Some block_id
  && is_pomo_active st.pomo

let active_pomo_label st =
  match st.pomo.active_block_id with
  | None -> (
      match st.pomo.mode with
      | Focus -> "Free Focus Session"
      | Short_break -> "Short Break"
      | Long_break -> "Long Break")
  | Some bid -> (
      match st.pomo.mode with
      | Short_break -> "Short Break"
      | Long_break -> "Long Break"
      | Focus -> (
          match Doc.get_block st.doc bid with
          | None -> "Focus Session"
          | Some blk -> (
              match Doc.resolved_ref_block st.doc blk with
              | Some target -> Syntax.plain_label target.content
              | None -> Syntax.plain_label blk.content)))

type slash_item = {
  cmd_id : string;
  label : string;
  hint : string;
  category : string;
}

let all_slash_items =
  [
    { cmd_id = "todo"; label = "TODO Checkbox"; hint = "Toggle task checkbox"; category = "Tasks" };
    { cmd_id = "archive"; label = "Archive Item"; hint = "Hide from view (⌘⇧↵)"; category = "Tasks" };
    { cmd_id = "snooze"; label = "Snooze Item"; hint = "Defer until later (Alt+S)"; category = "Tasks" };
    { cmd_id = "today-tag"; label = "Mark #today"; hint = "Tag item for Today"; category = "Tasks" };
    { cmd_id = "query"; label = "Embed #today Query"; hint = "{{query: #today}} live list"; category = "Embed" };
    { cmd_id = "query-cat"; label = "Embed Category Todos"; hint = "{{query: under:\"Category\" todo}}"; category = "Embed" };
    { cmd_id = "query-todo"; label = "Embed Open Tag Todos"; hint = "{{query: #tag todo}}"; category = "Embed" };
    { cmd_id = "pomo25"; label = "Pomodoro 25m"; hint = "Insert {{pomo:25}} timer"; category = "Focus" };
    { cmd_id = "pomo15"; label = "Short Sprint 15m"; hint = "Insert {{pomo:15}} timer"; category = "Focus" };
    { cmd_id = "pomo50"; label = "Deep Work 50m"; hint = "Insert {{pomo:50}} timer"; category = "Focus" };
    { cmd_id = "toc"; label = "Pinned Outline (TOC)"; hint = "{{toc}} sticky H1–H2 nav"; category = "Structure" };
    { cmd_id = "h2"; label = "Section Heading"; hint = "Format as ## Heading"; category = "Structure" };
    { cmd_id = "h3"; label = "Subheading"; hint = "Format as ### Subheading"; category = "Structure" };
    { cmd_id = "now"; label = "Current Time"; hint = "Insert HH:MM timestamp"; category = "Insert" };
    { cmd_id = "today"; label = "Link to Today"; hint = "Insert [[Today's Date]]"; category = "Insert" };
    { cmd_id = "todos"; label = "Link to Long-Term Todos"; hint = "Insert [[Long-Term Todos]]"; category = "Insert" };
  ]

let filter_slash_items query =
  let q = String.trim query in
  if q = "" then all_slash_items
  else
    List.filter
      (fun item ->
        Doc.contains_ci ~needle:q item.cmd_id
        || Doc.contains_ci ~needle:q item.label
        || Doc.contains_ci ~needle:q item.hint)
      all_slash_items
