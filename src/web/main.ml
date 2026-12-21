(* cocyrus application entry point, state reducer, and DOM orchestration. *)

open Js_of_ocaml
open Cocyrus_core
open Dom_util

let toast_timer : Dom_html.timeout_id option ref = ref None
let live_reconcile_timer : Dom_html.timeout_id option ref = ref None

type dispatch_snapshot = {
  prev_doc : Doc.t;
  prev_main_view : State.main_view;
  prev_right_tab : Doc.page_id;
  prev_right_open : bool;
  prev_left_open : bool;
  prev_theme : [ `Light | `Dark ];
  prev_overlays : bool * bool * bool * bool * bool * bool;
}

let active_dispatch_snap : dispatch_snapshot option ref = ref None

let apply_theme (theme : [ `Light | `Dark ]) =
  let root = doc##.documentElement in
  set_attr root "data-theme"
    (match theme with `Dark -> "dark" | `Light -> "light");
  match Js.Opt.to_option (doc##querySelector (Js.string "meta[name=\"theme-color\"]")) with
  | Some meta ->
      set_attr meta "content"
        (match theme with `Dark -> "#0f171a" | `Light -> "#f8f6f2")
  | None -> ()

let get_scroll_top id =
  match Js.Opt.to_option (doc##getElementById (Js.string id)) with
  | Some el -> Js.float_of_number el##.scrollTop
  | None -> 0.0

let set_scroll_top id v =
  match Js.Opt.to_option (doc##getElementById (Js.string id)) with
  | Some el -> el##.scrollTop := Js.number_of_float v
  | None -> ()

(* Preserve focus on search/palette inputs across re-renders *)
let capture_aux_input_focus () =
  match Js.Opt.to_option doc##.activeElement with
  | None -> None
  | Some el ->
      let id = Js.to_string el##.id in
      if id = "all-pages-search-input" || id = "cmd-palette-input" then
        match Js.Opt.to_option (Dom_html.CoerceTo.input el) with
        | Some inp ->
            let pos : int = Js.Unsafe.get inp (Js.string "selectionStart") in
            Some (id, pos)
        | None -> None
      else None

let restore_aux_input_focus = function
  | None -> ()
  | Some (id, pos) -> (
      match Js.Opt.to_option (doc##getElementById (Js.string id)) with
      | None -> ()
      | Some el -> (
          match Js.Opt.to_option (Dom_html.CoerceTo.input el) with
          | None -> ()
          | Some inp ->
              inp##focus;
              let len = inp##.value##.length in
              let p = max 0 (min len pos) in
              ignore
                (Js.Unsafe.meth_call inp "setSelectionRange"
                   [| Js.Unsafe.inject p; Js.Unsafe.inject p |])))

let is_any_text_input_focused () =
  match Js.Opt.to_option doc##.activeElement with
  | None -> false
  | Some el ->
      let tag = String.uppercase_ascii (Js.to_string el##.tagName) in
      let ce =
        Js.Opt.case
          (el##getAttribute (Js.string "contenteditable"))
          (fun () -> "")
          Js.to_string
      in
      tag = "INPUT" || tag = "TEXTAREA" || tag = "SELECT" || ce = "true"

(* True ONLY for auxiliary inputs (search, title, modal inputs) — NOT outliner block editors *)
let is_aux_input_focused () =
  match Js.Opt.to_option doc##.activeElement with
  | None -> false
  | Some el ->
      let tag = String.uppercase_ascii (Js.to_string el##.tagName) in
      let is_block_ed =
        Js.Opt.test (el##getAttribute (Js.string "data-editor-block"))
      in
      (not is_block_ed) && (tag = "INPUT" || tag = "TEXTAREA" || tag = "SELECT")

(* Collect visible block IDs inside a live query embed in display order *)
let visible_embed_block_ids (st : State.t) ~host_block_id =
  match Doc.get_block st.doc host_block_id with
  | None -> []
  | Some qblk -> (
      match Query.parse_block qblk.content with
      | None -> []
      | Some q ->
          let now = now_ms () in
          let ctx_date =
            match Doc.find_page_of_block st.doc host_block_id with
            | Some pid -> Outliner_view.context_date_for_page st pid
            | None -> st.today
          in
          let raw =
            Query.eval ~now_ms:now st.doc ~context_date:ctx_date
              ~self_block_id:host_block_id q
          in
          let hit_set =
            List.fold_left
              (fun s (r : Query.result) -> Doc.StringSet.add r.block.id s)
              Doc.StringSet.empty raw
          in
          let top_hits =
            List.filter
              (fun (r : Query.result) ->
                match Doc.find_lineage st.doc r.block.id with
                | Some (_, ancs) ->
                    not (List.exists (fun aid -> Doc.StringSet.mem aid hit_set) ancs)
                | None -> true)
              raw
          in
          let rec walk_children parent_id visited acc ids =
            let active_ids, snoozed_ids, archived_ids =
              Doc.partition_children ~now_ms:now st.doc ids
            in
            let visited, acc =
              if
                snoozed_ids <> []
                && Doc.StringSet.mem parent_id st.expanded_snoozed
              then walk visited acc snoozed_ids
              else (visited, acc)
            in
            let visited, acc =
              if
                archived_ids <> []
                && Doc.StringSet.mem parent_id st.expanded_archives
              then walk visited acc archived_ids
              else (visited, acc)
            in
            walk visited acc active_ids
          and walk visited acc = function
            | [] -> (visited, acc)
            | bid :: rest ->
                if Doc.StringSet.mem bid visited then walk visited acc rest
                else
                  let visited = Doc.StringSet.add bid visited in
                  match Doc.get_block st.doc bid with
                  | None -> walk visited acc rest
                  | Some b ->
                      let acc = bid :: acc in
                      let visited, acc =
                        if b.collapsed then
                          let _, snoozed_ids, archived_ids =
                            Doc.partition_children ~now_ms:now st.doc b.children
                          in
                          let visited, acc =
                            if
                              snoozed_ids <> []
                              && Doc.StringSet.mem bid st.expanded_snoozed
                            then walk visited acc snoozed_ids
                            else (visited, acc)
                          in
                          if
                            archived_ids <> []
                            && Doc.StringSet.mem bid st.expanded_archives
                          then walk visited acc archived_ids
                          else (visited, acc)
                        else walk_children bid visited acc b.children
                      in
                      walk visited acc rest
          in
          let root_ids = List.map (fun (r : Query.result) -> r.block.id) top_hits in
          let _, rev_ids = walk Doc.StringSet.empty [] root_ids in
          List.rev rev_ids)

let is_top_level_embed_hit (st : State.t) ~host_block_id ~block_id =
  match Doc.get_block st.doc host_block_id with
  | None -> false
  | Some qblk -> (
      match Query.parse_block qblk.content with
      | None -> false
      | Some q ->
          let ctx_date =
            match Doc.find_page_of_block st.doc host_block_id with
            | Some pid -> Outliner_view.context_date_for_page st pid
            | None -> st.today
          in
          let raw =
            Query.eval ~now_ms:(now_ms ()) st.doc ~context_date:ctx_date
              ~self_block_id:host_block_id q
          in
          let hit_set =
            List.fold_left
              (fun s (r : Query.result) -> Doc.StringSet.add r.block.id s)
              Doc.StringSet.empty raw
          in
          Doc.StringSet.mem block_id hit_set
          &&
          match Doc.find_lineage st.doc block_id with
          | Some (_, ancs) ->
              not (List.exists (fun aid -> Doc.StringSet.mem aid hit_set) ancs)
          | None -> true)

let ensure_query_fn (st : State.t) ~embed_host ~block_id =
  match embed_host with
  | Some qid when is_top_level_embed_hit st ~host_block_id:qid ~block_id -> (
      match Doc.get_block st.doc qid with
      | Some qblk -> (
          match Query.parse_block qblk.content with
          | Some q ->
              let context_date =
                match Doc.find_page_of_block st.doc qid with
                | Some pid -> Outliner_view.context_date_for_page st pid
                | None -> st.today
              in
              Query.ensure_matches_query ~context_date q
          | None -> Fun.id)
      | None -> Fun.id)
  | _ -> Fun.id

let selectable_visible_ids (st : State.t) ~embed_host ~page_id ~zoom =
  match embed_host with
  | Some qid -> visible_embed_block_ids st ~host_block_id:qid
  | None ->
      Doc.visible_block_ids ~now_ms:(now_ms ())
        ~expanded_archives:st.expanded_archives
        ~expanded_snoozed:st.expanded_snoozed st.doc ~page_id ~zoom_block_id:zoom
      |> List.filter (fun bid ->
             match Doc.get_block st.doc bid with
             | Some b ->
                 (not (Query.is_query_block b.content))
                 && not (Syntax.is_toc_block b.content)
             | None -> false)

(* Memoized unified top-to-bottom navigation slots for ↑/↓: O(1) cache hit while
   holding down ArrowUp/ArrowDown without re-walking all visible blocks! *)
let nav_slots_cache :
    (Doc.t
    * int
    * Doc.StringSet.t
    * Doc.StringSet.t
    * Doc.page_id
    * Doc.block_id option
    * (Doc.block_id option * Doc.block_id) array)
    option
    ref =
  ref None

let navigable_slots_arr (st : State.t) ~page_id ~zoom :
    (Doc.block_id option * Doc.block_id) array =
  let now = now_ms () in
  let bucket = int_of_float (now /. 30_000.0) in
  match !nav_slots_cache with
  | Some (d, bkt, ea, es, pid, z, arr)
    when d == st.doc && bkt = bucket && ea == st.expanded_archives
         && es == st.expanded_snoozed && pid = page_id && z = zoom ->
      arr
  | _ ->
      let raw_ids =
        Doc.visible_block_ids ~now_ms:now
          ~expanded_archives:st.expanded_archives
          ~expanded_snoozed:st.expanded_snoozed st.doc ~page_id
          ~zoom_block_id:zoom
      in
      let lst =
        List.concat_map
          (fun bid ->
            match Doc.get_block st.doc bid with
            | Some b when Query.is_query_block b.content ->
                visible_embed_block_ids st ~host_block_id:bid
                |> List.map (fun ebid -> (Some bid, ebid))
            | Some b when Syntax.is_toc_block b.content -> []
            | Some _ -> [ (None, bid) ]
            | None -> [])
          raw_ids
      in
      let arr = Array.of_list lst in
      nav_slots_cache :=
        Some
          ( st.doc,
            bucket,
            st.expanded_archives,
            st.expanded_snoozed,
            page_id,
            zoom,
            arr );
      arr

let delete_selection_and_focus ~now (st : State.t) (s : State.block_selection) =
  let vis_before =
    selectable_visible_ids st ~embed_host:s.embed_host ~page_id:s.page_id
      ~zoom:s.zoom
  in
  let removed =
    List.fold_left
      (fun acc bid -> Doc.StringSet.add bid acc)
      Doc.StringSet.empty
      (Doc.subtree_ids st.doc s.block_ids)
  in
  let first_idx =
    List.fold_left
      (fun best bid ->
        match Ops.list_index_of bid vis_before with
        | Some i -> min best i
        | None -> best)
      (List.length vis_before) s.block_ids
  in
  let vis_arr = Array.of_list vis_before in
  let rec find_before i =
    if i < 0 then None
    else if not (Doc.StringSet.mem vis_arr.(i) removed) then
      Some (vis_arr.(i), `End)
    else find_before (i - 1)
  in
  let rec find_after i =
    if i >= Array.length vis_arr then None
    else if not (Doc.StringSet.mem vis_arr.(i) removed) then
      Some (vis_arr.(i), `Start)
    else find_after (i + 1)
  in
  let next_target =
    match find_before (first_idx - 1) with
    | Some _ as t -> t
    | None -> find_after first_idx
  in
  st.doc <- Ops.delete_blocks ~now st.doc s.block_ids;
  st.selection <- None;
  st.slash_menu <- None;
  st.link_menu <- None;
  st.needs_undo_checkpoint <- true;
  let focus_target =
    match next_target with
    | Some (bid, caret) when Option.is_some (Doc.get_block st.doc bid) ->
        Some (bid, s.embed_host, caret)
    | _ -> (
        let vis_after =
          selectable_visible_ids st ~embed_host:s.embed_host ~page_id:s.page_id
            ~zoom:s.zoom
        in
        match vis_after with
        | bid :: _ -> Some (bid, s.embed_host, `Start)
        | [] -> (
            match s.embed_host with
            | Some qid -> (
                match Doc.find_page_of_block st.doc qid with
                | Some host_pid -> (
                    match
                      selectable_visible_ids st ~embed_host:None
                        ~page_id:host_pid ~zoom:None
                    with
                    | bid :: _ -> Some (bid, None, `End)
                    | [] -> None)
                | None -> None)
            | None -> None))
  in
  st.focused <-
    (match focus_target with
    | Some (bid, eh, caret) ->
        Some
          {
            pane = s.pane;
            embed_host = eh;
            block_id = bid;
            mode = State.Wysiwyg;
            caret;
          }
    | None -> None)

(* When a block's {{pomo:N}} duration changes, clear any stashed paused countdown
   and reset an active Focus timer on that block to the new duration live. *)
let sync_pomo_duration_if_changed (st : State.t) ~block_id ~old_content
    ~new_content =
  let old_mins = Syntax.extract_pomo_minutes old_content in
  let new_mins = Syntax.extract_pomo_minutes new_content in
  if old_mins <> new_mins then (
    let now = now_ms () in
    let had_stashed = Hashtbl.mem st.pomo.block_remaining block_id in
    Hashtbl.remove st.pomo.block_remaining block_id;
    let changed_active =
      match (st.pomo.active_block_id, st.pomo.mode) with
      | Some aid, State.Focus when aid = block_id ->
          let mins =
            Option.value new_mins ~default:st.doc.settings.default_pomo_minutes
          in
          let secs = max 1 mins * 60 in
          st.pomo.total_secs <- secs;
          st.pomo.remaining_secs <- secs;
          if st.pomo.running then st.pomo.started_at_ms <- now;
          Pomo_bar.update_live_tick_dom st;
          true
      | _ -> false
    in
    if had_stashed || changed_active then (
      st.doc <- { st.doc with pomo = State.snapshot_pomo_to_doc ~now st };
      Storage.save_pomo_only st.doc))

let boot () =
  let today = today_date () in
  let prefs = Storage.load_prefs () in
  (* Start in a clean loading state until /api/config resolves:
     - Daily-driver Prod mode hydrates directly from Automerge (never flashing demo todos!)
     - Dev sandbox mode (:8765) falls back immediately to localStorage / demo seed. *)
  let st = State.init ~loading:true ~doc:Doc.empty ~prefs ~today () in
  apply_theme st.theme;

  let app_root =
    match Js.Opt.to_option (doc##getElementById (Js.string "app")) with
    | Some el -> el
    | None -> failwith "Missing #app mount element"
  in

  (* Permanent structural slots (pane slots use display:contents so flex layout
     is untouched while allowing live one-pane sync during typing!) *)
  clear_children app_root;
  let shell = div ~cls:"app-shell" () in
  let topbar_slot = div ~cls:"topbar-slot" () in
  let body_slot = div ~cls:"workspace-body" () in
  let left_slot = div ~cls:"pane-slot" () in
  let main_slot = div ~cls:"pane-slot" () in
  let right_slot = div ~cls:"pane-slot" () in
  append_all body_slot [ left_slot; main_slot; right_slot ];
  let floating_slot = div ~cls:"floating-slot" () in
  let modal_slot = div ~cls:"modal-slot" () in
  let loading_slot = div ~cls:"boot-loading-overlay" () in
  append_all shell [ topbar_slot; body_slot ];
  append_all app_root [ shell; floating_slot; modal_slot; loading_slot ];

  let render_loading_slot () =
    clear_children loading_slot;
    if not st.is_loading then
      loading_slot##.style##.display := Js.string "none"
    else (
      loading_slot##.style##.display := Js.string "flex";
      let card = div ~cls:"boot-loading-card" () in
      let brand = div ~cls:"boot-loading-brand" () in
      let logo = div ~cls:"boot-loading-logo" () in
      logo##.innerHTML :=
        Js.string
          {|<svg viewBox="0 0 24 24" fill="none"><circle cx="9" cy="12" r="5.5" stroke="currentColor" stroke-width="2.2"/><circle cx="15.5" cy="12" r="5.5" stroke="var(--accent)" stroke-width="2.2"/></svg>|};
      append brand logo;
      append brand (span ~cls:"boot-loading-title" ~txt:"cocyrus" ());
      append card brand;
      (match st.sync_status with
      | Storage.Prod_auth_required ->
          append card
            (div ~cls:"boot-loading-status"
               ~children:[ text "Enter your access token to unlock this workspace" ]
               ());
          let form = Dom_html.createForm doc in
          set_classes form "boot-login-form";
          let inp = Dom_html.createInput ~_type:(Js.string "password") doc in
          set_classes inp "boot-login-input";
          inp##.placeholder := Js.string "Access token";
          set_attr inp "autocomplete" "current-password";
          set_attr inp "autofocus" "true";
          let err_el = div ~cls:"boot-login-error" () in
          let submit_btn = btn ~cls:"primary-btn boot-login-btn" ~txt:"Unlock" () in
          set_attr submit_btn "type" "submit";
          append form inp;
          append form submit_btn;
          append form err_el;
          form##.onsubmit :=
            Dom_html.handler (fun ev ->
                Dom.preventDefault ev;
                let tok = String.trim (Js.to_string inp##.value) in
                if tok = "" then
                  err_el##.textContent := Js.some (Js.string "Please enter your access token.")
                else (
                  submit_btn##.disabled := Js._true;
                  err_el##.textContent := Js.some (Js.string "");
                  Storage.login_with_token tok (function
                    | Ok () -> Dom_html.window##.location##reload
                    | Error msg ->
                        submit_btn##.disabled := Js._false;
                        err_el##.textContent := Js.some (Js.string msg);
                        inp##focus));
                Js._false);
          append card form;
          ignore
            (win##setTimeout
               (Js.wrap_callback (fun () -> inp##focus))
               (Js.number_of_float 30.0))
      | Storage.Prod_offline err ->
          append card
            (div ~cls:"boot-loading-status is-error"
               ~children:[ text "Unable to connect to local sync daemon" ]
               ());
          append card
            (div ~cls:"boot-loading-detail" ~children:[ text err ] ());
          let retry =
            btn ~cls:"primary-btn" ~txt:"Retry"
              ~on_click:(fun _ -> Dom_html.window##.location##reload)
              ()
          in
          append card retry
      | _ ->
          let row = div ~cls:"boot-loading-status" () in
          append row (span ~cls:"boot-spinner" ());
          append row (span ~txt:"Syncing workspace…" ());
          append card row);
      append loading_slot card)
  in

  let restoring_from_history = ref false in
  let initial_deep_link_done = ref false in
  let last_pushed_url = ref "" in
  let pending_smart_add_reveal : (Doc.page_id * Doc.block_id) option ref =
    ref None
  in
  let encode_uri_comp (s : string) : string =
    let fn = Js.Unsafe.get Js.Unsafe.global (Js.string "encodeURIComponent") in
    Js.to_string (Js.Unsafe.fun_call fn [| Js.Unsafe.inject (Js.string s) |])
  in
  let url_of_main_view (v : State.main_view) : string =
    let pathname = Js.to_string win##.location##.pathname in
    match v with
    | State.Page_view { page_id; zoom_block_id = None } ->
        pathname ^ "?page=" ^ encode_uri_comp page_id
    | State.Page_view { page_id; zoom_block_id = Some zid } ->
        pathname ^ "?page=" ^ encode_uri_comp page_id ^ "&zoom="
        ^ encode_uri_comp zid
    | State.All_pages_view -> pathname ^ "?view=pages"
    | State.Templates_view { selected_template_id = Some tid } ->
        pathname ^ "?view=templates&page=" ^ encode_uri_comp tid
    | State.Templates_view { selected_template_id = None } ->
        pathname ^ "?view=templates"
  in
  let sync_browser_history ?(replace = false) () =
    if (not !restoring_from_history) && !initial_deep_link_done && not st.is_loading
    then
      try
        let next_url = url_of_main_view st.main_view in
        if next_url <> !last_pushed_url then (
          let hist = win##.history in
          let method_name =
            if replace || !last_pushed_url = "" then "replaceState"
            else "pushState"
          in
          ignore
            (Js.Unsafe.meth_call hist method_name
               [|
                 Js.Unsafe.inject Js.null;
                 Js.Unsafe.inject (Js.string "");
                 Js.Unsafe.inject (Js.string next_url);
               |]);
          last_pushed_url := next_url)
      with _ -> ()
  in

  let rec render_floating () =
    clear_children floating_slot;
    append floating_slot (Outliner_view.render_floating_popups st dispatch)

  and render_modals () =
    let aux = capture_aux_input_focus () in
    clear_children modal_slot;
    append modal_slot (Modal_view.render_overlays st dispatch);
    if st.cmd_palette_open then (
      match Js.Opt.to_option (doc##getElementById (Js.string "cmd-palette-input")) with
      | Some el -> (
          match Js.Opt.to_option (Dom_html.CoerceTo.input el) with
          | Some inp ->
              inp##focus;
              let len = inp##.value##.length in
              let pos =
                match aux with Some ("cmd-palette-input", p) -> p | _ -> len
              in
              let p = max 0 (min len pos) in
              ignore
                (Js.Unsafe.meth_call inp "setSelectionRange"
                   [| Js.Unsafe.inject p; Js.Unsafe.inject p |])
          | None -> ())
      | None -> ())

  and render_topbar () =
    clear_children topbar_slot;
    append topbar_slot (Pomo_bar.render st dispatch);
    Pomo_bar.sync_document_title st

  and render_left_slot () =
    clear_children left_slot;
    if st.left_open then (
      let backdrop = div ~cls:"mobile-rail-backdrop" () in
      backdrop##.onclick :=
        Dom_html.handler (fun _ ->
            dispatch State.Toggle_left_pane;
            Js._false);
      append left_slot backdrop);
    append left_slot (Sidebar_view.render_left_rail st dispatch)

  and render_main_slot () =
    sync_browser_history ();
    let main_scroll = get_scroll_top "main-pane-scroll" in
    clear_children main_slot;
    append main_slot (Main_pane_view.render st dispatch);
    set_scroll_top "main-pane-scroll" main_scroll

  and render_right_slot () =
    let right_scroll = get_scroll_top "right-pane-scroll" in
    clear_children right_slot;
    append right_slot (Sidebar_view.render_right_pane st dispatch);
    set_scroll_top "right-pane-scroll" right_scroll

  and render_all () =
    let aux = capture_aux_input_focus () in
    st.is_rendering <- true;
    Fun.protect
      ~finally:(fun () -> st.is_rendering <- false)
      (fun () ->
        apply_theme st.theme;
        render_loading_slot ();
        if not st.is_loading then (
          set_classes body_slot
            (if st.right_open then "workspace-body mobile-show-right"
             else "workspace-body");
          render_topbar ();
          render_left_slot ();
          render_main_slot ();
          render_right_slot ();
          render_floating ();
          render_modals ();
          Outliner_view.restore_focus st;
          if Option.is_none st.focused && not st.cmd_palette_open then
            restore_aux_input_focus aux))

  (* Ultra-fast O(1) in-place 2-row swap for caret/focus changes!
     Only patches the 1-2 .block-row elements whose focus state changed,
     leaving all 200+ sibling blocks, .block-children, header, calendar, and
     backlinks 100% untouched (< 1ms per arrow key!). Falls back to pane render
     only for embedded query rows or when clearing multi-block selection. *)
  and pane_opts_for (pane : State.pane_id) : Outliner_view.pane_opts option =
    match pane with
    | State.Right_pane ->
        if not st.right_open then None
        else
          Some
            {
              Outliner_view.pane = State.Right_pane;
              page_id = st.right_active_tab;
              zoom_block_id = None;
              is_daily_note = false;
              is_template = false;
            }
    | State.Main_pane -> (
        match st.main_view with
        | State.Page_view { page_id; zoom_block_id } ->
            let is_daily_note, is_template =
              match Doc.get_page st.doc page_id with
              | Some { kind = Doc.Daily _; _ } -> (true, false)
              | Some { kind = Doc.Template; _ } -> (false, true)
              | _ -> (false, false)
            in
            Some
              {
                Outliner_view.pane = State.Main_pane;
                page_id;
                zoom_block_id;
                is_daily_note;
                is_template;
              }
        | State.Templates_view { selected_template_id } ->
            let tid =
              match selected_template_id with
              | Some id -> id
              | None -> st.doc.settings.daily_template_id
            in
            Some
              {
                Outliner_view.pane = State.Main_pane;
                page_id = tid;
                zoom_block_id = None;
                is_daily_note = false;
                is_template = true;
              }
        | State.All_pages_view -> None)

  and cancel_live_reconcile () =
    match !live_reconcile_timer with
    | Some tid ->
        win##clearTimeout tid;
        live_reconcile_timer := None
    | None -> ()

  (* Single principled pane synchronization routine: runs the pure-input keyed
     reconciler on both visible panes (falling back to single-pane re-render
     only when a pane's page/zoom/root-drawer changed). Keeps ALL derived views
     (TOC, live queries, ((block_ref))s, #streaks, mirrors) automatically in
     sync with zero per-feature invalidation rules! *)
  and sync_panes ~(preserve_active_editor : bool) () =
    cancel_live_reconcile ();
    st.is_rendering <- true;
    Fun.protect
      ~finally:(fun () -> st.is_rendering <- false)
      (fun () ->
        let sync_one (p : State.pane_id) =
          let is_vis =
            match p with
            | State.Main_pane -> true
            | State.Right_pane -> st.right_open
          in
          if is_vis then
            let ok =
              match pane_opts_for p with
              | None -> false
              | Some opts ->
                  Outliner_view.reconcile_pane st dispatch opts
                    ~preserve_active_editor
            in
            if not ok then
              match p with
              | State.Main_pane -> render_main_slot ()
              | State.Right_pane -> if st.right_open then render_right_slot ()
        in
        sync_one State.Main_pane;
        sync_one State.Right_pane;
        (* Keep the empty-day Start Day banner in sync when sync_panes patches in-place *)
        (match
           Js.Opt.to_option (doc##getElementById (Js.string "empty-day-start-bar"))
         with
        | Some bar -> (
            let still_empty =
              match st.main_view with
              | State.Page_view { page_id; zoom_block_id = None } -> (
                  match Doc.get_page st.doc page_id with
                  | Some ({ kind = Doc.Daily _; children = []; _ }) -> true
                  | Some ({ kind = Doc.Daily _; children = [ single_id ]; _ }) -> (
                      match Doc.get_block st.doc single_id with
                      | Some b ->
                          String.trim b.content = "" && b.children = []
                          && not b.archived
                      | None -> true)
                  | _ -> false)
              | _ -> false
            in
            if not still_empty then
              match Js.Opt.to_option bar##.parentNode with
              | Some p -> ignore (p##removeChild (bar :> Dom.node Js.t))
              | None -> ())
        | None -> ());
        if not preserve_active_editor then (
          if
            Option.is_some st.slash_menu || Option.is_some st.link_menu
            || Outliner_view.is_touch_or_narrow ()
          then render_floating ()
          else if floating_slot##.childNodes##.length > 0 then
            clear_children floating_slot;
          Outliner_view.restore_focus st))

  and render_focus_change ~prev_focus:_ ~prev_had_sel:_ () =
    Storage.flush_pending_save_async ();
    sync_panes ~preserve_active_editor:false ()

  and show_toast ?(duration_ms = 2600.0) msg =
    st.toast <- Some msg;
    render_modals ();
    (match !toast_timer with
    | Some tid -> win##clearTimeout tid
    | None -> ());
    toast_timer :=
      Some
        (win##setTimeout
           (Js.wrap_callback (fun () ->
                st.toast <- None;
                render_modals ()))
           (Js.number_of_float duration_ms))

  (* General render + post-paint Automerge commit used uniformly by ALL
     structural operations: reconciles both panes via [sync_panes] (falling
     back to [render_all] only when global chrome/view/page metadata changed)
     and schedules O(1) targeted CRDT persistence right AFTER paint. *)
  and save_and_render () =
    let raw_dirty = Doc.snapshot_current_dirty () in
    let effective_overflow, snap_opt =
      match !active_dispatch_snap with
      | None -> (true, None)
      | Some s ->
          let ov =
            raw_dirty.dirty_overflow
            || (s.prev_doc != st.doc && raw_dirty.dirty_pages = []
               && raw_dirty.dirty_blocks = [])
          in
          (ov, Some s)
    in
    let dirty = { raw_dirty with dirty_overflow = effective_overflow } in
    (match snap_opt with
    | Some s -> Streak.reconcile ~prev_doc:s.prev_doc ~next_doc:st.doc ~dirty
    | None -> ());
    let cur_overlays =
      ( st.cmd_palette_open,
        st.shortcuts_open,
        Option.is_some st.snooze_picker,
        Option.is_some st.lightbox_image,
        Option.is_some st.streak_modal,
        st.ai_panel_open )
    in
    let chrome_unchanged =
      match snap_opt with
      | None -> false
      | Some s ->
          (not st.is_loading)
          && st.main_view = s.prev_main_view
          && st.right_active_tab = s.prev_right_tab
          && st.right_open = s.prev_right_open
          && st.left_open = s.prev_left_open
          && st.theme = s.prev_theme
          && s.prev_doc.settings == st.doc.settings
          && s.prev_doc.pomo == st.doc.pomo
          && not
               (List.exists
                  (fun pid ->
                    match
                      (Doc.get_page s.prev_doc pid, Doc.get_page st.doc pid)
                    with
                    | Some p1, Some p2 ->
                        p1.title <> p2.title || p1.pinned <> p2.pinned
                        || p1.kind <> p2.kind
                    | _ -> true)
                  dirty.dirty_pages)
    in
    if chrome_unchanged then (
      let s = Option.get snap_opt in
      sync_panes ~preserve_active_editor:false ();
      if cur_overlays <> s.prev_overlays then render_modals ())
    else (
      cancel_live_reconcile ();
      render_all ());
    Storage.save_doc_with_dirty_async ~dirty st.doc

  and refresh_running_remaining ~now () =
    if st.pomo.running then
      st.pomo.remaining_secs <-
        Doc.effective_pomo_remaining ~now_ms:now st.doc.pomo

  and persist_pomo_change ~now () =
    st.doc <- { st.doc with pomo = State.snapshot_pomo_to_doc ~now st };
    Storage.save_pomo_only st.doc

  and pause_and_stash_current_pomo ~now () =
    refresh_running_remaining ~now ();
    st.pomo.running <- false;
    st.pomo.started_at_ms <- 0.0;
    match st.pomo.active_block_id with
    | Some prev_id when st.pomo.mode = State.Focus ->
        Hashtbl.replace st.pomo.block_remaining prev_id st.pomo.remaining_secs
    | _ -> ()

  and complete_pomo_session ~check_todo =
    let now = now_ms () in
    let p = st.pomo in
    let completed_sid =
      if p.session_id <> "" then p.session_id else Id.fresh ~prefix:"p" ()
    in
    p.running <- false;
    p.started_at_ms <- 0.0;
    p.session_id <- "";
    p.last_completed_session_id <- completed_sid;
    p.last_chimed_session_id <- completed_sid;
    match p.mode with
    | State.Focus ->
        let completed_label = State.active_pomo_label st in
        (match p.active_block_id with
        | Some bid ->
            State.push_undo st;
            st.doc <- Ops.increment_pomo_done ~now st.doc bid;
            if check_todo then st.doc <- Ops.set_todo_done ~now st.doc bid;
            Hashtbl.remove p.block_remaining bid
        | None -> ());
        p.active_block_id <- None;
        p.remaining_secs <- p.total_secs;
        st.doc <- { st.doc with pomo = State.snapshot_pomo_to_doc ~now st };
        Storage.save_doc st.doc;
        p.completed_banner <-
          Some (Printf.sprintf "Pomodoro complete · %s" completed_label);
        if not p.muted then Audio.play_focus_complete ();
        render_all ()
    | State.Short_break | State.Long_break ->
        if not p.muted then Audio.play_break_complete ();
        p.mode <- State.Focus;
        let mins = st.doc.settings.default_pomo_minutes in
        p.total_secs <- mins * 60;
        p.remaining_secs <- mins * 60;
        persist_pomo_change ~now ();
        render_all ();
        show_toast "Break complete — ready for next focus session!"

  and dispatch (action : State.action) =
    let prev_snap = !active_dispatch_snap in
    let snap =
      {
        prev_doc = st.doc;
        prev_main_view = st.main_view;
        prev_right_tab = st.right_active_tab;
        prev_right_open = st.right_open;
        prev_left_open = st.left_open;
        prev_theme = st.theme;
        prev_overlays =
          ( st.cmd_palette_open,
            st.shortcuts_open,
            Option.is_some st.snooze_picker,
            Option.is_some st.lightbox_image,
            Option.is_some st.streak_modal,
            st.ai_panel_open );
      }
    in
    active_dispatch_snap := Some snap;
    Fun.protect
      ~finally:(fun () -> active_dispatch_snap := prev_snap)
      (fun () ->
        let (), _ =
          Doc.track_mutations (fun () -> dispatch_inner action)
        in
        ())

  and dispatch_inner (action : State.action) =
    let now = now_ms () in
    let maybe_close_mobile_rail ?(close_right = true) () =
      if win##.innerWidth <= 920 && st.left_open then st.left_open <- false;
      if close_right && win##.innerWidth <= 680 && st.right_open then
        st.right_open <- false
    in
    match action with
    | State.Open_daily date ->
        maybe_close_mobile_rail ();
        st.today <- today_date ();
        let doc, page = Ops.ensure_daily_page ~now st.doc date in
        st.doc <- doc;
        st.cal_year <- date.Date.year;
        st.cal_month <- date.Date.month;
        st.main_view <- State.Page_view { page_id = page.id; zoom_block_id = None };
        st.focused <- None;
        st.slash_menu <- None;
        st.link_menu <- None;
        State.persist_prefs st;
        save_and_render ()
    | State.Open_page { page_id; zoom } ->
        maybe_close_mobile_rail ();
        st.main_view <- State.Page_view { page_id; zoom_block_id = zoom };
        st.focused <- None;
        st.slash_menu <- None;
        st.link_menu <- None;
        State.persist_prefs st;
        render_all ()
    | State.Open_page_by_title { title; in_right_pane } ->
        maybe_close_mobile_rail ~close_right:(not in_right_pane) ();
        let doc, page = Ops.ensure_page ~now st.doc title in
        st.doc <- doc;
        Storage.save_doc st.doc;
        if in_right_pane then (
          st.right_open <- true;
          if not (List.mem page.id st.right_tabs) then
            st.right_tabs <- st.right_tabs @ [ page.id ];
          st.right_active_tab <- page.id;
          State.persist_prefs st;
          render_all ())
        else (
          st.main_view <- State.Page_view { page_id = page.id; zoom_block_id = None };
          st.focused <- None;
          State.persist_prefs st;
          render_all ())
    | State.Open_all_pages ->
        maybe_close_mobile_rail ();
        st.main_view <- State.All_pages_view;
        st.focused <- None;
        render_all ()
    | State.Open_templates ->
        maybe_close_mobile_rail ();
        st.main_view <-
          State.Templates_view
            { selected_template_id = Some st.doc.settings.daily_template_id };
        st.focused <- None;
        render_all ()
    | State.Select_template tid ->
        st.main_view <- State.Templates_view { selected_template_id = Some tid };
        st.focused <- None;
        render_all ()
    | State.Create_new_page { title; kind } ->
        State.push_undo st;
        let doc, page = Ops.ensure_page ~now ~kind st.doc title in
        st.doc <- doc;
        st.all_pages_search <- "";
        (match kind with
        | Doc.Template ->
            st.main_view <- State.Templates_view { selected_template_id = Some page.id }
        | _ ->
            st.main_view <-
              State.Page_view { page_id = page.id; zoom_block_id = None });
        (match page.children with
        | bid :: _ ->
            st.focused <-
              Some
                {
                  pane = State.Main_pane;
                  embed_host = None;
                  block_id = bid;
                  mode = State.Wysiwyg;
                  caret = `Start;
                }
        | [] -> st.focused <- None);
        save_and_render ()
    | State.Calendar_month (y, m) ->
        st.cal_year <- y;
        st.cal_month <- m;
        render_all ()
    | State.Set_all_pages_search q ->
        st.all_pages_search <- q;
        render_all ()
    | State.Toggle_left_pane ->
        st.left_open <- not st.left_open;
        State.persist_prefs st;
        render_all ()
    | State.Toggle_right_pane ->
        st.right_open <- not st.right_open;
        State.persist_prefs st;
        render_all ()
    | State.Set_right_width w ->
        let max_w = max 240 (Dom_html.window##.innerWidth - 220) in
        st.right_width <- max 180 (min max_w w);
        State.persist_prefs st
    | State.Select_right_tab pid ->
        if not (List.mem pid st.right_tabs) then
          st.right_tabs <- st.right_tabs @ [ pid ];
        st.right_active_tab <- pid;
        render_all ()
    | State.Close_right_tab pid ->
        let todos_id = st.doc.settings.backlog_page_id in
        if pid <> todos_id then (
          st.right_tabs <- List.filter (fun x -> x <> pid) st.right_tabs;
          if st.right_active_tab = pid then st.right_active_tab <- todos_id;
          render_all ())
    | State.Focus_block { pane; embed_host; block_id; mode; caret } ->
        let prev_focus = st.focused in
        let prev_had_sel = Option.is_some st.selection in
        st.focused <- Some { pane; embed_host; block_id; mode; caret };
        st.selection <- None;
        st.needs_undo_checkpoint <- true;
        st.slash_menu <- None;
        st.link_menu <- None;
        render_focus_change ~prev_focus ~prev_had_sel ()
    | State.Switch_edit_mode mode -> (
        match st.focused with
        | None -> ()
        | Some f ->
            let prev_focus = st.focused in
            st.focused <- Some { f with mode; caret = `End };
            st.slash_menu <- None;
            st.link_menu <- None;
            render_focus_change ~prev_focus ~prev_had_sel:false ())
    | State.Blur_block { pane; embed_host; block_id } -> (
        match st.focused with
        | Some f
          when f.pane = pane && f.embed_host = embed_host && f.block_id = block_id ->
            let prev_focus = st.focused in
            st.focused <- None;
            st.slash_menu <- None;
            st.link_menu <- None;
            render_focus_change ~prev_focus ~prev_had_sel:false ()
        | _ -> ())
    | State.Edit_block_live { pane = _; block_id; content } ->
        (* Fast path: O(log N) in-memory update + debounced O(1) Automerge
           commit + ONE debounced keyed tree reconciliation that preserves the
           active editor DOM while keeping TOCs, embeds, refs & mirrors live! *)
        let prev_content =
          match Doc.get_block st.doc block_id with
          | Some b -> b.content
          | None -> ""
        in
        if content <> prev_content then (
          let big_delta =
            abs (String.length content - String.length prev_content) >= 5
          in
          let should_checkpoint =
            st.needs_undo_checkpoint
            || st.last_edit_block_id <> Some block_id
            || now -. st.last_edit_ts > 850.0
            || big_delta
          in
          if should_checkpoint then (
            State.push_undo st;
            st.needs_undo_checkpoint <- false);
          st.last_edit_block_id <- Some block_id;
          st.last_edit_ts <- now;
          let prev_doc = st.doc in
          let next_doc = Ops.update_block_content ~now prev_doc block_id content in
          let live_dirty =
            {
              Doc.dirty_pages = [];
              dirty_blocks = [ block_id ];
              dirty_overflow = false;
            }
          in
          Streak.reconcile ~prev_doc ~next_doc ~dirty:live_dirty;
          st.doc <- next_doc;
          sync_pomo_duration_if_changed st ~block_id ~old_content:prev_content
            ~new_content:content;
          Storage.save_block_edit_debounced ~block_id st.doc;
          cancel_live_reconcile ();
          live_reconcile_timer :=
            Some
              (win##setTimeout
                 (Js.wrap_callback (fun () ->
                      live_reconcile_timer := None;
                      sync_panes ~preserve_active_editor:true ()))
                 (Js.number_of_float 140.0)))
    | State.Promote_wysiwyg_block { pane; embed_host; block_id; content; caret } ->
        State.push_undo st;
        let prev_content =
          match Doc.get_block st.doc block_id with
          | Some b -> b.content
          | None -> ""
        in
        st.doc <- Ops.update_block_content ~now st.doc block_id content;
        sync_pomo_duration_if_changed st ~block_id ~old_content:prev_content
          ~new_content:content;
        st.focused <-
          Some { pane; embed_host; block_id; mode = State.Wysiwyg; caret };
        st.needs_undo_checkpoint <- true;
        save_and_render ()
    | State.Split_block { pane; embed_host; block_id; caret_pos } ->
        State.push_undo st;
        let cur_mode =
          match st.focused with Some f -> f.mode | None -> State.Raw
        in
        let was_query =
          match Doc.get_block st.doc block_id with
          | Some b -> Query.is_query_block b.content
          | None -> false
        in
        let ensure_query = ensure_query_fn st ~embed_host ~block_id in
        let doc, focus =
          Ops.split_block_in_query ~now ~ensure_query st.doc ~block_id ~caret_pos
        in
        st.doc <- doc;
        st.slash_menu <- None;
        st.link_menu <- None;
        (match focus with
        | Some f ->
            let next_mode =
              if was_query && f.block_id <> block_id then State.Wysiwyg
              else cur_mode
            in
            let next_caret =
              if next_mode = State.Wysiwyg then `Start
              else (f.caret :> State.caret_pos)
            in
            st.focused <-
              Some
                {
                  pane;
                  embed_host;
                  block_id = f.block_id;
                  mode = next_mode;
                  caret = next_caret;
                }
        | None -> ());
        st.needs_undo_checkpoint <- true;
        save_and_render ()
    | State.Split_block_explicit
        { pane; embed_host; block_id; at_start; before_content; after_content } ->
        State.push_undo st;
        let ensure_query = ensure_query_fn st ~embed_host ~block_id in
        let doc, focus =
          Ops.split_block_explicit ~now ~ensure_query ~at_start st.doc ~block_id
            ~before_content ~after_content
        in
        st.doc <- doc;
        st.slash_menu <- None;
        st.link_menu <- None;
        (match focus with
        | Some f ->
            (* In WYSIWYG mode, TODO/#today are rendered as checkbox/hidden meta so body starts at 0 *)
            st.focused <-
              Some
                {
                  pane;
                  embed_host;
                  block_id = f.block_id;
                  mode = State.Wysiwyg;
                  caret = `Start;
                }
        | None -> ());
        st.needs_undo_checkpoint <- true;
        save_and_render ()
    | State.Insert_or_focus_after_block { pane; block_id } ->
        State.push_undo st;
        let doc, target_opt =
          Ops.insert_or_focus_after_block ~now st.doc block_id
        in
        st.doc <- doc;
        st.selection <- None;
        st.slash_menu <- None;
        st.link_menu <- None;
        (match target_opt with
        | Some bid ->
            st.focused <-
              Some
                {
                  pane;
                  embed_host = None;
                  block_id = bid;
                  mode = State.Wysiwyg;
                  caret = `Start;
                }
        | None -> ());
        st.needs_undo_checkpoint <- true;
        save_and_render ()
    | State.Backspace_start { pane; embed_host; page_id; zoom; block_id } ->
        State.push_undo st;
        let cur_mode =
          match st.focused with Some f -> f.mode | None -> State.Wysiwyg
        in
        (* In WYSIWYG mode, hidden metadata pills like #today remain in raw content
           even when the user empties the visible text. Treat a visibly empty leaf
           item as empty so Backspace cleanly deletes it instead of appending #today
           onto the previous block! *)
        let doc_for_bs =
          if cur_mode = State.Wysiwyg then
            match Doc.get_block st.doc block_id with
            | Some blk when blk.children = [] && blk.content <> "" ->
                let parts = Syntax.decompose_wysiwyg blk.content in
                if String.trim parts.body = "" then
                  Ops.put_block st.doc { blk with content = ""; updated_at = now }
                else st.doc
            | _ -> st.doc
          else st.doc
        in
        let doc, focus =
          Ops.backspace_at_start ~now doc_for_bs ~page_id ~zoom_block_id:zoom
            ~block_id
        in
        st.doc <- doc;
        st.slash_menu <- None;
        st.link_menu <- None;
        (match focus with
        | Some f ->
            let caret : State.caret_pos =
              if cur_mode = State.Wysiwyg then `End
              else (f.caret :> State.caret_pos)
            in
            st.focused <-
              Some
                {
                  pane;
                  embed_host;
                  block_id = f.block_id;
                  mode = cur_mode;
                  caret;
                }
        | None -> ());
        st.needs_undo_checkpoint <- true;
        save_and_render ()
    | State.Indent_block { pane; embed_host; block_id; caret_pos } ->
        State.push_undo st;
        let cur_mode =
          match st.focused with Some f -> f.mode | None -> State.Wysiwyg
        in
        st.doc <- Ops.indent_block ~now st.doc block_id;
        st.focused <-
          Some
            {
              pane;
              embed_host;
              block_id;
              mode = cur_mode;
              caret = `Pos caret_pos;
            };
        save_and_render ()
    | State.Outdent_block { pane; embed_host; block_id; zoom; caret_pos } ->
        let blocked =
          match embed_host with
          | Some qid -> is_top_level_embed_hit st ~host_block_id:qid ~block_id
          | None -> false
        in
        if not blocked then (
          State.push_undo st;
          let cur_mode =
            match st.focused with Some f -> f.mode | None -> State.Wysiwyg
          in
          st.doc <- Ops.outdent_block ~now ?zoom_block_id:zoom st.doc block_id;
          st.focused <-
            Some
              {
                pane;
                embed_host;
                block_id;
                mode = cur_mode;
                caret = `Pos caret_pos;
              };
          save_and_render ())
    | State.Move_block { pane; embed_host; block_id; delta; caret_pos } ->
        State.push_undo st;
        let cur_mode =
          match st.focused with Some f -> f.mode | None -> State.Wysiwyg
        in
        st.doc <- Ops.move_block_sibling st.doc block_id ~delta;
        st.focused <-
          Some
            {
              pane;
              embed_host;
              block_id;
              mode = cur_mode;
              caret = `Pos caret_pos;
            };
        save_and_render ()
    | State.Drop_block { source_id; target_id; placement } ->
        State.push_undo st;
        let moving_ids =
          match st.selection with
          | Some s when List.mem source_id s.block_ids -> s.block_ids
          | _ -> [ source_id ]
        in
        st.doc <-
          (match moving_ids with
          | [ single ] ->
              Ops.move_block_to ~now st.doc ~source_id:single ~target_id ~placement
          | many ->
              Ops.move_blocks_to ~now st.doc ~source_ids:many ~target_id ~placement);
        st.focused <- None;
        st.selection <- None;
        save_and_render ()
    | State.Move_focus_vertical { pane; embed_host; page_id; zoom; block_id; delta } -> (
        let cur_mode =
          match st.focused with Some f -> f.mode | None -> State.Wysiwyg
        in
        let host_page_id, host_zoom =
          match embed_host with
          | Some qid -> (
              match Doc.find_page_of_block st.doc qid with
              | Some hpid ->
                  let hzoom =
                    match (pane, st.main_view) with
                    | ( State.Main_pane,
                        State.Page_view { page_id = mp; zoom_block_id } )
                      when mp = hpid ->
                        zoom_block_id
                    | _ -> None
                  in
                  (hpid, hzoom)
              | None -> (page_id, zoom))
          | None -> (page_id, zoom)
        in
        let slots = navigable_slots_arr st ~page_id:host_page_id ~zoom:host_zoom in
        let slen = Array.length slots in
        let rec find_slot idx =
          if idx >= slen then None
          else
            let eh, bid = slots.(idx) in
            if eh = embed_host && bid = block_id then Some idx
            else find_slot (idx + 1)
        in
        let target_opt =
          match find_slot 0 with
          | Some idx ->
              let next_idx = idx + delta in
              if next_idx >= 0 && next_idx < slen then Some slots.(next_idx)
              else None
          | None -> (
              (* Fallback when arrowing out of a raw {{query: ...}} editor *)
              let raw_ids =
                Doc.visible_block_ids ~now_ms:(now_ms ())
                  ~expanded_archives:st.expanded_archives
                  ~expanded_snoozed:st.expanded_snoozed st.doc
                  ~page_id:host_page_id ~zoom_block_id:host_zoom
              in
              match Ops.list_index_of block_id raw_ids with
              | Some ridx ->
                  if delta > 0 then
                    let own_hits =
                      visible_embed_block_ids st ~host_block_id:block_id
                      |> List.map (fun ebid -> (Some block_id, ebid))
                    in
                    match own_hits with
                    | first :: _ -> Some first
                    | [] ->
                        List.filteri (fun i _ -> i > ridx) raw_ids
                        |> List.find_map (fun bid ->
                               match Doc.get_block st.doc bid with
                               | Some b when Query.is_query_block b.content -> (
                                   match
                                     visible_embed_block_ids st ~host_block_id:bid
                                   with
                                   | first :: _ -> Some (Some bid, first)
                                   | [] -> None)
                               | Some _ -> Some (None, bid)
                               | None -> None)
                  else
                    List.filteri (fun i _ -> i < ridx) raw_ids
                    |> List.rev
                    |> List.find_map (fun bid ->
                           match Doc.get_block st.doc bid with
                           | Some b when Query.is_query_block b.content -> (
                               match
                                 List.rev
                                   (visible_embed_block_ids st ~host_block_id:bid)
                               with
                               | last :: _ -> Some (Some bid, last)
                               | [] -> None)
                           | Some _ -> Some (None, bid)
                           | None -> None)
              | None -> None)
        in
        match target_opt with
        | Some (next_eh, next_bid) ->
            let next_mode =
              match Doc.get_block st.doc block_id with
              | Some b when Query.is_query_block b.content -> State.Wysiwyg
              | _ -> cur_mode
            in
            let prev_focus = st.focused in
            st.focused <-
              Some
                {
                  pane;
                  embed_host = next_eh;
                  block_id = next_bid;
                  mode = next_mode;
                  caret = `End;
                };
            st.needs_undo_checkpoint <- true;
            st.slash_menu <- None;
            st.link_menu <- None;
            render_focus_change ~prev_focus ~prev_had_sel:false ()
        | None -> ())
    | State.Add_block_for_query { pane; query_block_id } -> (
        match Doc.get_block st.doc query_block_id with
        | None -> ()
        | Some qblk -> (
            match Query.parse_block qblk.content with
            | None -> ()
            | Some q -> (
                match Query.find_insert_parent st.doc q with
                | None -> show_toast "Could not find target category for this query"
                | Some parent ->
                    State.push_undo st;
                    let context_date =
                      match Doc.find_page_of_block st.doc query_block_id with
                      | Some pid -> Outliner_view.context_date_for_page st pid
                      | None -> st.today
                    in
                    let content =
                      Query.ensure_matches_query ~context_date q "TODO "
                    in
                    let doc, new_id =
                      Ops.append_block_to_parent ~now ~content st.doc parent
                    in
                    st.doc <- doc;
                    st.focused <-
                      Some
                        {
                          pane;
                          embed_host = Some query_block_id;
                          block_id = new_id;
                          mode = State.Wysiwyg;
                          caret = `Start;
                        };
                    st.needs_undo_checkpoint <- true;
                    save_and_render ())))
    | State.Set_selection sel ->
        st.selection <- sel;
        if Option.is_some sel then (
          st.focused <- None;
          st.slash_menu <- None;
          st.link_menu <- None);
        render_all ()
    | State.Start_selection_from_editor
        { pane; embed_host; page_id; zoom; anchor_id; delta } -> (
        let visible =
          selectable_visible_ids st ~embed_host ~page_id ~zoom
        in
        match Ops.list_index_of anchor_id visible with
        | Some idx ->
            let next_idx =
              max 0 (min (List.length visible - 1) (idx + delta))
            in
            let head_id = List.nth visible next_idx in
            let lo = min idx next_idx in
            let hi = max idx next_idx in
            let block_ids =
              List.filteri (fun i _ -> i >= lo && i <= hi) visible
            in
            st.focused <- None;
            st.slash_menu <- None;
            st.link_menu <- None;
            st.selection <-
              Some
                {
                  pane;
                  embed_host;
                  page_id;
                  zoom;
                  anchor_id;
                  head_id;
                  block_ids;
                };
            render_all ()
        | None -> ())
    | State.Extend_selection_vertical delta -> (
        match st.selection with
        | None -> ()
        | Some s -> (
            let visible =
              selectable_visible_ids st ~embed_host:s.embed_host
                ~page_id:s.page_id ~zoom:s.zoom
            in
            match
              ( Ops.list_index_of s.anchor_id visible,
                Ops.list_index_of s.head_id visible )
            with
            | Some ia, Some ih ->
                let next_h =
                  max 0 (min (List.length visible - 1) (ih + delta))
                in
                let head_id = List.nth visible next_h in
                let lo = min ia next_h in
                let hi = max ia next_h in
                let block_ids =
                  List.filteri (fun i _ -> i >= lo && i <= hi) visible
                in
                st.selection <- Some { s with head_id; block_ids };
                render_all ()
            | _ -> ()))
    | State.Selection_delete -> (
        match st.selection with
        | None -> ()
        | Some s ->
            State.push_undo st;
            let n = List.length s.block_ids in
            delete_selection_and_focus ~now st s;
            save_and_render ();
            show_toast (Printf.sprintf "Deleted %d block%s" n (if n = 1 then "" else "s")))
    | State.Selection_toggle_todo -> (
        match st.selection with
        | None -> ()
        | Some s ->
            State.push_undo st;
            st.doc <- Ops.toggle_todo_blocks ~now st.doc s.block_ids;
            save_and_render ())
    | State.Selection_toggle_tag tag -> (
        match st.selection with
        | None -> ()
        | Some s ->
            State.push_undo st;
            st.doc <- Ops.toggle_tag_blocks ~now ~tag st.doc s.block_ids;
            save_and_render ())
    | State.Selection_indent -> (
        match st.selection with
        | None -> ()
        | Some s ->
            State.push_undo st;
            st.doc <- Ops.indent_blocks ~now st.doc s.block_ids;
            save_and_render ())
    | State.Selection_outdent -> (
        match st.selection with
        | None -> ()
        | Some s ->
            let ids =
              match s.embed_host with
              | Some qid ->
                  List.filter
                    (fun bid ->
                      not (is_top_level_embed_hit st ~host_block_id:qid ~block_id:bid))
                    s.block_ids
              | None -> s.block_ids
            in
            if ids <> [] then (
              State.push_undo st;
              st.doc <-
                Ops.outdent_blocks ~now ?zoom_block_id:s.zoom st.doc ids;
              save_and_render ()))
    | State.Selection_copy { cut } -> (
        match st.selection with
        | None -> ()
        | Some s ->
            let md = Ops.export_blocks_markdown st.doc s.block_ids in
            Dom_util.copy_to_clipboard md;
            let n = List.length s.block_ids in
            if cut then (
              State.push_undo st;
              delete_selection_and_focus ~now st s;
              save_and_render ();
              show_toast (Printf.sprintf "Cut %d block%s" n (if n = 1 then "" else "s")))
            else
              show_toast
                (Printf.sprintf "Copied %d block%s" n (if n = 1 then "" else "s")))
    | State.Selection_paste raw_text -> (
        match st.selection with
        | None -> ()
        | Some s ->
            let nodes =
              match Markdown.parse_pasted_outline raw_text with
              | Some (ns, _) -> ns
              | None ->
                  let t = String.trim raw_text in
                  if t = "" then []
                  else [ { Markdown.text = t; children = [] } ]
            in
            if nodes <> [] then (
              State.push_undo st;
              let doc', focus =
                Ops.replace_blocks_with_outline ~now st.doc
                  ~selected_ids:s.block_ids nodes
              in
              st.doc <- doc';
              st.selection <- None;
              (match focus with
              | Some f ->
                  st.focused <-
                    Some
                      {
                        pane = s.pane;
                        embed_host = s.embed_host;
                        block_id = f.block_id;
                        mode = State.Wysiwyg;
                        caret = (f.caret :> State.caret_pos);
                      }
              | None -> st.focused <- None);
              save_and_render ()))
    | State.Paste_outline
        { pane; embed_host; block_id; prefix; suffix; all_selected; raw_text } -> (
        match Markdown.parse_pasted_outline raw_text with
        | None -> ()
        | Some (nodes, is_bulleted) ->
            State.push_undo st;
            let doc', focus =
              Ops.paste_outline ~now st.doc ~target_block_id:block_id ~prefix
                ~suffix ~all_selected ~is_bulleted nodes
            in
            st.doc <- doc';
            st.selection <- None;
            (match focus with
            | Some f ->
                st.focused <-
                  Some
                    {
                      pane;
                      embed_host;
                      block_id = f.block_id;
                      mode = State.Wysiwyg;
                      caret = (f.caret :> State.caret_pos);
                    }
            | None -> ());
            st.needs_undo_checkpoint <- true;
            save_and_render ())
    | State.Selection_archive -> (
        match st.selection with
        | None -> ()
        | Some s ->
            let morning_hour = st.doc.settings.morning_hour in
            let recur_items, normal_ids =
              List.fold_left
                (fun (recs, norms) bid ->
                  match Doc.get_block st.doc bid with
                  | Some b -> (
                      let t =
                        Option.value (Doc.resolved_ref_block st.doc b) ~default:b
                      in
                      if not t.archived then
                        match Syntax.parse_recurrence t.content with
                        | Some r -> ((bid, r) :: recs, norms)
                        | None -> (recs, bid :: norms)
                      else (recs, bid :: norms))
                  | None -> (recs, norms))
                ([], []) s.block_ids
            in
            let recur_items = List.rev recur_items in
            let normal_ids = List.rev normal_ids in
            State.push_undo st;
            let doc =
              List.fold_left
                (fun d (bid, r) ->
                  let ts = next_recurrence_ms ~morning_hour r in
                  Ops.set_snoozed ~now ~until:(Some ts) d [ bid ])
                st.doc recur_items
            in
            let doc =
              if normal_ids = [] then doc
              else Ops.set_archived ~now ~archived:true doc normal_ids
            in
            st.doc <- doc;
            st.selection <- None;
            st.focused <- None;
            save_and_render ();
            let nr = List.length recur_items in
            let na = List.length normal_ids in
            let msg =
              match (nr, na) with
              | 0, n ->
                  Printf.sprintf "Archived %d item%s" n (if n = 1 then "" else "s")
              | 1, 0 ->
                  let _, r = List.hd recur_items in
                  let ts = next_recurrence_ms ~morning_hour r in
                  Printf.sprintf "Snoozed until %s (%s)"
                    (format_snooze_until ts) r.Syntax.raw_label
              | n, 0 ->
                  Printf.sprintf "Snoozed %d recurring items to next occurrence" n
              | r_n, a_n ->
                  Printf.sprintf "Snoozed %d recurring · archived %d" r_n a_n
            in
            show_toast msg)
    | State.Selection_snooze -> (
        match st.selection with
        | None -> ()
        | Some s -> dispatch (State.Open_snooze_picker s.block_ids))
    | State.Open_snooze_picker block_ids ->
        if block_ids <> [] then (
          st.cmd_palette_open <- false;
          st.shortcuts_open <- false;
          st.slash_menu <- None;
          st.link_menu <- None;
          (match Js.Opt.to_option doc##.activeElement with
          | Some el -> (try el##blur with _ -> ())
          | None -> ());
          st.snooze_picker <- Some { block_ids; selected = 0 };
          render_modals ())
    | State.Close_snooze_picker ->
        st.snooze_picker <- None;
        render_modals ()
    | State.Snooze_picker_select idx -> (
        match st.snooze_picker with
        | Some sp ->
            let recurrence = shared_recurrence_of_blocks st.doc sp.block_ids in
            let presets =
              snooze_presets ~recurrence
                ~morning_hour:st.doc.settings.morning_hour ()
            in
            let count = max 1 (List.length presets) in
            let next = ((idx mod count) + count) mod count in
            st.snooze_picker <- Some { sp with selected = next };
            render_modals ()
        | None -> ())
    | State.Snooze_blocks { block_ids; until } ->
        if block_ids <> [] then (
          let next_focus_if_hidden =
            match (until, st.focused) with
            | Some ts, Some f when ts > now && List.mem f.block_id block_ids -> (
                match pane_opts_for f.pane with
                | None -> None
                | Some opts ->
                    let slots =
                      navigable_slots_arr st ~page_id:opts.page_id
                        ~zoom:opts.zoom_block_id
                    in
                    let slen = Array.length slots in
                    let rec find i =
                      if i >= slen then None
                      else if slots.(i) = (f.embed_host, f.block_id) then Some i
                      else find (i + 1)
                    in
                    match find 0 with
                    | Some idx ->
                        let pick =
                          if idx + 1 < slen then Some slots.(idx + 1)
                          else if idx - 1 >= 0 then Some slots.(idx - 1)
                          else None
                        in
                        Option.map
                          (fun (eh, bid) ->
                            {
                              f with
                              embed_host = eh;
                              block_id = bid;
                              caret = `Start;
                            })
                          pick
                    | None -> None)
            | _, other -> other
          in
          State.push_undo st;
          st.doc <- Ops.set_snoozed ~now ~until st.doc block_ids;
          st.snooze_picker <- None;
          st.selection <- None;
          st.focused <- next_focus_if_hidden;
          st.slash_menu <- None;
          st.link_menu <- None;
          save_and_render ();
          let n = List.length block_ids in
          match until with
          | Some ts ->
              let label = format_snooze_until ts in
              show_toast
                (if n > 1 then
                   Printf.sprintf "Snoozed %d items until %s" n label
                 else Printf.sprintf "Snoozed until %s" label)
          | None ->
              show_toast
                (if n > 1 then Printf.sprintf "Unsnoozed %d items" n
                 else "Unsnoozed"))
    | State.Toggle_snooze_drawer drawer_key ->
        st.expanded_snoozed <-
          (if Doc.StringSet.mem drawer_key st.expanded_snoozed then
             Doc.StringSet.remove drawer_key st.expanded_snoozed
           else Doc.StringSet.add drawer_key st.expanded_snoozed);
        render_all ()
    | State.Set_morning_hour hour ->
        let h = max 0 (min 23 hour) in
        st.doc <-
          Ops.update_settings st.doc { st.doc.settings with morning_hour = h };
        Storage.save_doc st.doc;
        render_modals ()
    | State.Toggle_collapse block_id ->
        let was_collapsed_unread =
          match Doc.get_block st.doc block_id with
          | Some { collapsed = true; mail = Some { kind = Doc.Mail_thread; unread = true; _ }; _ } ->
              true
          | _ -> false
        in
        let d1 = Ops.toggle_collapse st.doc block_id in
        let d2 =
          if was_collapsed_unread then
            Ops.set_mail_unread ~now d1 block_id false
          else d1
        in
        st.doc <- d2;
        save_and_render ();
        if was_collapsed_unread then (
          render_left_slot ();
          render_topbar ())
    | State.Toggle_archive block_id ->
        let was_archived, recur_opt =
          match Doc.get_block st.doc block_id with
          | Some b ->
              let t = Option.value (Doc.resolved_ref_block st.doc b) ~default:b in
              let rec_o =
                if t.archived then None else Syntax.parse_recurrence t.content
              in
              (t.archived, rec_o)
          | None -> (false, None)
        in
        let next_focus_if_hidden =
          if was_archived then st.focused
          else
            match st.focused with
            | Some f when f.block_id = block_id -> (
                match pane_opts_for f.pane with
                | None -> None
                | Some opts ->
                    let slots =
                      navigable_slots_arr st ~page_id:opts.page_id
                        ~zoom:opts.zoom_block_id
                    in
                    let slen = Array.length slots in
                    let rec find i =
                      if i >= slen then None
                      else if slots.(i) = (f.embed_host, block_id) then Some i
                      else find (i + 1)
                    in
                    match find 0 with
                    | Some idx ->
                        let pick =
                          if idx + 1 < slen then Some slots.(idx + 1)
                          else if idx - 1 >= 0 then Some slots.(idx - 1)
                          else None
                        in
                        Option.map
                          (fun (eh, bid) ->
                            {
                              f with
                              embed_host = eh;
                              block_id = bid;
                              caret = `Start;
                            })
                          pick
                    | None -> None)
            | other -> other
        in
        State.push_undo st;
        (match recur_opt with
        | Some r ->
            let ts =
              next_recurrence_ms ~morning_hour:st.doc.settings.morning_hour r
            in
            st.doc <- Ops.set_snoozed ~now ~until:(Some ts) st.doc [ block_id ];
            st.focused <- next_focus_if_hidden;
            st.slash_menu <- None;
            st.link_menu <- None;
            save_and_render ();
            show_toast
              (Printf.sprintf "Snoozed until %s (%s)"
                 (format_snooze_until ts) r.Syntax.raw_label)
        | None ->
            st.doc <- Ops.toggle_archive ~now st.doc block_id;
            st.focused <- next_focus_if_hidden;
            st.slash_menu <- None;
            st.link_menu <- None;
            save_and_render ();
            show_toast
              (if was_archived then "Restored from archive" else "Archived"))
    | State.Toggle_archive_drawer drawer_key ->
        st.expanded_archives <-
          (if Doc.StringSet.mem drawer_key st.expanded_archives then
             Doc.StringSet.remove drawer_key st.expanded_archives
           else Doc.StringSet.add drawer_key st.expanded_archives);
        render_all ()
    | State.Toggle_todo block_id ->
        let old_content =
          match Doc.get_block st.doc block_id with Some b -> b.content | None -> ""
        in
        State.push_undo st;
        let prev_doc = st.doc in
        let next_doc = Ops.toggle_todo ~now prev_doc block_id in
        Streak.note_block_change ~prev_doc ~next_doc ~block_id;
        st.doc <- next_doc;
        let new_content =
          match Doc.get_block st.doc block_id with Some b -> b.content | None -> ""
        in
        (match st.focused with
        | Some f when f.block_id = block_id -> (
            match Js.Opt.to_option doc##.activeElement with
            | Some el -> (
                match f.mode with
                | State.Wysiwyg ->
                    let off, sel_len, _, _, _ = get_editable_caret_info el in
                    let caret : State.caret_pos =
                      if sel_len > 0 then `Range (off, off + sel_len)
                      else `Pos off
                    in
                    st.focused <- Some { f with caret }
                | State.Raw -> (
                    match Js.Opt.to_option (Dom_html.CoerceTo.textarea el) with
                    | Some ta ->
                        let s, _ = get_caret ta in
                        let prefix_len str =
                          String.length str
                          - String.length (Syntax.parse_block_meta str).body
                        in
                        let delta =
                          prefix_len new_content - prefix_len old_content
                        in
                        let next_pos = max 0 (s + delta) in
                        st.focused <- Some { f with caret = `Pos next_pos }
                    | None -> ()))
            | None -> ())
        | _ -> ());
        save_and_render ()
    | State.Toggle_tag { block_id; tag } ->
        (match st.focused with
        | Some f when f.block_id = block_id -> (
            match Js.Opt.to_option doc##.activeElement with
            | Some el -> (
                match f.mode with
                | State.Wysiwyg ->
                    let off, sel_len, _, _, _ = get_editable_caret_info el in
                    let caret : State.caret_pos =
                      if sel_len > 0 then `Range (off, off + sel_len)
                      else `Pos off
                    in
                    st.focused <- Some { f with caret }
                | State.Raw -> (
                    match Js.Opt.to_option (Dom_html.CoerceTo.textarea el) with
                    | Some ta ->
                        let s, _ = get_caret ta in
                        st.focused <- Some { f with caret = `Pos s }
                    | None -> ()))
            | None -> ())
        | _ -> ());
        State.push_undo st;
        st.doc <- Ops.toggle_block_tag ~now ~tag st.doc block_id;
        save_and_render ()
    | State.Delete_block { pane; block_id } ->
        State.push_undo st;
        let doc, focus = Ops.delete_block ~now st.doc block_id in
        st.doc <- doc;
        (match focus with
        | Some f ->
            st.focused <-
              Some
                {
                  pane;
                  embed_host = None;
                  block_id = f.block_id;
                  mode = State.Wysiwyg;
                  caret = (f.caret :> State.caret_pos);
                }
        | None -> st.focused <- None);
        save_and_render ()
    | State.Append_block { pane; page_id; zoom } ->
        State.push_undo st;
        let doc, new_id =
          Ops.append_block_to_page ~now st.doc ~page_id ~zoom_block_id:zoom
        in
        st.doc <- doc;
        st.focused <-
          Some
            {
              pane;
              embed_host = None;
              block_id = new_id;
              mode = State.Wysiwyg;
              caret = `Start;
            };
        st.needs_undo_checkpoint <- true;
        save_and_render ()
    | State.Insert_pomo_and_start { block_id; minutes } ->
        State.push_undo st;
        st.doc <- Ops.add_pomo_to_block ~now ~minutes st.doc block_id;
        Storage.save_doc st.doc;
        dispatch (State.Pomo_toggle_block { block_id; minutes })
    | State.Apply_template { template_id; target_page_id } ->
        State.push_undo st;
        let doc, first_id =
          Ops.apply_template ~now st.doc ~template_id ~target_page_id
        in
        st.doc <- doc;
        st.main_view <-
          State.Page_view { page_id = target_page_id; zoom_block_id = None };
        (match first_id with
        | Some _ -> ()
        | None -> ());
        State.persist_prefs st;
        save_and_render ();
        show_toast "Template applied"
    | State.Start_day { target_page_id } ->
        (* Dedicated Start Day entry point — applies the Daily Template now and
           serves as the hook for future start-day automation. *)
        State.push_undo st;
        let doc, _ =
          Ops.apply_template ~now st.doc
            ~template_id:st.doc.settings.daily_template_id ~target_page_id
        in
        st.doc <- doc;
        st.main_view <-
          State.Page_view { page_id = target_page_id; zoom_block_id = None };
        State.persist_prefs st;
        save_and_render ();
        render_main_slot ();
        show_toast "Day started"
    | State.Toggle_auto_template ->
        let s = st.doc.settings in
        st.doc <-
          Ops.update_settings st.doc
            { s with auto_apply_daily_template = not s.auto_apply_daily_template };
        save_and_render ()
    | State.Toggle_pin_page page_id ->
        st.doc <- Ops.toggle_pin_page st.doc page_id;
        save_and_render ()
    | State.Rename_page { page_id; title } ->
        State.push_undo st;
        st.doc <- Ops.rename_page st.doc page_id title;
        save_and_render ()
    | State.Export_page_md page_id -> (
        match Doc.get_page st.doc page_id with
        | None -> ()
        | Some p ->
            let md = Doc.export_page_markdown st.doc page_id in
            let slug = Id.page_id_of_title p.title in
            download_text_file ~filename:(slug ^ ".md") ~mime:"text/markdown" md;
            show_toast ("Exported " ^ slug ^ ".md"))
    | State.Pomo_toggle_block { block_id; minutes } ->
        let p = st.pomo in
        p.completed_banner <- None;
        if State.is_block_pomo_active st block_id then (
          if p.running then (
            refresh_running_remaining ~now ();
            p.running <- false;
            p.started_at_ms <- 0.0)
          else (
            if p.session_id = "" then p.session_id <- Id.fresh ~prefix:"p" ();
            p.running <- true;
            p.started_at_ms <- now);
          persist_pomo_change ~now ();
          render_all ())
        else (
          pause_and_stash_current_pomo ~now ();
          p.active_block_id <- Some block_id;
          p.mode <- State.Focus;
          let total = max 1 minutes * 60 in
          p.total_secs <- total;
          let rem =
            match Hashtbl.find_opt p.block_remaining block_id with
            | Some r when r > 0 && r <= total -> r
            | _ -> total
          in
          p.remaining_secs <- rem;
          p.session_id <- Id.fresh ~prefix:"p" ();
          p.running <- true;
          p.started_at_ms <- now;
          persist_pomo_change ~now ();
          render_all ())
    | State.Pomo_start_free minutes ->
        let p = st.pomo in
        pause_and_stash_current_pomo ~now ();
        p.completed_banner <- None;
        p.active_block_id <- None;
        p.mode <- State.Focus;
        p.total_secs <- minutes * 60;
        p.remaining_secs <- minutes * 60;
        p.session_id <- Id.fresh ~prefix:"p" ();
        p.running <- true;
        p.started_at_ms <- now;
        persist_pomo_change ~now ();
        render_all ()
    | State.Pomo_play_pause ->
        let p = st.pomo in
        p.completed_banner <- None;
        if p.running then (
          refresh_running_remaining ~now ();
          p.running <- false;
          p.started_at_ms <- 0.0)
        else (
          if p.session_id = "" then p.session_id <- Id.fresh ~prefix:"p" ();
          p.running <- true;
          p.started_at_ms <- now);
        persist_pomo_change ~now ();
        render_all ()
    | State.Pomo_reset ->
        let p = st.pomo in
        p.running <- false;
        p.started_at_ms <- 0.0;
        p.session_id <- "";
        let secs =
          match p.mode with
          | State.Short_break -> st.doc.settings.short_break_minutes * 60
          | State.Long_break -> st.doc.settings.long_break_minutes * 60
          | State.Focus -> (
              match p.active_block_id with
              | Some bid -> (
                  Hashtbl.remove p.block_remaining bid;
                  match Doc.get_block st.doc bid with
                  | Some b ->
                      let mins =
                        Option.value
                          (Syntax.extract_pomo_minutes b.content)
                          ~default:st.doc.settings.default_pomo_minutes
                      in
                      max 1 mins * 60
                  | None -> p.total_secs)
              | None -> p.total_secs)
        in
        p.total_secs <- secs;
        p.remaining_secs <- secs;
        p.active_block_id <- None;
        p.mode <- State.Focus;
        persist_pomo_change ~now ();
        render_all ()
    | State.Pomo_add_five ->
        let p = st.pomo in
        if p.running then (
          refresh_running_remaining ~now ();
          p.started_at_ms <- now);
        p.total_secs <- p.total_secs + 300;
        p.remaining_secs <- p.remaining_secs + 300;
        persist_pomo_change ~now ();
        render_all ()
    | State.Pomo_switch_mode mode ->
        let p = st.pomo in
        if p.mode = State.Focus then pause_and_stash_current_pomo ~now ()
        else (
          p.running <- false;
          p.started_at_ms <- 0.0);
        p.completed_banner <- None;
        p.session_id <- "";
        p.mode <- mode;
        let mins =
          match mode with
          | State.Focus -> (
              match p.active_block_id with
              | Some bid -> (
                  match Doc.get_block st.doc bid with
                  | Some b ->
                      Option.value
                        (Syntax.extract_pomo_minutes b.content)
                        ~default:st.doc.settings.default_pomo_minutes
                  | None -> st.doc.settings.default_pomo_minutes)
              | None -> st.doc.settings.default_pomo_minutes)
          | State.Short_break -> st.doc.settings.short_break_minutes
          | State.Long_break -> st.doc.settings.long_break_minutes
        in
        p.total_secs <- mins * 60;
        p.remaining_secs <- mins * 60;
        persist_pomo_change ~now ();
        render_all ()
    | State.Pomo_finish_now { check_todo } -> complete_pomo_session ~check_todo
    | State.Pomo_dismiss ->
        pause_and_stash_current_pomo ~now ();
        st.pomo.active_block_id <- None;
        st.pomo.mode <- State.Focus;
        let mins = st.doc.settings.default_pomo_minutes in
        st.pomo.total_secs <- mins * 60;
        st.pomo.remaining_secs <- mins * 60;
        st.pomo.session_id <- "";
        st.pomo.completed_banner <- None;
        persist_pomo_change ~now ();
        render_all ()
    | State.Pomo_toggle_mute ->
        st.pomo.muted <- not st.pomo.muted;
        State.persist_prefs st;
        render_topbar ()
    | State.Pomo_jump_to_block -> (
        match st.pomo.active_block_id with
        | None -> ()
        | Some bid -> (
            match Doc.find_page_of_block st.doc bid with
            | None -> ()
            | Some pid ->
                st.main_view <- State.Page_view { page_id = pid; zoom_block_id = None };
                st.focused <-
                  Some
                    {
                      pane = State.Main_pane;
                      embed_host = None;
                      block_id = bid;
                      mode = State.Wysiwyg;
                      caret = `End;
                    };
                render_all ()))
    | State.Open_slash_menu menu ->
        st.slash_menu <- Some menu;
        st.link_menu <- None;
        render_floating ()
    | State.Update_slash_selection sel ->
        (match st.slash_menu with
        | Some m -> st.slash_menu <- Some { m with selected = sel }
        | None -> ());
        render_floating ()
    | State.Close_slash_menu ->
        st.slash_menu <- None;
        render_floating ()
    | State.Exec_slash_command { pane; embed_host; block_id; cmd_id } -> (
        st.slash_menu <- None;
        match Doc.get_block st.doc block_id with
        | None -> render_floating ()
        | Some blk ->
            if cmd_id = "archive" then (
              let cleaned = Outliner_view.strip_trailing_slash_token blk.content in
              st.doc <- Ops.update_block_content ~now st.doc block_id cleaned;
              dispatch (State.Toggle_archive block_id))
            else if cmd_id = "snooze" then (
              let cleaned = Outliner_view.strip_trailing_slash_token blk.content in
              st.doc <- Ops.update_block_content ~now st.doc block_id cleaned;
              Storage.save_doc st.doc;
              dispatch (State.Open_snooze_picker [ block_id ]))
            else if cmd_id = "toc" then (
              State.push_undo st;
              st.doc <- Ops.update_block_content ~now st.doc block_id "{{toc}}";
              st.focused <- None;
              save_and_render ())
            else (
              State.push_undo st;
              let cleaned = Outliner_view.strip_trailing_slash_token blk.content in
              let next_content =
                match cmd_id with
                | "todo" -> Syntax.set_todo_state cleaned Syntax.Todo
                | "today-tag" -> Syntax.add_tag ~tag:"today" cleaned
                | "query" -> "{{query: #today}}"
                | "query-cat" -> {|{{query: under:"Professional Popcorn" todo}}|}
                | "query-todo" -> "{{query: #cocyrus todo}}"
                | "pomo25" -> Syntax.ensure_pomo ~minutes:25 cleaned
                | "pomo15" -> Syntax.ensure_pomo ~minutes:15 cleaned
                | "pomo50" -> Syntax.ensure_pomo ~minutes:50 cleaned
                | "h2" -> "## " ^ (Syntax.parse_block_meta cleaned).body
                | "h3" -> "### " ^ (Syntax.parse_block_meta cleaned).body
                | "now" ->
                    if cleaned = "" then now_hhmm () ^ " "
                    else cleaned ^ " " ^ now_hhmm () ^ " "
                | "today" ->
                    let t = Date.format_long st.today in
                    if cleaned = "" then Printf.sprintf "[[%s]] " t
                    else Printf.sprintf "%s [[%s]] " cleaned t
                | "todos" ->
                    if cleaned = "" then "[[Long-Term Todos]] "
                    else cleaned ^ " [[Long-Term Todos]] "
                | _ -> cleaned
              in
              let next_mode =
                match cmd_id with
                | "query" | "query-cat" | "query-todo" -> State.Raw
                | _ -> (
                    match st.focused with Some f -> f.mode | None -> State.Wysiwyg)
              in
              st.doc <- Ops.update_block_content ~now st.doc block_id next_content;
              sync_pomo_duration_if_changed st ~block_id ~old_content:blk.content
                ~new_content:next_content;
              st.focused <-
                Some { pane; embed_host; block_id; mode = next_mode; caret = `End };
              save_and_render ()))
    | State.Open_link_menu menu ->
        st.link_menu <- Some menu;
        st.slash_menu <- None;
        render_floating ()
    | State.Update_link_selection sel ->
        (match st.link_menu with
        | Some m -> st.link_menu <- Some { m with selected = sel }
        | None -> ());
        render_floating ()
    | State.Close_link_menu ->
        st.link_menu <- None;
        render_floating ()
    | State.Exec_link_complete { pane; embed_host; block_id; title } -> (
        st.link_menu <- None;
        match Doc.get_block st.doc block_id with
        | None -> render_floating ()
        | Some blk ->
            State.push_undo st;
            let next_content = Outliner_view.complete_link_token blk.content title in
            let doc, _ = Ops.ensure_page ~now st.doc title in
            let cur_mode =
              match st.focused with Some f -> f.mode | None -> State.Wysiwyg
            in
            st.doc <- Ops.update_block_content ~now doc block_id next_content;
            st.focused <-
              Some { pane; embed_host; block_id; mode = cur_mode; caret = `End };
            save_and_render ())
    | State.Toggle_cmd_palette ->
        st.cmd_palette_open <- not st.cmd_palette_open;
        st.cmd_query <- "";
        st.cmd_selected <- 0;
        if st.cmd_palette_open then (
          st.shortcuts_open <- false;
          st.snooze_picker <- None);
        render_modals ()
    | State.Set_cmd_query q ->
        st.cmd_query <- q;
        st.cmd_selected <- 0;
        render_modals ()
    | State.Set_cmd_selected idx ->
        st.cmd_selected <- idx;
        render_modals ()
    | State.Toggle_shortcuts ->
        st.shortcuts_open <- not st.shortcuts_open;
        if st.shortcuts_open then (
          st.cmd_palette_open <- false;
          st.snooze_picker <- None);
        render_modals ()
    | State.Toggle_theme ->
        st.theme <- (match st.theme with `Light -> `Dark | `Dark -> `Light);
        State.persist_prefs st;
        apply_theme st.theme;
        render_all ()
    | State.Undo -> (
        match st.undo_stack with
        | prev :: rest ->
            let old_doc = st.doc in
            st.redo_stack <- st.doc :: st.redo_stack;
            st.undo_stack <- rest;
            st.doc <- { prev with pomo = old_doc.pomo };
            (match st.pomo.active_block_id with
            | Some aid ->
                let old_c =
                  match Doc.get_block old_doc aid with Some b -> b.content | None -> ""
                in
                let new_c =
                  match Doc.get_block prev aid with Some b -> b.content | None -> ""
                in
                sync_pomo_duration_if_changed st ~block_id:aid ~old_content:old_c
                  ~new_content:new_c
            | None -> ());
            st.needs_undo_checkpoint <- true;
            st.last_edit_block_id <- None;
            st.last_edit_ts <- 0.0;
            st.slash_menu <- None;
            st.link_menu <- None;
            st.focused <-
              (match st.focused with
              | Some f when Option.is_some (Doc.get_block prev f.block_id) ->
                  Some { f with caret = `End }
              | _ -> None);
            save_and_render ();
            show_toast "Undid last change"
        | [] -> show_toast "Nothing to undo")
    | State.Redo -> (
        match st.redo_stack with
        | next :: rest ->
            let old_doc = st.doc in
            st.undo_stack <- st.doc :: st.undo_stack;
            st.redo_stack <- rest;
            st.doc <- { next with pomo = old_doc.pomo };
            (match st.pomo.active_block_id with
            | Some aid ->
                let old_c =
                  match Doc.get_block old_doc aid with Some b -> b.content | None -> ""
                in
                let new_c =
                  match Doc.get_block next aid with Some b -> b.content | None -> ""
                in
                sync_pomo_duration_if_changed st ~block_id:aid ~old_content:old_c
                  ~new_content:new_c
            | None -> ());
            st.needs_undo_checkpoint <- true;
            st.last_edit_block_id <- None;
            st.last_edit_ts <- 0.0;
            st.slash_menu <- None;
            st.link_menu <- None;
            st.focused <-
              (match st.focused with
              | Some f when Option.is_some (Doc.get_block next f.block_id) ->
                  Some { f with caret = `End }
              | _ -> None);
            save_and_render ();
            show_toast "Redid change"
        | [] -> show_toast "Nothing to redo")
    | State.Export_json ->
        let payload = Codec.to_pretty_string st.doc in
        let fname = Printf.sprintf "cocyrus-%s.json" (Date.to_iso st.today) in
        download_text_file ~filename:fname ~mime:"application/json" payload;
        show_toast ("Exported " ^ fname)
    | State.Import_json ->
        trigger_file_upload ~accept:".json,application/json" ~on_load:(fun raw ->
            let imported_res =
              if Roam.is_roam_json_string raw then
                Result.map fst (Roam.of_string ~now:(now_ms ()) raw)
              else Codec.of_string raw
            in
            match imported_res with
            | Ok imported ->
                State.push_undo st;
                st.doc <- imported;
                let doc, today_page =
                  Ops.ensure_daily_page ~now:(now_ms ()) st.doc st.today
                in
                st.doc <- doc;
                st.main_view <-
                  State.Page_view { page_id = today_page.id; zoom_block_id = None };
                st.right_tabs <- [ st.doc.settings.backlog_page_id ];
                st.right_active_tab <- st.doc.settings.backlog_page_id;
                save_and_render ();
                show_toast "Imported cocyrus graph"
            | Error err -> show_toast ("Import failed: " ^ err))
    | State.Reset_demo ->
        let ok =
          match st.sync_status with
          | Storage.Dev_local -> true
          | _ ->
              Js.to_bool
                (win##confirm
                   (Js.string
                      "Reset your synced cocyrus workspace to demo data? (You can still Undo or recover from ~/cocyrus-data/backups.)"))
        in
        if ok then (
          State.push_undo st;
          let fresh = Seed.create_initial_doc ~today:st.today ~now:(now_ms ()) in
          st.doc <- fresh;
          let today_pid = State.current_today_page_id st in
          st.main_view <- State.Page_view { page_id = today_pid; zoom_block_id = None };
          st.right_tabs <- [ st.doc.settings.backlog_page_id ];
          st.right_active_tab <- st.doc.settings.backlog_page_id;
          st.focused <- None;
          st.selection <- None;
          save_and_render ();
          show_toast "Reset to fresh demo workspace")
    | State.Sync_remote_doc remote_doc ->
        (* Preserve current caret offset if user is actively editing a surviving block *)
        let preserved_focus =
          match st.focused with
          | None -> None
          | Some f -> (
              match Doc.get_block remote_doc f.block_id with
              | None -> None
              | Some _ ->
                  let caret : State.caret_pos =
                    match Js.Opt.to_option doc##.activeElement with
                    | Some el -> (
                        match f.mode with
                        | State.Wysiwyg ->
                            let off, _, _, _, _ = get_editable_caret_info el in
                            `Pos off
                        | State.Raw -> (
                            match Js.Opt.to_option (Dom_html.CoerceTo.textarea el) with
                            | Some ta -> `Pos (fst (get_caret ta))
                            | None -> `End))
                    | None -> `End
                  in
                  Some { f with caret })
        in
        let was_loading = st.is_loading in
        let prev_doc = st.doc in
        let prev_pomo_block = st.pomo.active_block_id in
        let prev_pomo_running = st.pomo.running in
        let prev_pomo_mode = st.pomo.mode in
        let resolve_landing (d : Doc.t) : Doc.t * Doc.page * bool =
          let from_pref =
            match st.last_page_id with
            | Some pid -> Doc.get_page d pid
            | None -> None
          in
          match from_pref with
          | Some p -> (d, p, false)
          | None -> (
              match Doc.latest_daily_page d with
              | Some p -> (d, p, false)
              | None ->
                  let d2, p = Ops.ensure_daily_page ~now:(now_ms ()) d st.today in
                  (d2, p, true))
        in
        let synced_doc, landing_page_opt, created_today =
          if was_loading then
            let d, p, created = resolve_landing remote_doc in
            (d, Some p, created)
          else (remote_doc, None, false)
        in
        let pomo_only_change =
          (not was_loading) && (not created_today)
          && prev_doc.pages = synced_doc.pages
          && prev_doc.blocks = synced_doc.blocks
          && prev_doc.settings = synced_doc.settings
          && prev_doc.pomo <> synced_doc.pomo
        in
        st.doc <- synced_doc;
        let remote_completed_mode =
          State.sync_pomo_from_doc ~now:(now_ms ()) ~initial:was_loading st
        in
        (match remote_completed_mode with
        | Some State.Focus ->
            let lbl = State.active_pomo_label st in
            st.pomo.completed_banner <-
              Some (Printf.sprintf "Pomodoro complete · %s" lbl);
            if not st.pomo.muted then Audio.play_focus_complete ()
        | Some (State.Short_break | State.Long_break) ->
            if not st.pomo.muted then Audio.play_break_complete ();
            show_toast "Break complete — ready for next focus session!"
        | None -> ());
        (* On initial load, stay on last viewed page (or latest existing daily note)
           rather than jumping ahead to a brand-new post-midnight day automatically. *)
        (match landing_page_opt with
        | Some p ->
            st.main_view <-
              State.Page_view { page_id = p.id; zoom_block_id = None };
            (match p.kind with
            | Doc.Daily iso -> (
                match Date.of_iso iso with
                | Some d ->
                    st.cal_year <- d.Date.year;
                    st.cal_month <- d.Date.month
                | None -> ())
            | _ -> ())
        | None -> (
            match st.main_view with
            | State.Page_view { page_id; zoom_block_id } ->
                if Option.is_none (Doc.get_page st.doc page_id) then
                  let fallback_id = State.current_daily_page_id st in
                  st.main_view <-
                    State.Page_view { page_id = fallback_id; zoom_block_id = None }
                else
                  let valid_zoom =
                    match zoom_block_id with
                    | Some z when Option.is_some (Doc.get_block st.doc z) -> Some z
                    | _ -> None
                  in
                  st.main_view <-
                    State.Page_view { page_id; zoom_block_id = valid_zoom }
            | _ -> ()));
        let todos_id = st.doc.settings.backlog_page_id in
        let valid_tabs =
          List.filter (fun pid -> Option.is_some (Doc.get_page st.doc pid)) st.right_tabs
        in
        st.right_tabs <-
          (if List.mem todos_id valid_tabs then valid_tabs
           else if Option.is_some (Doc.get_page st.doc todos_id) then
             todos_id :: valid_tabs
           else valid_tabs);
        if Option.is_none (Doc.get_page st.doc st.right_active_tab) then
          st.right_active_tab <- todos_id;
        st.focused <- preserved_focus;
        st.needs_undo_checkpoint <- true;
        if st.is_loading then (
          st.is_loading <- false;
          Storage.clear_local_doc_cache ());
        if created_today then Storage.save_doc st.doc;
        let active_or_running_changed =
          prev_pomo_block <> st.pomo.active_block_id
          || prev_pomo_running <> st.pomo.running
          || prev_pomo_mode <> st.pomo.mode
        in
        if pomo_only_change && not active_or_running_changed then (
          render_topbar ();
          Pomo_bar.update_live_tick_dom st)
        else (
          render_all ();
          if was_loading then (
            apply_url_deep_link ();
            initial_deep_link_done := true;
            sync_browser_history ~replace:true ());
          (match !pending_smart_add_reveal with
          | Some (pid, bid) when Option.is_some (Doc.get_block st.doc bid) ->
              pending_smart_add_reveal := None;
              reveal_smart_add_block ~page_id:pid ~block_id:bid
          | _ -> ());
          if not pomo_only_change then
            Storage.fetch_agent_edits (function
              | Some res -> dispatch (State.Agent_edits_loaded res)
              | None -> ()))
    | State.Sync_status_changed mode ->
        st.sync_status <- mode;
        if mode = Storage.Prod_synced then (
          Storage.fetch_agent_edits (function
            | Some res -> dispatch (State.Agent_edits_loaded res)
            | None -> ());
          dispatch State.Refresh_mail_status);
        if mode = Storage.Prod_auth_required then (
          st.is_loading <- true;
          render_loading_slot ())
        else if st.is_loading then (
          match mode with
          | Storage.Dev_local ->
              let finish_dev_boot dev_doc =
                let now = now_ms () in
                let dev_doc, landing_page =
                  match
                    (match st.last_page_id with
                    | Some pid -> Doc.get_page dev_doc pid
                    | None -> None)
                  with
                  | Some p -> (dev_doc, p)
                  | None -> (
                      match Doc.latest_daily_page dev_doc with
                      | Some p -> (dev_doc, p)
                      | None -> Ops.ensure_daily_page ~now dev_doc st.today)
                in
                let todos_id = dev_doc.settings.backlog_page_id in
                let dev_doc =
                  if Option.is_some (Doc.get_page dev_doc todos_id) then dev_doc
                  else
                    let d, _ =
                      Ops.ensure_page ~now ~pinned:true dev_doc
                        Doc.default_backlog_title
                    in
                    d
                in
                st.doc <- dev_doc;
                ignore (State.sync_pomo_from_doc ~now ~initial:true st);
                st.main_view <-
                  State.Page_view { page_id = landing_page.id; zoom_block_id = None };
                (match landing_page.kind with
                | Doc.Daily iso -> (
                    match Date.of_iso iso with
                    | Some d ->
                        st.cal_year <- d.Date.year;
                        st.cal_month <- d.Date.month
                    | None -> ())
                | _ -> ());
                st.right_tabs <- [ todos_id ];
                st.right_active_tab <- todos_id;
                st.is_loading <- false;
                render_all ();
                apply_url_deep_link ();
                initial_deep_link_done := true;
                sync_browser_history ~replace:true ()
              in
              Storage.load_dev_snapshot_if_needed (function
                | Some snap -> finish_dev_boot snap
                | None ->
                    let now = now_ms () in
                    let dev_doc =
                      match Storage.load_doc () with
                      | Some d when not (Doc.StringMap.is_empty d.pages) -> d
                      | _ ->
                          let seeded =
                            Seed.create_initial_doc ~today:st.today ~now
                          in
                          Storage.save_doc seeded;
                          seeded
                    in
                    finish_dev_boot dev_doc)
          | _ -> render_loading_slot ())
        else (
          render_topbar ();
          render_left_slot ())
    | State.Trigger_backup ->
        show_toast "Backing up…";
        Storage.trigger_backup_now (function
          | Ok msg -> show_toast msg
          | Error err -> show_toast ("Backup error: " ^ err))
    | State.Open_lightbox { url; alt } ->
        st.lightbox_image <- Some (url, alt);
        render_modals ()
    | State.Close_lightbox ->
        st.lightbox_image <- None;
        render_modals ()
    | State.Open_streak_modal { key; label; as_of } ->
        st.cmd_palette_open <- false;
        st.shortcuts_open <- false;
        st.snooze_picker <- None;
        st.streak_modal <- Some (key, label, as_of);
        render_modals ()
    | State.Close_streak_modal ->
        st.streak_modal <- None;
        render_modals ()
    | State.Toggle_ai_panel tab_opt ->
        let focus_smart_add () =
          ignore
            (win##setTimeout
               (Js.wrap_callback (fun () ->
                    let target_id =
                      if Option.is_some st.smart_add.preview then
                        "smart-add-edit-input"
                      else "smart-add-input"
                    in
                    match
                      Js.Opt.to_option
                        (doc##getElementById (Js.string target_id))
                    with
                    | Some el -> (
                        match Js.Opt.to_option (Dom_html.CoerceTo.input el) with
                        | Some i ->
                            i##focus;
                            let len = i##.value##.length in
                            (try i##setSelectionRange len len with _ -> ())
                        | None -> ())
                    | None -> ()))
               (Js.number_of_float 0.0))
        in
        let should_close =
          st.ai_panel_open
          &&
          match tab_opt with
          | None -> true
          | Some t -> st.ai_panel_tab = t
        in
        if should_close then (
          st.ai_panel_open <- false;
          render_topbar ();
          render_modals ())
        else (
          let next_tab =
            match tab_opt with
            | Some t -> t
            | None ->
                if st.agent_edits_unseen > 0 then State.Ai_edits
                else State.Ai_smart_add
          in
          st.ai_panel_open <- true;
          st.ai_panel_tab <- next_tab;
          st.cmd_palette_open <- false;
          st.shortcuts_open <- false;
          st.snooze_picker <- None;
          st.streak_modal <- None;
          (match next_tab with
          | State.Ai_smart_add -> focus_smart_add ()
          | State.Ai_edits ->
              Storage.fetch_agent_edits (function
                | Some res ->
                    dispatch (State.Agent_edits_loaded res);
                    if res.unseen_count > 0 then
                      Storage.mark_agent_edits_seen (fun _ ->
                          st.agent_edits_unseen <- 0;
                          render_topbar ())
                | None -> ())
          | State.Ai_connect ->
              Storage.fetch_mcp_info (function
                | Some info -> dispatch (State.Mcp_info_loaded info)
                | None -> ()));
          render_topbar ();
          render_modals ())
    | State.Select_ai_tab tab ->
        st.ai_panel_open <- true;
        st.ai_panel_tab <- tab;
        (match tab with
        | State.Ai_smart_add ->
            ignore
              (win##setTimeout
                 (Js.wrap_callback (fun () ->
                      match
                        Js.Opt.to_option
                          (doc##getElementById (Js.string "smart-add-input"))
                      with
                      | Some el -> (
                          match
                            Js.Opt.to_option (Dom_html.CoerceTo.input el)
                          with
                          | Some i -> i##focus
                          | None -> ())
                      | None -> ()))
                 (Js.number_of_float 0.0))
        | State.Ai_edits ->
            Storage.fetch_agent_edits (function
              | Some res ->
                  dispatch (State.Agent_edits_loaded res);
                  if res.unseen_count > 0 then
                    Storage.mark_agent_edits_seen (fun _ ->
                        st.agent_edits_unseen <- 0;
                        render_topbar ())
              | None -> ())
        | State.Ai_connect ->
            Storage.fetch_mcp_info (function
              | Some info -> dispatch (State.Mcp_info_loaded info)
              | None -> ()));
        render_topbar ();
        render_modals ()
    | State.Close_ai_panel ->
        st.ai_panel_open <- false;
        render_topbar ();
        render_modals ()
    | State.Refresh_agent_edits ->
        Storage.fetch_agent_edits (function
          | Some res -> dispatch (State.Agent_edits_loaded res)
          | None -> ())
    | State.Agent_edits_loaded res ->
        let viewing_edits =
          st.ai_panel_open && st.ai_panel_tab = State.Ai_edits
        in
        let unseen = if viewing_edits then 0 else res.unseen_count in
        let changed =
          st.agent_edits_unseen <> unseen || st.agent_edits <> res.edits
        in
        if changed then (
          st.agent_edits <- res.edits;
          st.agent_edits_unseen <- unseen;
          render_topbar ();
          if st.ai_panel_open then render_modals ());
        if viewing_edits && res.unseen_count > 0 then
          Storage.mark_agent_edits_seen (fun _ -> ())
    | State.Mcp_info_loaded info ->
        st.mcp_info <- Some info;
        if st.ai_panel_open && st.ai_panel_tab = State.Ai_connect then
          render_modals ()
    | State.Toggle_mcp_show_token ->
        st.mcp_show_token <- not st.mcp_show_token;
        if st.ai_panel_open && st.ai_panel_tab = State.Ai_connect then
          render_modals ()
    | State.Revoke_mcp_app token_id ->
        Storage.revoke_mcp_app ~token_id (function
          | Ok apps ->
              (match st.mcp_info with
              | Some info ->
                  st.mcp_info <- Some { info with mcp_connected_apps = apps }
              | None -> ());
              if st.ai_panel_open && st.ai_panel_tab = State.Ai_connect then
                render_modals ();
              show_toast "Revoked app access"
          | Error err -> show_toast ("Revoke failed: " ^ err))
    | State.Revert_agent_edit edit_id ->
        Storage.revert_agent_edit ~id:edit_id (function
          | Ok (msg, res_opt) ->
              (match res_opt with
              | Some res -> dispatch (State.Agent_edits_loaded res)
              | None -> dispatch State.Refresh_agent_edits);
              show_toast msg
          | Error err -> show_toast ("Revert failed: " ^ err))
    | State.Jump_to_agent_edit { page_id; block_id } ->
        let doc2, expanded = Ops.expand_ancestors st.doc block_id in
        if expanded then (
          st.doc <- doc2;
          Storage.save_doc st.doc);
        let in_right =
          st.right_open && st.right_active_tab = page_id
        in
        let target_pane =
          if in_right then State.Right_pane
          else (
            st.main_view <- State.Page_view { page_id; zoom_block_id = None };
            State.Main_pane)
        in
        st.focused <-
          Some
            {
              pane = target_pane;
              embed_host = None;
              block_id;
              mode = State.Wysiwyg;
              caret = `End;
            };
        render_all ();
        Outliner_view.scroll_to_heading_in_pane ~pane:target_pane ~block_id
    | State.Smart_add_set_input text ->
        st.smart_add <- { st.smart_add with input = text; error = None }
    | State.Smart_add_request_preview ->
        let sa = st.smart_add in
        let text = String.trim sa.input in
        if text = "" then (
          st.smart_add <- { sa with error = Some "Type an item to add first." };
          render_modals ())
        else (
          st.smart_add <- { sa with loading = true; error = None };
          render_modals ();
          Storage.smart_add_preview ~text (fun res ->
              dispatch (State.Smart_add_preview_loaded res)))
    | State.Smart_add_preview_loaded res -> (
        let sa = st.smart_add in
        match res with
        | Ok pv ->
            st.smart_add <-
              {
                sa with
                loading = false;
                error = None;
                preview = Some pv;
                selected_parent_id = pv.sa_parent_block_id;
                edited_content = pv.sa_content;
                position = pv.sa_position;
              };
            render_modals ();
            if st.ai_panel_open && st.ai_panel_tab = State.Ai_smart_add then
              ignore
                (win##setTimeout
                   (Js.wrap_callback (fun () ->
                        match
                          Js.Opt.to_option
                            (doc##getElementById
                               (Js.string "smart-add-edit-input"))
                        with
                        | Some el -> (
                            match
                              Js.Opt.to_option (Dom_html.CoerceTo.input el)
                            with
                            | Some i ->
                                i##focus;
                                let len = i##.value##.length in
                                (try i##setSelectionRange len len with _ -> ())
                            | None -> ())
                        | None -> ()))
                   (Js.number_of_float 0.0))
        | Error err ->
            st.smart_add <- { sa with loading = false; error = Some err };
            render_modals ())
    | State.Smart_add_set_parent pid ->
        st.smart_add <- { st.smart_add with selected_parent_id = pid };
        render_modals ()
    | State.Smart_add_set_content content ->
        st.smart_add <- { st.smart_add with edited_content = content }
    | State.Smart_add_toggle_today ->
        let next_c = Syntax.toggle_tag ~tag:"today" st.smart_add.edited_content in
        st.smart_add <- { st.smart_add with edited_content = next_c };
        render_modals ()
    | State.Smart_add_set_position pos ->
        st.smart_add <- { st.smart_add with position = pos };
        render_modals ()
    | State.Smart_add_commit ->
        let sa = st.smart_add in
        if not sa.committing then (
          let content = String.trim sa.edited_content in
          if content = "" then (
            st.smart_add <- { sa with error = Some "Item text cannot be empty." };
            render_modals ())
          else (
            let reason =
              match sa.preview with Some pv -> pv.sa_reason | None -> ""
            in
            st.smart_add <- { sa with committing = true; error = None };
            render_modals ();
            Storage.smart_add_commit ~parent_block_id:sa.selected_parent_id
              ~content ~position:sa.position ~reason (fun res ->
                dispatch (State.Smart_add_commit_done res))))
    | State.Smart_add_commit_done res -> (
        match res with
        | Ok added ->
            st.smart_add <- State.empty_smart_add;
            st.ai_panel_open <- false;
            render_topbar ();
            render_modals ();
            let where =
              if added.sac_breadcrumb <> "" then added.sac_breadcrumb
              else added.sac_page_title
            in
            show_toast ("Added under " ^ where);
            dispatch State.Refresh_agent_edits;
            if added.sac_block_id <> "" && added.sac_page_id <> "" then (
              if Option.is_some (Doc.get_block st.doc added.sac_block_id) then
                reveal_smart_add_block ~page_id:added.sac_page_id
                  ~block_id:added.sac_block_id
              else (
                pending_smart_add_reveal :=
                  Some (added.sac_page_id, added.sac_block_id);
                (* If not already viewing target page in right or main pane, navigate now *)
                let in_right =
                  st.right_open && st.right_active_tab = added.sac_page_id
                in
                let in_main =
                  match st.main_view with
                  | State.Page_view { page_id; zoom_block_id = None } ->
                      page_id = added.sac_page_id
                  | _ -> false
                in
                if (not in_right) && not in_main then (
                  st.main_view <-
                    State.Page_view
                      { page_id = added.sac_page_id; zoom_block_id = None };
                  render_all ())))
        | Error err ->
            st.smart_add <-
              { st.smart_add with committing = false; error = Some err };
            render_modals ())
    | State.Jump_to_heading { pane; block_id } ->
        let doc2, expanded = Ops.expand_ancestors st.doc block_id in
        if expanded then (
          st.doc <- doc2;
          save_and_render ());
        Outliner_view.scroll_to_heading_in_pane ~pane ~block_id
    | State.Append_image_to_block { block_id; alt; url } -> (
        match Doc.get_block st.doc block_id with
        | None -> ()
        | Some b ->
            State.push_undo st;
            let md = Printf.sprintf "![%s](%s)" alt url in
            let next =
              if String.trim b.content = "" then md
              else b.content ^ " " ^ md
            in
            st.doc <- Ops.update_block_content ~now st.doc block_id next;
            save_and_render ();
            show_toast "Image added")
    | State.Show_toast msg -> show_toast msg
    | State.Open_inbox ->
        let d', _ = Ops.ensure_inbox_page ~now st.doc in
        let created = d' != st.doc in
        st.doc <- d';
        st.main_view <-
          State.Page_view { page_id = Doc.inbox_page_id; zoom_block_id = None };
        st.focused <- None;
        st.selection <- None;
        State.persist_prefs st;
        if created then Storage.save_doc st.doc;
        render_all ();
        dispatch State.Refresh_mail_status
    | State.Refresh_mail_status ->
        Storage.fetch_mail_status (function
          | Some ms -> dispatch (State.Mail_status_loaded ms)
          | None -> ())
    | State.Mail_status_loaded ms ->
        st.mail_status <- Some ms;
        if
          match st.main_view with
          | State.Page_view { page_id; _ } -> page_id = Doc.inbox_page_id
          | _ -> false
        then render_main_slot ();
        if ms.ms_syncing then
          ignore
            (win##setTimeout
               (Js.wrap_callback (fun () -> dispatch State.Refresh_mail_status))
               (Js.number_of_float 1500.0))
    | State.Toggle_mail_setup ->
        st.mail_setup_open <- not st.mail_setup_open;
        render_main_slot ();
        dispatch State.Refresh_mail_status
    | State.Save_mail_config { client_id; client_secret; then_connect } ->
        Storage.save_mail_config ~client_id ~client_secret (function
          | Ok ms ->
              st.mail_status <- Some ms;
              render_main_slot ();
              if then_connect then dispatch State.Start_mail_oauth
              else show_toast "Saved Gmail OAuth credentials"
          | Error err -> show_toast ("Save failed: " ^ err))
    | State.Save_mail_push_config { pubsub_topic } ->
        Storage.save_mail_push_config ~pubsub_topic (function
          | Ok ms ->
              st.mail_status <- Some ms;
              render_main_slot ();
              show_toast
                (if String.trim pubsub_topic = "" then
                   "Gmail Push disabled (polling every 15s)"
                 else "Gmail Push active!")
          | Error (err, st_opt) ->
              (match st_opt with Some ms -> st.mail_status <- Some ms | None -> ());
              render_main_slot ();
              show_toast ("Push setup failed: " ^ err))
    | State.Start_mail_oauth ->
        Storage.start_mail_oauth (function
          | Ok url ->
              win##.location##assign (Js.string url)
          | Error err -> show_toast ("Gmail connect failed: " ^ err))
    | State.Disconnect_mail { clear_credentials } ->
        Storage.disconnect_mail ~clear_credentials (function
          | Ok ms ->
              st.mail_status <- Some ms;
              st.mail_setup_open <- true;
              render_main_slot ();
              show_toast "Disconnected Gmail"
          | Error err -> show_toast ("Disconnect failed: " ^ err))
    | State.Trigger_mail_sync { full } ->
        Storage.trigger_mail_sync ~full (function
          | Ok ms ->
              dispatch (State.Mail_status_loaded ms);
              show_toast
                (if full then "Full Gmail inbox sync started"
                 else "Syncing Gmail…")
          | Error err -> show_toast ("Sync failed: " ^ err))
    | State.Set_inbox_filter f ->
        st.inbox_filter <- f;
        st.inbox_visible_limit <- 100;
        render_main_slot ()
    | State.Inbox_show_more ->
        st.inbox_visible_limit <- st.inbox_visible_limit + 100;
        render_main_slot ()
    | State.Mail_compose_new ->
        let d1, inbox_p = Ops.ensure_inbox_page ~now st.doc in
        let default_from =
          match st.mail_status with
          | Some ms -> (
              match
                List.find_opt (fun a -> a.Storage.sa_is_default) ms.ms_send_as
                |> Option.fold ~none:(List.nth_opt ms.ms_send_as 0)
                     ~some:Option.some
              with
              | Some a -> a.sa_email
              | None -> ms.ms_email)
          | None -> ""
        in
        let draft_meta : Doc.mail_meta =
          {
            kind = Doc.Mail_draft;
            thread_id = "";
            message_id = "";
            rfc_message_id = "";
            subject = "";
            from_addr = default_from;
            to_addrs = "";
            cc_addrs = "";
            delivered_to = default_from;
            date_ms = now;
            unread = false;
            in_inbox = false;
            has_html = false;
            message_count = 1;
            attachments = [];
          }
        in
        let draft_blk = Ops.make_block ~now ~mail:(Some draft_meta) "" in
        let d2 = Ops.put_block d1 draft_blk in
        let d3 =
          Ops.put_page d2
            { inbox_p with children = draft_blk.id :: inbox_p.children }
        in
        st.doc <- d3;
        st.main_view <-
          State.Page_view { page_id = Doc.inbox_page_id; zoom_block_id = None };
        st.focused <-
          Some
            {
              pane = State.Main_pane;
              embed_host = None;
              block_id = draft_blk.id;
              mode = State.Wysiwyg;
              caret = `Start;
            };
        save_and_render ()
    | State.Mail_start_reply { thread_block_id; message_block_id; reply_all } -> (
        match Doc.get_block st.doc thread_block_id with
        | Some ({ mail = Some tm; _ } as tblk) ->
            let src_m =
              match message_block_id with
              | Some mbid -> (
                  match Doc.get_block st.doc mbid with
                  | Some { mail = Some mm; _ } -> mm
                  | _ -> tm)
              | None -> tm
            in
            let ensure_re s =
              let low = String.lowercase_ascii (String.trim s) in
              if String.length low >= 3 && String.sub low 0 3 = "re:" then s
              else "Re: " ^ s
            in
            let default_from =
              let aliases =
                match st.mail_status with
                | Some ms -> ms.ms_send_as
                | None -> []
              in
              let primary_email =
                match st.mail_status with
                | Some ms -> String.lowercase_ascii (String.trim ms.ms_email)
                | None -> ""
              in
              let domain_of s =
                let low = String.lowercase_ascii (String.trim s) in
                match String.rindex_opt low '@' with
                | Some idx -> String.sub low (idx + 1) (String.length low - idx - 1)
                | None -> ""
              in
              let is_generic_domain d =
                List.mem d
                  [
                    "gmail.com";
                    "googlemail.com";
                    "yahoo.com";
                    "outlook.com";
                    "hotmail.com";
                    "live.com";
                    "icloud.com";
                    "me.com";
                    "proton.me";
                    "protonmail.com";
                  ]
              in
              let extract_domains raw =
                (* Pull domain tokens after '@' in headers like "Alice <a@eecs.umich.edu>, b@umich.edu" *)
                let low = String.lowercase_ascii raw in
                let len = String.length low in
                let acc = ref [] in
                let i = ref 0 in
                while !i < len do
                  if low.[!i] = '@' then (
                    let j = ref (!i + 1) in
                    while
                      !j < len
                      &&
                      let c = low.[!j] in
                      (c >= 'a' && c <= 'z')
                      || (c >= '0' && c <= '9')
                      || c = '.' || c = '-'
                    do
                      incr j
                    done;
                    if !j > !i + 1 then
                      acc := String.sub low (!i + 1) (!j - !i - 1) :: !acc;
                    i := !j)
                  else incr i
                done;
                !acc
              in
              let host_matches host alias_dom =
                host = alias_dom
                || (String.length host > String.length alias_dom + 1
                   && String.sub host
                        (String.length host - String.length alias_dom - 1)
                        (String.length alias_dom + 1)
                      = "." ^ alias_dom)
              in
              let to_cc_blob = src_m.to_addrs ^ " " ^ src_m.cc_addrs in
              let non_primary =
                List.filter
                  (fun (a : Storage.mail_send_as) ->
                    (not a.sa_is_primary)
                    && String.lowercase_ascii (String.trim a.sa_email) <> primary_email)
                  aliases
              in
              let find_domain_hit domains =
                List.find_opt
                  (fun (a : Storage.mail_send_as) ->
                    let ad = domain_of a.sa_email in
                    ad <> ""
                    && (not (is_generic_domain ad))
                    && List.exists (fun h -> host_matches h ad) domains)
                  aliases
              in
              (* 1. Exact non-primary alias match in To/Cc/Delivered-To *)
              let exact_non_primary =
                List.find_opt
                  (fun (a : Storage.mail_send_as) ->
                    Doc.contains_ci ~needle:a.sa_email
                      (to_cc_blob ^ " " ^ src_m.delivered_to))
                  non_primary
              in
              match exact_non_primary with
              | Some a -> a.sa_email
              | None -> (
                  (* 2. Custom/org domain match in To/Cc (e.g. eecs.umich.edu -> comar@umich.edu) *)
                  match find_domain_hit (extract_domains to_cc_blob) with
                  | Some a -> a.sa_email
                  | None -> (
                      (* 3. Exact match on any alias (including primary) explicitly in To/Cc *)
                      let exact_to_cc =
                        List.find_opt
                          (fun (a : Storage.mail_send_as) ->
                            Doc.contains_ci ~needle:a.sa_email to_cc_blob)
                          aliases
                      in
                      match exact_to_cc with
                      | Some a -> a.sa_email
                      | None -> (
                          (* 4. Custom/org domain match in From (e.g. Bcc'd via org list) *)
                          match find_domain_hit (extract_domains src_m.from_addr) with
                          | Some a -> a.sa_email
                          | None -> (
                              (* 5. Exact match in Delivered-To, then default Send-As fallback *)
                              let exact_delivered =
                                List.find_opt
                                  (fun (a : Storage.mail_send_as) ->
                                    Doc.contains_ci ~needle:a.sa_email src_m.delivered_to)
                                  aliases
                              in
                              match exact_delivered with
                              | Some a -> a.sa_email
                              | None ->
                                  if String.trim src_m.delivered_to <> "" then src_m.delivered_to
                                  else if String.trim tm.delivered_to <> "" then tm.delivered_to
                                  else
                                    match
                                      List.find_opt (fun a -> a.Storage.sa_is_default) aliases
                                    with
                                    | Some a -> a.sa_email
                                    | None ->
                                        (match st.mail_status with
                                        | Some ms -> ms.ms_email
                                        | None -> "")))))
            in
            let my_emails =
              let base =
                match st.mail_status with
                | Some ms ->
                    ms.ms_email
                    :: List.map (fun a -> a.Storage.sa_email) ms.ms_send_as
                | None -> []
              in
              List.map (fun e -> String.lowercase_ascii (String.trim e)) base
            in
            let cc_addrs =
              if not reply_all then ""
              else
                let split_addrs raw =
                  String.split_on_char ',' raw
                  |> List.map String.trim
                  |> List.filter (fun s -> s <> "")
                in
                let is_self addr =
                  let low = String.lowercase_ascii addr in
                  List.exists
                    (fun me -> me <> "" && Doc.contains_ci ~needle:me low)
                    my_emails
                in
                let to_low = String.lowercase_ascii (String.trim src_m.from_addr) in
                let combined =
                  split_addrs src_m.to_addrs @ split_addrs src_m.cc_addrs
                in
                let seen = Hashtbl.create 8 in
                combined
                |> List.filter (fun a ->
                       let k = String.lowercase_ascii a in
                       if
                         k = "" || k = to_low || is_self a
                         || Hashtbl.mem seen k
                       then false
                       else (
                         Hashtbl.replace seen k ();
                         true))
                |> String.concat ", "
            in
            let draft_meta : Doc.mail_meta =
              {
                kind = Doc.Mail_draft;
                thread_id = tm.thread_id;
                message_id = "";
                rfc_message_id = src_m.rfc_message_id;
                subject = ensure_re src_m.subject;
                from_addr = default_from;
                to_addrs = src_m.from_addr;
                cc_addrs;
                delivered_to = default_from;
                date_ms = now;
                unread = false;
                in_inbox = false;
                has_html = false;
                message_count = 1;
                attachments = [];
              }
            in
            let draft_blk = Ops.make_block ~now ~mail:(Some draft_meta) "" in
            let d1 = Ops.put_block st.doc draft_blk in
            let next_children =
              match message_block_id with
              | Some mbid -> (
                  match Ops.list_index_of mbid tblk.children with
                  | Some idx ->
                      Ops.list_insert_at (idx + 1) draft_blk.id tblk.children
                  | None -> tblk.children @ [ draft_blk.id ])
              | None -> tblk.children @ [ draft_blk.id ]
            in
            let updated_thread =
              {
                tblk with
                children = next_children;
                collapsed = false;
                mail = Some { tm with unread = false };
                updated_at = now;
              }
            in
            st.doc <- Ops.put_block d1 updated_thread;
            st.focused <-
              Some
                {
                  pane = State.Main_pane;
                  embed_host = None;
                  block_id = draft_blk.id;
                  mode = State.Wysiwyg;
                  caret = `Start;
                };
            save_and_render ();
            render_left_slot ()
        | _ -> ())
    | State.Mail_update_draft_meta
        { block_id; from_addr; to_addrs; cc_addrs; subject } -> (
        match Doc.get_block st.doc block_id with
        | Some ({ mail = Some ({ kind = Doc.Mail_draft; _ } as dm); _ } as blk) ->
            let next_m =
              { dm with from_addr; to_addrs; cc_addrs; subject }
            in
            if next_m <> dm then (
              st.doc <-
                Ops.put_block st.doc
                  { blk with mail = Some next_m; updated_at = now };
              Storage.save_doc st.doc)
        | _ -> ())
    | State.Mail_send_draft block_id -> (
        (* Cancel any prior pending send first *)
        (match st.pending_send with
        | Some (_, tid) ->
            ignore
              (Js.Unsafe.meth_call win "clearTimeout" [| tid |]);
            st.pending_send <- None
        | None -> ());
        match Doc.get_block st.doc block_id with
        | Some { mail = Some ({ kind = Doc.Mail_draft; _ } as dm); _ } ->
            if String.trim dm.to_addrs = "" then
              show_toast "Add a recipient (To) before sending"
            else (
              let tid =
                win##setTimeout
                  (Js.wrap_callback (fun () ->
                       st.pending_send <- None;
                       match Doc.get_block st.doc block_id with
                       | Some
                           ({ mail = Some ({ kind = Doc.Mail_draft; _ } as cur_dm); _ }
                           as cur_blk) ->
                           Storage.send_mail_draft ~draft_block_id:block_id
                             ~from_addr:cur_dm.from_addr ~to_addrs:cur_dm.to_addrs
                             ~cc_addrs:cur_dm.cc_addrs ~subject:cur_dm.subject
                             ~body:cur_blk.content ~thread_id:cur_dm.thread_id
                             ~in_reply_to:cur_dm.rfc_message_id
                             ~references:cur_dm.rfc_message_id (function
                             | Ok msg ->
                                 show_toast msg;
                                 dispatch State.Refresh_mail_status
                             | Error err ->
                                 render_main_slot ();
                                 show_toast ~duration_ms:4500.0
                                   ("Send failed: " ^ err))
                       | _ -> ()))
                  (Js.number_of_float 5000.0)
              in
              st.pending_send <- Some (block_id, Js.Unsafe.inject tid);
              render_main_slot ();
              show_toast ~duration_ms:5100.0
                (Printf.sprintf "Sending to %s in 5s…" dm.to_addrs))
        | _ -> ())
    | State.Mail_cancel_pending_send ->
        (match st.pending_send with
        | Some (_, tid) ->
            ignore (Js.Unsafe.meth_call win "clearTimeout" [| tid |]);
            st.pending_send <- None;
            render_main_slot ();
            show_toast "Send cancelled"
        | None -> ())
    | State.Mail_discard_draft block_id ->
        (match st.pending_send with
        | Some (bid, tid) when bid = block_id ->
            ignore (Js.Unsafe.meth_call win "clearTimeout" [| tid |]);
            st.pending_send <- None
        | _ -> ());
        State.push_undo st;
        let d', _ = Ops.delete_block st.doc block_id ~now in
        st.doc <- d';
        st.focused <- None;
        save_and_render ();
        show_toast "Draft discarded"
    | State.Mail_toggle_unread block_id -> (
        match Doc.get_block st.doc block_id with
        | Some { mail = Some ({ kind = Doc.Mail_thread; unread; _ }); _ } ->
            st.doc <- Ops.set_mail_unread ~now st.doc block_id (not unread);
            save_and_render ();
            render_left_slot ();
            render_topbar ()
        | _ -> ())
    | State.Open_mail_html { message_id; subject; from_addr } ->
        st.mail_html_modal <- Some (message_id, subject, from_addr);
        render_modals ()
    | State.Close_mail_html ->
        st.mail_html_modal <- None;
        render_modals ()

  and reveal_smart_add_block ~(page_id : Doc.page_id) ~(block_id : Doc.block_id) =
    let doc2, expanded = Ops.expand_ancestors st.doc block_id in
    if expanded then (
      st.doc <- doc2;
      Storage.save_doc st.doc);
    let in_right = st.right_open && st.right_active_tab = page_id in
    let target_pane =
      if in_right then State.Right_pane
      else (
        st.main_view <- State.Page_view { page_id; zoom_block_id = None };
        State.Main_pane)
    in
    render_all ();
    ignore
      (win##requestAnimationFrame
         (Js.wrap_callback (fun _ ->
              ignore
                (win##requestAnimationFrame
                   (Js.wrap_callback (fun _ ->
                        Outliner_view.scroll_to_heading_in_pane ~pane:target_pane
                          ~block_id))))))

  and apply_url_deep_link () =
    restoring_from_history := true;
    Fun.protect
      ~finally:(fun () ->
        restoring_from_history := false;
        last_pushed_url := url_of_main_view st.main_view)
      (fun () ->
        try
          let loc = win##.location in
          let search = Js.to_string loc##.search in
          let hash = Js.to_string loc##.hash in
          let qs_raw =
            if String.length search > 1 then search
            else if String.length hash > 1 && hash.[0] = '#' then
              let h = String.sub hash 1 (String.length hash - 1) in
              if String.length h > 0 && h.[0] = '?' then h else "?" ^ h
            else ""
          in
          if qs_raw <> "" then (
            let ctor = Js.Unsafe.get Js.Unsafe.global (Js.string "URLSearchParams") in
            let params =
              Js.Unsafe.new_obj ctor [| Js.Unsafe.inject (Js.string qs_raw) |]
            in
            let get_param k =
              let v : Js.js_string Js.t Js.opt =
                Js.Unsafe.meth_call params "get" [| Js.Unsafe.inject (Js.string k) |]
              in
              match Js.Opt.to_option v with
              | Some s ->
                  let t = String.trim (Js.to_string s) in
                  if t = "" then None else Some t
              | None -> None
            in
            let block_param = get_param "block" in
            let page_param = get_param "page" in
            let zoom_param = get_param "zoom" in
            let view_param = get_param "view" in
            let panel_param = get_param "panel" in
            let mail_param = get_param "mail" in
            let mail_err_param = get_param "mail_error" in
            (match mail_param with
            | Some "connected" ->
                dispatch State.Open_inbox;
                show_toast ~duration_ms:4000.0 "Gmail connected! Syncing your inbox…"
            | _ -> ());
            (match mail_err_param with
            | Some e ->
                dispatch State.Open_inbox;
                show_toast ~duration_ms:4500.0 ("Gmail OAuth error: " ^ e)
            | None -> ());
            (match block_param with
            | Some bid -> (
                (* Resolve page by live block lineage first so links survive page renames & moves *)
                let resolved_pid =
                  match Doc.find_lineage st.doc bid with
                  | Some (pid, _) -> Some pid
                  | None -> (
                      match page_param with
                      | Some pid when Option.is_some (Doc.get_page st.doc pid) ->
                          Some pid
                      | _ -> None)
                in
                match resolved_pid with
                | Some pid ->
                    dispatch (State.Jump_to_agent_edit { page_id = pid; block_id = bid })
                | None -> ())
            | None -> (
                match view_param with
                | Some "pages" -> dispatch State.Open_all_pages
                | Some "templates" ->
                    (match page_param with
                    | Some tid -> dispatch (State.Select_template tid)
                    | None -> dispatch State.Open_templates)
                | _ -> (
                    match page_param with
                    | Some spec -> (
                        let zoom =
                          match zoom_param with
                          | Some zid when Option.is_some (Doc.get_block st.doc zid) ->
                              Some zid
                          | _ -> None
                        in
                        match Doc.get_page st.doc spec with
                        | Some p ->
                            dispatch (State.Open_page { page_id = p.id; zoom })
                        | None -> (
                            match Doc.find_page_by_title st.doc spec with
                            | Some p ->
                                dispatch (State.Open_page { page_id = p.id; zoom })
                            | None -> ()))
                    | None -> ())));
            match panel_param with
            | Some ("ai-edits" | "edits") ->
                dispatch (State.Select_ai_tab State.Ai_edits)
            | _ -> ())
        with _ -> ())
  in

  (* Install Roam-style drag-across-blocks multi-selection listeners *)
  Outliner_view.install_drag_select_listeners st dispatch;

  (* Global paste when a multi-block selection is active (and no text input is focused) *)
  ignore
    (Dom_html.addEventListener doc (Dom.Event.make "paste")
       (Dom_html.handler (fun ev ->
            if Option.is_some st.selection && not (is_any_text_input_focused ())
            then
              try
                let cd = Js.Unsafe.get ev (Js.string "clipboardData") in
                if Js.Optdef.test cd then (
                  let plain_js : Js.js_string Js.t =
                    Js.Unsafe.meth_call cd "getData"
                      [| Js.Unsafe.inject (Js.string "text/plain") |]
                  in
                  let plain = Js.to_string plain_js in
                  if String.trim plain <> "" then (
                    Dom.preventDefault ev;
                    dispatch (State.Selection_paste plain);
                    Js._false)
                  else Js._true)
                else Js._true
              with _ -> Js._true
            else Js._true))
       Js._false);

  (* Clicking outside any block row or selection bar clears multi-block selection *)
  ignore
    (Dom_html.addEventListener doc Dom_html.Event.click
       (Dom_html.handler (fun ev ->
            (match st.selection with
            | None -> ()
            | Some _ -> (
                match Js.Opt.to_option ev##.target with
                | None -> ()
                | Some tgt -> (
                    match Js.Opt.to_option (Dom_html.CoerceTo.element tgt) with
                    | None -> ()
                    | Some el ->
                        let keep =
                          Js.Opt.test
                            (el##closest
                               (Js.string
                                  ".selection-bar, .block-row[data-sel-block], .modal-backdrop, .smart-add-popover"))
                        in
                        if not keep then dispatch (State.Set_selection None))));
            Js._true))
       Js._false);

  (* Global keyboard shortcuts (including multi-block selection actions) *)
  ignore
    (Dom_html.addEventListener doc Dom_html.Event.keydown
       (Dom_html.handler (fun ev ->
            let key = event_key ev in
            let meta_or_ctrl = Js.to_bool ev##.metaKey || Js.to_bool ev##.ctrlKey in
            let shift = Js.to_bool ev##.shiftKey in
            let alt = Js.to_bool ev##.altKey in
            let in_input = is_any_text_input_focused () in
            if key = "Escape" && Option.is_some st.mail_html_modal then (
              Dom.preventDefault ev;
              dispatch State.Close_mail_html;
              Js._false)
            else if key = "Escape" && Option.is_some st.lightbox_image then (
              Dom.preventDefault ev;
              dispatch State.Close_lightbox;
              Js._false)
            else if key = "Escape" && Option.is_some st.streak_modal then (
              Dom.preventDefault ev;
              dispatch State.Close_streak_modal;
              Js._false)
            else if key = "Escape" && st.ai_panel_open then (
              Dom.preventDefault ev;
              dispatch State.Close_ai_panel;
              Js._false)
            else
            match st.snooze_picker with
            | Some sp ->
                if key = "Escape" then (
                  Dom.preventDefault ev;
                  dispatch State.Close_snooze_picker;
                  Js._false)
                else if (not (is_aux_input_focused ())) && key = "ArrowDown" then (
                  Dom.preventDefault ev;
                  dispatch (State.Snooze_picker_select (sp.selected + 1));
                  Js._false)
                else if (not (is_aux_input_focused ())) && key = "ArrowUp" then (
                  Dom.preventDefault ev;
                  dispatch (State.Snooze_picker_select (sp.selected - 1));
                  Js._false)
                else if (not (is_aux_input_focused ())) && key = "Enter" then (
                  Dom.preventDefault ev;
                  let recurrence =
                    shared_recurrence_of_blocks st.doc sp.block_ids
                  in
                  let presets =
                    snooze_presets ~recurrence
                      ~morning_hour:st.doc.settings.morning_hour ()
                  in
                  let len = List.length presets in
                  if len > 0 then (
                    let idx = max 0 (min (len - 1) sp.selected) in
                    let _, _, ts = List.nth presets idx in
                    dispatch
                      (State.Snooze_blocks
                         { block_ids = sp.block_ids; until = Some ts }));
                  Js._false)
                else Js._true
            | None ->
            if meta_or_ctrl && (key = "k" || key = "K") then (
              Dom.preventDefault ev;
              dispatch State.Toggle_cmd_palette;
              Js._false)
            else if meta_or_ctrl && (key = "j" || key = "J") then (
              Dom.preventDefault ev;
              dispatch (State.Toggle_ai_panel (Some State.Ai_smart_add));
              Js._false)
            else if meta_or_ctrl && key = "\\" then (
              Dom.preventDefault ev;
              dispatch State.Toggle_right_pane;
              Js._false)
            else if
              meta_or_ctrl && (key = "z" || key = "Z")
              && not (is_aux_input_focused ())
            then (
              Dom.preventDefault ev;
              dispatch (if shift then State.Redo else State.Undo);
              Js._false)
            else if
              meta_or_ctrl && (key = "y" || key = "Y")
              && not (is_aux_input_focused ())
            then (
              Dom.preventDefault ev;
              dispatch State.Redo;
              Js._false)
            else if Option.is_some st.selection && not in_input then
              match key with
              | "Escape" ->
                  Dom.preventDefault ev;
                  dispatch (State.Set_selection None);
                  Js._false
              | "Backspace" | "Delete" ->
                  Dom.preventDefault ev;
                  dispatch State.Selection_delete;
                  Js._false
              | "Tab" ->
                  Dom.preventDefault ev;
                  dispatch
                    (if shift then State.Selection_outdent
                     else State.Selection_indent);
                  Js._false
              | "Enter" when meta_or_ctrl && shift ->
                  Dom.preventDefault ev;
                  dispatch State.Selection_archive;
                  Js._false
              | ("s" | "S" | "\xc3\x9f") when alt && not meta_or_ctrl ->
                  Dom.preventDefault ev;
                  dispatch State.Selection_snooze;
                  Js._false
              | "Enter" when meta_or_ctrl ->
                  Dom.preventDefault ev;
                  dispatch State.Selection_toggle_todo;
                  Js._false
              | ("c" | "C") when meta_or_ctrl ->
                  Dom.preventDefault ev;
                  dispatch (State.Selection_copy { cut = false });
                  Js._false
              | ("x" | "X") when meta_or_ctrl ->
                  Dom.preventDefault ev;
                  dispatch (State.Selection_copy { cut = true });
                  Js._false
              | "ArrowUp" when shift ->
                  Dom.preventDefault ev;
                  dispatch (State.Extend_selection_vertical (-1));
                  Js._false
              | "ArrowDown" when shift ->
                  Dom.preventDefault ev;
                  dispatch (State.Extend_selection_vertical 1);
                  Js._false
              | ("ArrowUp" | "ArrowLeft") when not shift -> (
                  match st.selection with
                  | Some s ->
                      Dom.preventDefault ev;
                      let target_id =
                        match s.block_ids with
                        | first :: _ -> first
                        | [] -> s.anchor_id
                      in
                      dispatch
                        (State.Focus_block
                           {
                             pane = s.pane;
                             embed_host = s.embed_host;
                             block_id = target_id;
                             mode = State.Wysiwyg;
                             caret = `Start;
                           });
                      Js._false
                  | None -> Js._true)
              | ("ArrowDown" | "ArrowRight") when not shift -> (
                  match st.selection with
                  | Some s ->
                      Dom.preventDefault ev;
                      let target_id =
                        match List.rev s.block_ids with
                        | last :: _ -> last
                        | [] -> s.head_id
                      in
                      dispatch
                        (State.Focus_block
                           {
                             pane = s.pane;
                             embed_host = s.embed_host;
                             block_id = target_id;
                             mode = State.Wysiwyg;
                             caret = `End;
                           });
                      Js._false
                  | None -> Js._true)
              | _ -> Js._true
            else if key = "?" && not in_input then (
              Dom.preventDefault ev;
              dispatch State.Toggle_shortcuts;
              Js._false)
            else if key = "Escape" && st.shortcuts_open then (
              Dom.preventDefault ev;
              dispatch State.Toggle_shortcuts;
              Js._false)
            else Js._true))
       Js._false);

  (* Wall-clock synced 1-second Pomodoro ticker (zero outliner re-renders while ticking,
     and exact catch-up when waking a backgrounded tab or phone screen!). *)
  let tick_pomo () =
    if st.pomo.running then (
      let rem = Doc.effective_pomo_remaining ~now_ms:(now_ms ()) st.doc.pomo in
      st.pomo.remaining_secs <- rem;
      if rem <= 0 then complete_pomo_session ~check_todo:false
      else Pomo_bar.update_live_tick_dom st)
  in
  let check_expired_snoozes () =
    if not st.is_loading then (
      let doc2, woke = Ops.wake_expired_snoozes ~now:(now_ms ()) st.doc in
      if woke > 0 then (
        st.doc <- doc2;
        Storage.save_doc st.doc;
        render_all ()))
  in
  ignore
    (win##setInterval
       (Js.wrap_callback (fun () -> tick_pomo ()))
       (Js.number_of_float 1000.0));
  ignore
    (win##setInterval
       (Js.wrap_callback (fun () -> check_expired_snoozes ()))
       (Js.number_of_float 30_000.0));

  (* Keep mobile keyboard accessory toolbar anchored right above Android soft keyboard *)
  (try
     let vv = Js.Unsafe.get win (Js.string "visualViewport") in
     if Js.Optdef.test vv then (
       let sync_vv () =
         try
           let ih = float_of_int win##.innerHeight in
           let vh = Js.float_of_number (Js.Unsafe.get vv (Js.string "height")) in
           let ot = Js.float_of_number (Js.Unsafe.get vv (Js.string "offsetTop")) in
           let kbd = max 0.0 (ih -. vh -. ot) in
           let style = doc##.documentElement##.style in
           ignore
             (Js.Unsafe.meth_call style "setProperty"
                [|
                  Js.Unsafe.inject (Js.string "--kbd-inset");
                  Js.Unsafe.inject (Js.string (Printf.sprintf "%.0fpx" kbd));
                |])
         with _ -> ()
       in
       sync_vv ();
       ignore
         (Js.Unsafe.meth_call vv "addEventListener"
            [|
              Js.Unsafe.inject (Js.string "resize");
              Js.Unsafe.inject (Js.wrap_callback (fun _ -> sync_vv ()));
            |]);
       ignore
         (Js.Unsafe.meth_call vv "addEventListener"
            [|
              Js.Unsafe.inject (Js.string "scroll");
              Js.Unsafe.inject (Js.wrap_callback (fun _ -> sync_vv ()));
            |]))
   with _ -> ());

  (* Flush any debounced text edit & fast-boot snapshot before tab closes or hides *)
  ignore
    (Dom_html.addEventListener win (Dom.Event.make "beforeunload")
       (Dom_html.handler (fun _ ->
            Storage.flush_all_for_lifecycle ();
            Js._true))
       Js._false);
  ignore
    (Dom_html.addEventListener win (Dom.Event.make "pagehide")
       (Dom_html.handler (fun _ ->
            Storage.flush_all_for_lifecycle ();
            Js._true))
       Js._false);
  ignore
    (Dom_html.addEventListener doc (Dom.Event.make "visibilitychange")
       (Dom_html.handler (fun _ ->
            let hidden : bool =
              Js.to_bool (Js.Unsafe.get doc (Js.string "hidden"))
            in
            if hidden then Storage.flush_all_for_lifecycle ()
            else (
              tick_pomo ();
              check_expired_snoozes ();
              dispatch State.Refresh_agent_edits;
              dispatch State.Refresh_mail_status);
            Js._true))
       Js._false);

  ignore
    (Dom_html.addEventListener win (Dom.Event.make "hashchange")
       (Dom_html.handler (fun _ ->
            if not st.is_loading then apply_url_deep_link ();
            Js._true))
       Js._false);
  ignore
    (Dom_html.addEventListener win (Dom.Event.make "popstate")
       (Dom_html.handler (fun _ ->
            if not st.is_loading then apply_url_deep_link ();
            Js._true))
       Js._false);

  render_all ();

  (* Connect to local Automerge sync daemon if served from daily-driver port,
     or stay safely isolated in localStorage Dev sandbox otherwise.
     When a new app bundle is deployed, auto-reload cleanly across all clients! *)
  let reload_scheduled = ref false in
  let schedule_safe_reload () =
    if not !reload_scheduled then (
      reload_scheduled := true;
      Storage.clear_shell_caches_then (fun () ->
          Cycommon_web.Live_reload.reload_when_idle
            ~last_activity_ms:(fun () -> st.last_edit_ts)
            ()))
  in
  Storage.init_sync
    ~on_doc:(fun d -> dispatch (State.Sync_remote_doc d))
    ~on_status:(fun s -> dispatch (State.Sync_status_changed s))
    ~on_update_available:(fun () ->
      show_toast "Updating cocyrus…";
      schedule_safe_reload ())

let () =
  Dom_html.window##.onload :=
    Dom_html.handler (fun _ ->
        boot ();
        Js._false)
