(* Recursive outliner tree component used in both Main Pane and Right Split Pane.
   Supports:
   - Rich resting rendering & inline-editable live {{query: ...}} / {{embed: ...}} blocks
   - Borderless click-to-edit textareas with Roam/Logseq keyboard controls
   - 60fps HTML5 Drag & Drop (Before / Inside / After) within and across panes
   - Compact hover actions (Mark #today toggle, Start Pomodoro)
   - Floating Slash Command & Wiki-Link Autocomplete popups *)

open Js_of_ocaml
open Cocyrus_core
open Dom_util

(* Module-level drag state to avoid any DOM re-render during dragover *)
type drag_tracker = {
  mutable source_id : Doc.block_id option;
  mutable active_row : Dom_html.divElement Js.t option;
  mutable active_placement : Ops.drop_placement option;
  mutable dragging_node : Dom_html.divElement Js.t option;
}

let drag =
  {
    source_id = None;
    active_row = None;
    active_placement = None;
    dragging_node = None;
  }

let clear_row_drop_classes (row : Dom_html.divElement Js.t) =
  row##.classList##remove (Js.string "drop-before");
  row##.classList##remove (Js.string "drop-inside");
  row##.classList##remove (Js.string "drop-after")

let clear_all_drag_visuals () =
  (match drag.active_row with
  | Some r -> clear_row_drop_classes r
  | None -> ());
  (match drag.dragging_node with
  | Some n -> n##.classList##remove (Js.string "is-dragging")
  | None -> ());
  drag.active_row <- None;
  drag.active_placement <- None;
  drag.dragging_node <- None

let set_row_drop_visual (row : Dom_html.divElement Js.t)
    (placement : Ops.drop_placement) =
  (match drag.active_row with
  | Some prev when prev != row -> clear_row_drop_classes prev
  | _ -> ());
  clear_row_drop_classes row;
  let cls =
    match placement with
    | Ops.Before -> "drop-before"
    | Ops.Inside -> "drop-inside"
    | Ops.After -> "drop-after"
  in
  row##.classList##add (Js.string cls);
  drag.active_row <- Some row;
  drag.active_placement <- Some placement

let detect_slash_trigger text caret =
  let len = min caret (String.length text) in
  let prefix = String.sub text 0 len in
  let rec find_slash i =
    if i < 0 then None
    else
      let c = prefix.[i] in
      if c = '/' then
        if i = 0 || prefix.[i - 1] = ' ' || prefix.[i - 1] = '\n' then
          Some (String.sub prefix (i + 1) (len - (i + 1)))
        else None
      else if c = ' ' || c = '\n' || c = '\t' then None
      else find_slash (i - 1)
  in
  find_slash (len - 1)

let detect_link_trigger text caret =
  let len = min caret (String.length text) in
  let prefix = String.sub text 0 len in
  let rec find_open i =
    if i < 1 then None
    else if prefix.[i] = ']' && prefix.[i - 1] = ']' then None
    else if prefix.[i] = '[' && prefix.[i - 1] = '[' then
      let q = String.sub prefix (i + 1) (len - (i + 1)) in
      if String.contains q '\n' then None else Some q
    else find_open (i - 1)
  in
  find_open (len - 1)

let strip_trailing_slash_token text =
  let len = String.length text in
  let rec find_slash i =
    if i < 0 then None
    else
      let c = text.[i] in
      if c = '/' && (i = 0 || text.[i - 1] = ' ' || text.[i - 1] = '\n') then
        Some i
      else if c = ' ' || c = '\n' then None
      else find_slash (i - 1)
  in
  match find_slash (len - 1) with
  | Some idx -> String.trim (String.sub text 0 idx)
  | None -> text

let complete_link_token text title =
  let len = String.length text in
  let rec find_open i =
    if i < 1 then None
    else if text.[i] = ']' && text.[i - 1] = ']' then None
    else if text.[i] = '[' && text.[i - 1] = '[' then Some (i - 1)
    else find_open (i - 1)
  in
  match find_open (len - 1) with
  | Some idx ->
      let before = String.sub text 0 idx in
      Printf.sprintf "%s[[%s]] " before title
  | None -> Printf.sprintf "%s [[%s]] " text title

type pane_opts = {
  pane : State.pane_id;
  page_id : Doc.page_id;
  zoom_block_id : Doc.block_id option;
  is_daily_note : bool;
  is_template : bool;
}

let context_date_for_page (st : State.t) page_id =
  match Doc.get_page st.doc page_id with
  | Some { kind = Doc.Daily iso; _ } ->
      Option.value (Date.of_iso iso) ~default:st.today
  | _ -> st.today

let host_attr = function None -> "" | Some id -> id

let pane_attr = function State.Main_pane -> "main" | State.Right_pane -> "right"

let is_block_selected (st : State.t) ~pane ~embed_host block_id =
  match st.selection with
  | Some s ->
      s.pane = pane && s.embed_host = embed_host && List.mem block_id s.block_ids
  | None -> false

(* Roam-style drag-across-blocks selection engine.
   Starts passively on mousedown inside any block (resting text or active textarea);
   the instant the pointer crosses into another block, promotes seamlessly to
   multi-block selection at 60fps with zero mid-drag DOM rebuilds. *)
type sel_drag_state = {
  pane : State.pane_id;
  embed_host : Doc.block_id option;
  page_id : Doc.page_id;
  zoom : Doc.block_id option;
  anchor_id : Doc.block_id;
  start_x : float;
  start_y : float;
  mutable max_drag_px : float;
  mutable started_multi : bool;
  mutable last_head : Doc.block_id;
  mutable last_ids : Doc.block_id list;
}

let active_sel_drag : sel_drag_state option ref = ref None
let suppress_next_click : bool ref = ref false
let last_pointer_drag_px : float ref = ref 0.0

(* Defer blur re-renders while a mouse button is held down so switching focus
   from block A to block B (or clicking a button) never destroys the click
   target mid-click before mouseup/click fires! *)
let pointer_is_down : bool ref = ref false

let pending_blur :
    (State.pane_id * Doc.block_id option * Doc.block_id) option ref =
  ref None

(* Active right-margin click-drag inside an open WYSIWYG editor *)
let active_margin_drag : Dom_html.element Js.t option ref = ref None

(* Tracks recent right-margin clicks so double-click in the right margin
   (even across resting -> WYSIWYG DOM swap) reliably selects the entire item. *)
let last_margin_click :
    (State.pane_id * Doc.block_id option * Doc.block_id * float * float * float)
    option
    ref =
  ref None

let list_dom_rows ~pane ~embed_host : (Doc.block_id * Dom_html.element Js.t) list =
  let sel =
    Printf.sprintf {|.block-row[data-sel-pane="%s"][data-sel-host="%s"]|}
      (pane_attr pane) (host_attr embed_host)
  in
  let nodes = doc##querySelectorAll (Js.string sel) in
  let acc = ref [] in
  for i = 0 to nodes##.length - 1 do
    match Js.Opt.to_option (nodes##item i) with
    | Some el -> (
        match Js.Opt.to_option (el##getAttribute (Js.string "data-sel-block")) with
        | Some bid -> acc := (Js.to_string bid, el) :: !acc
        | None -> ())
    | None -> ()
  done;
  List.rev !acc

let slice_block_range rows ~anchor_id ~head_id =
  let ids = List.map fst rows in
  match (Ops.list_index_of anchor_id ids, Ops.list_index_of head_id ids) with
  | Some ia, Some ih ->
      let lo = min ia ih in
      let hi = max ia ih in
      let out = ref [] in
      List.iteri
        (fun i id -> if i >= lo && i <= hi then out := id :: !out)
        ids;
      List.rev !out
  | _ -> [ anchor_id ]

let apply_dom_selection_highlight rows selected_ids =
  let set =
    List.fold_left (fun s id -> Doc.StringSet.add id s) Doc.StringSet.empty selected_ids
  in
  List.iter
    (fun (bid, row_el) ->
      match Js.Opt.to_option row_el##.parentNode with
      | Some parent -> (
          match Js.Opt.to_option (Dom_html.CoerceTo.element parent) with
          | Some pel ->
              if Doc.StringSet.mem bid set then
                pel##.classList##add (Js.string "is-selected")
              else pel##.classList##remove (Js.string "is-selected")
          | None -> ())
      | None -> ())
    rows

let hit_test_row_by_y rows cy =
  match rows with
  | [] -> None
  | (first_id, first_el) :: _ ->
      let first_r = first_el##getBoundingClientRect in
      if cy < Js.to_float first_r##.top then Some first_id
      else
        let best = ref (first_id, Float.infinity) in
        let exact = ref None in
        List.iter
          (fun (bid, el) ->
            let r = el##getBoundingClientRect in
            let t = Js.to_float r##.top in
            let b = Js.to_float r##.bottom in
            if cy >= t && cy <= b then exact := Some bid
            else
              let mid = (t +. b) *. 0.5 in
              let dist = Float.abs (cy -. mid) in
              if dist < snd !best then best := (bid, dist))
          rows;
        match !exact with Some id -> Some id | None -> Some (fst !best)

let target_is_interactive (ev : Dom_html.mouseEvent Js.t) =
  match Js.Opt.to_option ev##.target with
  | None -> false
  | Some tgt -> (
      match Js.Opt.to_option (Dom_html.CoerceTo.element tgt) with
      | None -> false
      | Some el ->
          Js.Opt.test
            (el##closest
               (Js.string
                  "button, a, input, select, .wiki-link, .inline-tag, .inline-pomo, .inline-img-wrap, .block-ref-badge, .query-embed-hdr, .mail-draft-hdr, .mail-msg-hdr")))

let attach_selection_mousedown (st : State.t) dispatch
    (row : Dom_html.divElement Js.t) ~(pane : State.pane_id)
    ~(embed_host : Doc.block_id option) ~(page_id : Doc.page_id)
    ~(zoom : Doc.block_id option) (blk : Doc.block) =
  set_attr row "data-sel-pane" (pane_attr pane);
  set_attr row "data-sel-host" (host_attr embed_host);
  set_attr row "data-sel-block" blk.id;
  ignore
    (Dom_html.addEventListener row Dom_html.Event.mousedown
       (Dom_html.handler (fun ev ->
            if ev##.button <> 0 || target_is_interactive ev then Js._true
            else if Js.to_bool ev##.shiftKey then (
              (* Shift+Click extends multi-block selection from current anchor/focus *)
              let anchor_opt =
                match st.selection with
                | Some s when s.pane = pane && s.embed_host = embed_host ->
                    Some s.anchor_id
                | _ -> (
                    match st.focused with
                    | Some f when f.pane = pane && f.embed_host = embed_host ->
                        Some f.block_id
                    | _ -> None)
              in
              match anchor_opt with
              | Some anchor_id ->
                  Dom.preventDefault ev;
                  Dom_util.clear_browser_selection ();
                  let rows = list_dom_rows ~pane ~embed_host in
                  let block_ids =
                    slice_block_range rows ~anchor_id ~head_id:blk.id
                  in
                  suppress_next_click := true;
                  ignore
                    (win##setTimeout
                       (Js.wrap_callback (fun () -> suppress_next_click := false))
                       (Js.number_of_float 0.0));
                  dispatch
                    (State.Set_selection
                       (Some
                          {
                            pane;
                            embed_host;
                            page_id;
                            zoom;
                            anchor_id;
                            head_id = blk.id;
                            block_ids;
                          }));
                  Js._false
              | None -> Js._true)
            else (
              let sx = Js.float_of_number ev##.clientX in
              let sy = Js.float_of_number ev##.clientY in
              active_sel_drag :=
                Some
                  {
                    pane;
                    embed_host;
                    page_id;
                    zoom;
                    anchor_id = blk.id;
                    start_x = sx;
                    start_y = sy;
                    max_drag_px = 0.0;
                    started_multi = false;
                    last_head = blk.id;
                    last_ids = [ blk.id ];
                  };
              Js._true)))
       Js._false)

let install_drag_select_listeners (st : State.t) dispatch =
  (* Capture-phase mousedown marks pointer_is_down BEFORE any active editor's
     blur event fires, preventing synchronous blur re-renders from detaching
     the element the user is actively clicking on. *)
  ignore
    (Dom_html.addEventListener doc Dom_html.Event.mousedown
       (Dom_html.handler (fun _ ->
            pointer_is_down := true;
            pending_blur := None;
            last_pointer_drag_px := 0.0;
            Js._true))
       Js._true);

  ignore
    (Dom_html.addEventListener win Dom_html.Event.blur
       (Dom_html.handler (fun _ ->
            pointer_is_down := false;
            active_margin_drag := None;
            Js._true))
       Js._false);

  ignore
    (Dom_html.addEventListener doc Dom_html.Event.mousemove
       (Dom_html.handler (fun ev ->
            let buttons : int = Js.Unsafe.get ev (Js.string "buttons") in
            if buttons land 1 = 0 then (
              active_margin_drag := None;
              (match !active_sel_drag with
              | Some _ ->
                  doc##.body##removeAttribute (Js.string "data-block-selecting");
                  active_sel_drag := None
              | None -> ());
              Js._true)
            else
              let cx = Js.float_of_number ev##.clientX in
              let cy = Js.float_of_number ev##.clientY in
              (match !active_sel_drag with
              | None -> (
                  match !active_margin_drag with
                  | Some ed -> Dom_util.extend_selection_to_point ed cx cy
                  | None -> ())
              | Some d -> (
                  let dx = cx -. d.start_x in
                  let dy = cy -. d.start_y in
                  let dist = Float.sqrt ((dx *. dx) +. (dy *. dy)) in
                  if dist > d.max_drag_px then d.max_drag_px <- dist;
                  let rows =
                    list_dom_rows ~pane:d.pane ~embed_host:d.embed_host
                  in
                  match hit_test_row_by_y rows cy with
                  | None -> ()
                  | Some cur_id ->
                      if (not d.started_multi) && cur_id <> d.anchor_id then (
                        d.started_multi <- true;
                        active_margin_drag := None;
                        suppress_next_click := true;
                        pending_blur := None;
                        (* Blur any active editor (textarea or contenteditable) cleanly *)
                        st.is_rendering <- true;
                        Fun.protect
                          ~finally:(fun () -> st.is_rendering <- false)
                          (fun () ->
                            match Js.Opt.to_option doc##.activeElement with
                            | Some el ->
                                ignore (Js.Unsafe.meth_call el "blur" [||])
                            | None -> ());
                        Dom_util.clear_browser_selection ();
                        set_attr doc##.body "data-block-selecting" "true");
                      if d.started_multi then (
                        Dom_util.clear_browser_selection ();
                        let range_ids =
                          slice_block_range rows ~anchor_id:d.anchor_id
                            ~head_id:cur_id
                        in
                        d.last_head <- cur_id;
                        d.last_ids <- range_ids;
                        apply_dom_selection_highlight rows range_ids)
                      else
                        match !active_margin_drag with
                        | Some ed -> Dom_util.extend_selection_to_point ed cx cy
                        | None -> ()));
              Js._true))
       Js._false);

  ignore
    (Dom_html.addEventListener doc Dom_html.Event.mouseup
       (Dom_html.handler (fun _ ->
            pointer_is_down := false;
            active_margin_drag := None;
            (match !active_sel_drag with
            | None -> ()
            | Some d ->
                doc##.body##removeAttribute (Js.string "data-block-selecting");
                active_sel_drag := None;
                last_pointer_drag_px := d.max_drag_px;
                if d.started_multi then (
                  pending_blur := None;
                  Dom_util.clear_browser_selection ();
                  suppress_next_click := true;
                  ignore
                    (win##setTimeout
                       (Js.wrap_callback (fun () -> suppress_next_click := false))
                       (Js.number_of_float 0.0));
                  dispatch
                    (State.Set_selection
                       (Some
                          {
                            pane = d.pane;
                            embed_host = d.embed_host;
                            page_id = d.page_id;
                            zoom = d.zoom;
                            anchor_id = d.anchor_id;
                            head_id = d.last_head;
                            block_ids = d.last_ids;
                          })))
                else if
                  d.max_drag_px > 5.0 && Dom_util.browser_selection_non_empty ()
                then
                  let already_focused =
                    match st.focused with
                    | Some f ->
                        f.pane = d.pane && f.embed_host = d.embed_host
                        && f.block_id = d.anchor_id
                    | None -> false
                  in
                  if not already_focused then
                    let sel_css =
                      Printf.sprintf
                        {|.block-row[data-sel-pane="%s"][data-sel-host="%s"][data-sel-block="%s"] .block-rich-text|}
                        (pane_attr d.pane) (host_attr d.embed_host) d.anchor_id
                    in
                    match Js.Opt.to_option (doc##querySelector (Js.string sel_css)) with
                    | None -> ()
                    | Some rich_el -> (
                        match Dom_util.get_selection_offsets_in rich_el with
                        | Some (s_off, e_off) when e_off > s_off ->
                            pending_blur := None;
                            suppress_next_click := true;
                            ignore
                              (win##setTimeout
                                 (Js.wrap_callback (fun () ->
                                      suppress_next_click := false))
                                 (Js.number_of_float 0.0));
                            dispatch
                              (State.Focus_block
                                 {
                                   pane = d.pane;
                                   embed_host = d.embed_host;
                                   block_id = d.anchor_id;
                                   mode = State.Wysiwyg;
                                   caret = `Range (s_off, e_off);
                                 })
                        | _ -> ()));
            (* Flush any deferred blur AFTER the browser delivers the click event
               (so Focus_block / button onclick runs first on the very first click). *)
            (match !pending_blur with
            | Some (p, eh, bid) ->
                ignore
                  (win##setTimeout
                     (Js.wrap_callback (fun () ->
                          match !pending_blur with
                          | Some (p2, eh2, bid2)
                            when p2 = p && eh2 = eh && bid2 = bid ->
                              pending_blur := None;
                              if not st.is_rendering then
                                dispatch
                                  (State.Blur_block
                                     { pane = p2; embed_host = eh2; block_id = bid2 })
                          | _ -> ()))
                     (Js.number_of_float 0.0))
            | None -> ());
            Js._true))
       Js._false);

  (* Mobile touch gestures:
     - Swipe right on any resting item -> Archive (or Restore if archived)
     - Swipe left on any resting item  -> Snooze picker (or Unsnooze if snoozed)
     Delegated once at document level with zero per-row listener overhead, respecting
     Android's left & right edge back gestures (< 24px), vertical scrolling, active editing,
     and the split-pane divider. *)
  let add_touch_listener name ~passive handler =
    let opts =
      Js.Unsafe.obj [| ("passive", Js.Unsafe.inject (Js.bool passive)) |]
    in
    ignore
      (Js.Unsafe.meth_call doc "addEventListener"
         [|
           Js.Unsafe.inject (Js.string name);
           Js.Unsafe.inject (Js.wrap_callback handler);
           Js.Unsafe.inject opts;
         |])
  in
  let swipe_row : Dom_html.element Js.t option ref = ref None in
  let swipe_node : Dom_html.element Js.t option ref = ref None in
  let swipe_bg : Dom_html.divElement Js.t option ref = ref None in
  let swipe_bid : string ref = ref "" in
  let swipe_archived : bool ref = ref false in
  let swipe_snoozed : bool ref = ref false in
  let swipe_recur : Syntax.recurrence option ref = ref None in
  let swipe_start_x : float ref = ref 0.0 in
  let swipe_start_y : float ref = ref 0.0 in
  let swipe_lock : [ `None | `Vertical | `Right | `Left ] ref = ref `None in
  let swipe_armed : bool ref = ref false in
  let swipe_last_dx : float ref = ref 0.0 in

  let clear_swipe_dom () =
    (match !swipe_bg with
    | Some bg -> (
        match Js.Opt.to_option bg##.parentNode with
        | Some p -> ignore (p##removeChild (bg :> Dom.node Js.t))
        | None -> ())
    | None -> ());
    (match !swipe_node with
    | Some n -> n##.classList##remove (Js.string "is-swiping")
    | None -> ());
    (match !swipe_row with
    | Some r ->
        r##.style##.transform := Js.string "";
        r##.style##.transition := Js.string "";
        r##.style##.opacity := Js.string ""
    | None -> ());
    swipe_bg := None;
    swipe_node := None;
    swipe_row := None;
    swipe_bid := "";
    swipe_lock := `None;
    swipe_armed := false;
    swipe_last_dx := 0.0
  in

  let get_touch_xy (ev : Js.Unsafe.any) : (float * float) option =
    try
      let touches = Js.Unsafe.get ev (Js.string "touches") in
      let len : int = Js.Unsafe.get touches (Js.string "length") in
      if len <> 1 then None
      else
        let t0 = Js.Unsafe.get touches 0 in
        let cx = Js.float_of_number (Js.Unsafe.get t0 (Js.string "clientX")) in
        let cy = Js.float_of_number (Js.Unsafe.get t0 (Js.string "clientY")) in
        Some (cx, cy)
    with _ -> None
  in

  add_touch_listener "touchstart" ~passive:true (fun ev ->
      clear_swipe_dom ();
      match get_touch_xy ev with
      | None -> ()
      | Some (cx, cy) ->
          (* Leave 24px on both screen edges untouched for Android system back-swipe *)
          let vw = float_of_int win##.innerWidth in
          if cx < 24.0 || cx > vw -. 24.0 then ()
          else
            match Js.Opt.to_option (Js.Unsafe.get ev (Js.string "target")) with
            | None -> ()
            | Some tgt -> (
                match Js.Opt.to_option (Dom_html.CoerceTo.element tgt) with
                | None -> ()
                | Some el ->
                    let skip =
                      Js.Opt.test
                        (el##closest
                           (Js.string
                              ".split-resize-handle, .mobile-kbd-toolbar, .modal-backdrop, .floating-menu, .archived-count-pill, .snoozed-count-pill"))
                    in
                    if not skip then
                      match
                        Js.Opt.to_option
                          (el##closest (Js.string ".block-row[data-sel-block]"))
                      with
                      | None -> ()
                      | Some row_el -> (
                          match
                            ( Js.Opt.to_option
                                (row_el##getAttribute (Js.string "data-sel-block")),
                              Js.Opt.to_option row_el##.parentNode )
                          with
                          | Some bid_js, Some pnode -> (
                              match
                                Js.Opt.to_option (Dom_html.CoerceTo.element pnode)
                              with
                              | Some node_el ->
                                  let is_editing =
                                    Js.to_bool
                                      (node_el##.classList##contains
                                         (Js.string "is-editing"))
                                  in
                                  let is_query_node =
                                    Js.to_bool
                                      (node_el##.classList##contains
                                         (Js.string "is-query-node"))
                                  in
                                  let bid = Js.to_string bid_js in
                                  let now = now_ms () in
                                  let eligible, is_arch, is_snz, recur_opt =
                                    match Doc.get_block st.doc bid with
                                    | Some b ->
                                        let ok =
                                          (not is_editing) && (not is_query_node)
                                          && String.trim b.content <> ""
                                          && (not (Query.is_query_block b.content))
                                          && not (Syntax.is_toc_block b.content)
                                        in
                                        let rec_o =
                                          if b.archived then None
                                          else Syntax.parse_recurrence b.content
                                        in
                                        (ok, b.archived, Doc.is_block_snoozed ~now_ms:now b, rec_o)
                                    | None -> (false, false, false, None)
                                  in
                                  if eligible then (
                                    swipe_row := Some row_el;
                                    swipe_node := Some node_el;
                                    swipe_bid := bid;
                                    swipe_archived := is_arch;
                                    swipe_snoozed := is_snz;
                                    swipe_recur := recur_opt;
                                    swipe_start_x := cx;
                                    swipe_start_y := cy;
                                    swipe_lock := `None;
                                    swipe_armed := false;
                                    swipe_last_dx := 0.0)
                              | None -> ())
                          | _ -> ())));

  add_touch_listener "touchmove" ~passive:false (fun ev ->
      match (!swipe_row, !swipe_node) with
      | Some row_el, Some node_el -> (
          if !swipe_lock = `Vertical then ()
          else
            match get_touch_xy ev with
            | None -> swipe_lock := `Vertical
            | Some (cx, cy) ->
                let dx = cx -. !swipe_start_x in
                let dy = cy -. !swipe_start_y in
                if !swipe_lock = `None then (
                  let adx = Float.abs dx in
                  let ady = Float.abs dy in
                  if adx > 12.0 || ady > 12.0 then
                    if adx > ady *. 1.35 && not (dx < 0.0 && !swipe_archived) then (
                      let dir = if dx > 0.0 then `Right else `Left in
                      swipe_lock := dir;
                      suppress_next_click := true;
                      node_el##.classList##add (Js.string "is-swiping");
                      let bg =
                        match dir with
                        | `Right -> (
                            match !swipe_recur with
                            | Some r when not !swipe_archived ->
                                let el = div ~cls:"swipe-archive-bg is-recur" () in
                                append el (svg_icon ~cls:"icon-xs" Icons.repeat);
                                append el
                                  (span ~txt:("Next " ^ r.Syntax.raw_label) ());
                                el
                            | _ ->
                                let el =
                                  div
                                    ~cls:
                                      (Printf.sprintf "swipe-archive-bg%s"
                                         (if !swipe_archived then " is-restore" else ""))
                                    ()
                                in
                                append el
                                  (svg_icon ~cls:"icon-xs"
                                     (if !swipe_archived then Icons.archive_restore
                                      else Icons.archive));
                                append el
                                  (span
                                     ~txt:
                                       (if !swipe_archived then "Restore" else "Archive")
                                     ());
                                el)
                        | `Left ->
                            let el =
                              div
                                ~cls:
                                  (Printf.sprintf "swipe-archive-bg is-snooze%s"
                                     (if !swipe_snoozed then " is-restore" else ""))
                                ()
                            in
                            append el
                              (span
                                 ~txt:
                                   (if !swipe_snoozed then "Unsnooze" else "Snooze")
                                 ());
                            append el (svg_icon ~cls:"icon-xs" Icons.snooze);
                            el
                      in
                      bg##.style##.height :=
                        Js.string (Printf.sprintf "%dpx" row_el##.offsetHeight);
                      ignore
                        (node_el##insertBefore
                           (bg :> Dom.node Js.t)
                           (Js.some (row_el :> Dom.node Js.t)));
                      swipe_bg := Some bg)
                    else swipe_lock := `Vertical);
                match !swipe_lock with
                | (`Right | `Left) as dir ->
                    ignore (Js.Unsafe.meth_call ev "preventDefault" [||]);
                    let mag =
                      match dir with
                      | `Right -> max 0.0 dx
                      | `Left -> max 0.0 (-.dx)
                    in
                    let shift_mag =
                      if mag <= 88.0 then mag
                      else 88.0 +. ((mag -. 88.0) *. 0.32)
                    in
                    let shift_mag = min 124.0 shift_mag in
                    let signed_shift =
                      match dir with `Right -> shift_mag | `Left -> -.shift_mag
                    in
                    swipe_last_dx := mag;
                    row_el##.style##.transition := Js.string "none";
                    row_el##.style##.transform :=
                      Js.string
                        (Printf.sprintf "translate3d(%.1fpx, 0, 0)" signed_shift);
                    let row_w = float_of_int (max 200 row_el##.offsetWidth) in
                    let thresh = min 82.0 (max 62.0 (row_w *. 0.25)) in
                    let now_armed = mag >= thresh in
                    if now_armed <> !swipe_armed then (
                      swipe_armed := now_armed;
                      (match !swipe_bg with
                      | Some bg ->
                          if now_armed then
                            bg##.classList##add (Js.string "is-armed")
                          else bg##.classList##remove (Js.string "is-armed")
                      | None -> ());
                      if now_armed then
                        try
                          let nav =
                            Js.Unsafe.get Js.Unsafe.global (Js.string "navigator")
                          in
                          ignore
                            (Js.Unsafe.meth_call nav "vibrate"
                               [| Js.Unsafe.inject 10 |])
                        with _ -> ())
                | _ -> ())
      | _ -> ());

  let finish_swipe ~cancelled =
    match (!swipe_row, !swipe_lock) with
    | Some row_el, ((`Right | `Left) as dir) ->
        let bid = !swipe_bid in
        let was_snoozed = !swipe_snoozed in
        let armed = (not cancelled) && !swipe_armed in
        let bg_opt = !swipe_bg in
        let node_opt = !swipe_node in
        swipe_row := None;
        swipe_node := None;
        swipe_bg := None;
        swipe_bid := "";
        swipe_lock := `None;
        swipe_armed := false;
        swipe_last_dx := 0.0;
        ignore
          (win##setTimeout
             (Js.wrap_callback (fun () -> suppress_next_click := false))
             (Js.number_of_float 80.0));
        let cleanup_el () =
          (match bg_opt with
          | Some bg -> (
              match Js.Opt.to_option bg##.parentNode with
              | Some p -> ignore (p##removeChild (bg :> Dom.node Js.t))
              | None -> ())
          | None -> ());
          (match node_opt with
          | Some n -> n##.classList##remove (Js.string "is-swiping")
          | None -> ());
          row_el##.style##.transform := Js.string "";
          row_el##.style##.transition := Js.string "";
          row_el##.style##.opacity := Js.string ""
        in
        if armed && bid <> "" then
          match dir with
          | `Right ->
              row_el##.style##.transition :=
                Js.string "transform 130ms ease-out, opacity 130ms ease-out";
              row_el##.style##.transform := Js.string "translate3d(100%, 0, 0)";
              row_el##.style##.opacity := Js.string "0";
              ignore
                (win##setTimeout
                   (Js.wrap_callback (fun () ->
                        cleanup_el ();
                        dispatch (State.Toggle_archive bid)))
                   (Js.number_of_float 130.0))
          | `Left ->
              row_el##.style##.transition :=
                Js.string "transform 150ms cubic-bezier(0.2, 0.9, 0.3, 1)";
              row_el##.style##.transform := Js.string "translate3d(0, 0, 0)";
              ignore
                (win##setTimeout
                   (Js.wrap_callback (fun () ->
                        cleanup_el ();
                        if was_snoozed then
                          dispatch
                            (State.Snooze_blocks
                               { block_ids = [ bid ]; until = None })
                        else dispatch (State.Open_snooze_picker [ bid ])))
                   (Js.number_of_float 140.0))
        else (
          row_el##.style##.transition :=
            Js.string "transform 170ms cubic-bezier(0.2, 0.9, 0.3, 1)";
          row_el##.style##.transform := Js.string "translate3d(0, 0, 0)";
          ignore
            (win##setTimeout
               (Js.wrap_callback (fun () -> cleanup_el ()))
               (Js.number_of_float 175.0)))
    | _ -> clear_swipe_dom ()
  in

  add_touch_listener "touchend" ~passive:true (fun _ ->
      finish_swipe ~cancelled:false);
  add_touch_listener "touchcancel" ~passive:true (fun _ ->
      finish_swipe ~cancelled:true)

let render_editor (st : State.t) dispatch (opts : pane_opts)
    ~(embed_host : Doc.block_id option) ~(nav_page_id : Doc.page_id)
    (blk : Doc.block) =
  let ta = Dom_html.createTextarea doc in
  let meta = Syntax.parse_block_meta blk.content in
  let h_cls =
    match meta.heading with
    | 1 -> " is-h1"
    | 2 -> " is-h2"
    | 3 -> " is-h3"
    | _ -> ""
  in
  set_classes ta ("block-editor" ^ h_cls);
  set_attr ta "rows" "1";
  set_attr ta "spellcheck" "true";
  set_attr ta "data-editor-pane"
    (match opts.pane with State.Main_pane -> "main" | State.Right_pane -> "right");
  set_attr ta "data-editor-host" (host_attr embed_host);
  set_attr ta "data-editor-block" blk.id;
  ta##.value := Js.string blk.content;

  ta##.oninput :=
    Dom_html.handler (fun _ ->
        let content = Js.to_string ta##.value in
        auto_resize_textarea ta;
        dispatch
          (State.Edit_block_live { pane = opts.pane; block_id = blk.id; content });
        let need_trigger_check =
          Option.is_some st.slash_menu || Option.is_some st.link_menu
          || String.contains content '/' || String.contains content '['
        in
        if need_trigger_check then (
          let caret, _ = get_caret ta in
          match detect_slash_trigger content caret with
          | Some q ->
              let x, top_y, bottom_y = get_rect ta in
              dispatch
                (State.Open_slash_menu
                   {
                     pane = opts.pane;
                     embed_host;
                     block_id = blk.id;
                     query = q;
                     selected = 0;
                     x;
                     top_y;
                     bottom_y;
                   })
          | None -> (
              if Option.is_some st.slash_menu then dispatch State.Close_slash_menu;
              match detect_link_trigger content caret with
              | Some q ->
                  let x, top_y, bottom_y = get_rect ta in
                  dispatch
                    (State.Open_link_menu
                       {
                         pane = opts.pane;
                         embed_host;
                         block_id = blk.id;
                         query = q;
                         selected = 0;
                         x;
                         top_y;
                         bottom_y;
                       })
              | None ->
                  if Option.is_some st.link_menu then dispatch State.Close_link_menu));
        Js._true);

  (* Smart paste in Raw mode: clipboard images -> ![alt](api/media/...),
     browser links -> [title](url), URL onto selection -> [sel](url) *)
  ignore
    (Dom_html.addEventListener ta (Dom.Event.make "paste")
       (Dom_html.handler (fun ev ->
            try
              let cd = Js.Unsafe.get ev (Js.string "clipboardData") in
              if Js.Optdef.test cd then
                match extract_clipboard_image cd with
                | Some (file, alt) ->
                    Dom.preventDefault ev;
                    let s, e = get_caret ta in
                    dispatch (State.Show_toast "Uploading image…");
                    Storage.upload_image file (function
                      | Error err -> dispatch (State.Show_toast err)
                      | Ok url ->
                          let connected =
                            Js.to_bool
                              (Js.Unsafe.get ta (Js.string "isConnected"))
                          in
                          if connected then (
                            let cur = Js.to_string ta##.value in
                            let cur_len = String.length cur in
                            let lo = max 0 (min s cur_len) in
                            let hi = max lo (min e cur_len) in
                            let md = Printf.sprintf "![%s](%s)" alt url in
                            let next =
                              String.sub cur 0 lo ^ md
                              ^ String.sub cur hi (cur_len - hi)
                            in
                            ta##.value := Js.string next;
                            set_caret ta (lo + String.length md);
                            auto_resize_textarea ta;
                            dispatch
                              (State.Edit_block_live
                                 {
                                   pane = opts.pane;
                                   block_id = blk.id;
                                   content = next;
                                 });
                            dispatch (State.Show_toast "Image added"))
                          else
                            dispatch
                              (State.Append_image_to_block
                                 { block_id = blk.id; alt; url }));
                    Js._false
                | None -> (
                    let s, e = get_caret ta in
                    let cur = Js.to_string ta##.value in
                    let cur_len = String.length cur in
                    let lo = max 0 (min s cur_len) in
                    let hi = max lo (min e cur_len) in
                    let selected_text = String.sub cur lo (hi - lo) in
                    let plain =
                      try
                        let p : Js.js_string Js.t =
                          Js.Unsafe.meth_call cd "getData"
                            [| Js.Unsafe.inject (Js.string "text/plain") |]
                        in
                        Js.to_string p
                      with _ -> ""
                    in
                    match Markdown.parse_pasted_outline plain with
                    | Some _ ->
                        Dom.preventDefault ev;
                        dispatch
                          (State.Edit_block_live
                             {
                               pane = opts.pane;
                               block_id = blk.id;
                               content = cur;
                             });
                        dispatch
                          (State.Paste_outline
                             {
                               pane = opts.pane;
                               embed_host;
                               block_id = blk.id;
                               prefix = String.sub cur 0 lo;
                               suffix = String.sub cur hi (cur_len - hi);
                               all_selected = lo = 0 && hi = cur_len;
                               raw_text = plain;
                             });
                        Js._false
                    | None -> (
                        match extract_pasted_parts cd ~selected_text with
                    | Some parts ->
                        Dom.preventDefault ev;
                        let md = pasted_parts_to_markdown parts in
                        let ok =
                          try
                            Js.to_bool
                              (Js.Unsafe.meth_call doc "execCommand"
                                 [|
                                   Js.Unsafe.inject (Js.string "insertText");
                                   Js.Unsafe.inject Js._false;
                                   Js.Unsafe.inject (Js.string md);
                                 |])
                          with _ -> false
                        in
                        if not ok then (
                          let next =
                            String.sub cur 0 lo ^ md
                            ^ String.sub cur hi (cur_len - hi)
                          in
                          ta##.value := Js.string next;
                          set_caret ta (lo + String.length md));
                        let content = Js.to_string ta##.value in
                        auto_resize_textarea ta;
                        dispatch
                          (State.Edit_block_live
                             { pane = opts.pane; block_id = blk.id; content });
                        Js._false
                        | None -> Js._true))
              else Js._true
            with _ -> Js._true))
       Js._false);

  ta##.onkeydown :=
    Dom_html.handler (fun ev ->
        let key = event_key ev in
        let meta_or_ctrl = Js.to_bool ev##.metaKey || Js.to_bool ev##.ctrlKey in
        let shift = Js.to_bool ev##.shiftKey in
        let alt = Js.to_bool ev##.altKey in
        let sel_start, sel_end = get_caret ta in
        let text_val = Js.to_string ta##.value in

        (* 1. Intercept when Slash Menu is open *)
        match st.slash_menu with
        | Some sm when sm.block_id = blk.id && sm.embed_host = embed_host -> (
            let items = State.filter_slash_items sm.query in
            let count = List.length items in
            match key with
            | "ArrowDown" when count > 0 ->
                Dom.preventDefault ev;
                dispatch (State.Update_slash_selection ((sm.selected + 1) mod count));
                Js._false
            | "ArrowUp" when count > 0 ->
                Dom.preventDefault ev;
                dispatch
                  (State.Update_slash_selection ((sm.selected - 1 + count) mod count));
                Js._false
            | ("Enter" | "Tab") when count > 0 ->
                Dom.preventDefault ev;
                let idx = max 0 (min (count - 1) sm.selected) in
                let chosen = List.nth items idx in
                dispatch
                  (State.Exec_slash_command
                     {
                       pane = opts.pane;
                       embed_host;
                       block_id = blk.id;
                       cmd_id = chosen.cmd_id;
                     });
                Js._false
            | "Escape" ->
                Dom.preventDefault ev;
                dispatch State.Close_slash_menu;
                Js._false
            | _ -> Js._true)
        | _ -> (
            (* 2. Intercept when Wiki Link Autocomplete is open *)
            match st.link_menu with
            | Some lm when lm.block_id = blk.id && lm.embed_host = embed_host -> (
                let pages =
                  Doc.all_pages st.doc
                  |> List.filter (fun (p : Doc.page) ->
                         lm.query = "" || Doc.contains_ci ~needle:lm.query p.title)
                in
                let candidates =
                  let titles = List.map (fun (p : Doc.page) -> p.title) pages in
                  let trimmed = String.trim lm.query in
                  if
                    trimmed <> ""
                    && not
                         (List.exists
                            (fun t ->
                              String.lowercase_ascii t = String.lowercase_ascii trimmed)
                            titles)
                  then titles @ [ trimmed ]
                  else titles
                in
                let count = List.length candidates in
                match key with
                | "ArrowDown" when count > 0 ->
                    Dom.preventDefault ev;
                    dispatch (State.Update_link_selection ((lm.selected + 1) mod count));
                    Js._false
                | "ArrowUp" when count > 0 ->
                    Dom.preventDefault ev;
                    dispatch
                      (State.Update_link_selection ((lm.selected - 1 + count) mod count));
                    Js._false
                | ("Enter" | "Tab") when count > 0 ->
                    Dom.preventDefault ev;
                    let idx = max 0 (min (count - 1) lm.selected) in
                    let title = List.nth candidates idx in
                    dispatch
                      (State.Exec_link_complete
                         { pane = opts.pane; embed_host; block_id = blk.id; title });
                    Js._false
                | "Escape" ->
                    Dom.preventDefault ev;
                    dispatch State.Close_link_menu;
                    Js._false
                | _ -> Js._true)
            | _ -> (
                (* 3. Standard Outliner Shortcuts *)
                match key with
                | "Enter" when meta_or_ctrl && shift ->
                    Dom.preventDefault ev;
                    dispatch (State.Toggle_archive blk.id);
                    Js._false
                | ("s" | "S" | "\xc3\x9f") when alt && not meta_or_ctrl ->
                    Dom.preventDefault ev;
                    dispatch (State.Open_snooze_picker [ blk.id ]);
                    Js._false
                | "Enter" when meta_or_ctrl ->
                    Dom.preventDefault ev;
                    (match blk.mail with
                    | Some { kind = Doc.Mail_draft; _ } ->
                        dispatch (State.Mail_send_draft blk.id)
                    | _ -> dispatch (State.Toggle_todo blk.id));
                    Js._false
                | "Enter" when not shift -> (
                    match blk.mail with
                    | Some { kind = Doc.Mail_draft; _ } -> Js._true
                    | _ ->
                        Dom.preventDefault ev;
                        dispatch
                          (State.Split_block
                             {
                               pane = opts.pane;
                               embed_host;
                               block_id = blk.id;
                               caret_pos = sel_start;
                             });
                        Js._false)
                | "Tab" when shift ->
                    Dom.preventDefault ev;
                    dispatch
                      (State.Outdent_block
                         {
                           pane = opts.pane;
                           embed_host;
                           block_id = blk.id;
                           zoom = opts.zoom_block_id;
                           caret_pos = sel_start;
                         });
                    Js._false
                | "Tab" ->
                    Dom.preventDefault ev;
                    dispatch
                      (State.Indent_block
                         {
                           pane = opts.pane;
                           embed_host;
                           block_id = blk.id;
                           caret_pos = sel_start;
                         });
                    Js._false
                | "Backspace" when sel_start = 0 && sel_end = 0 -> (
                    match blk.mail with
                    | Some { kind = Doc.Mail_draft; _ } -> Js._true
                    | _ ->
                        Dom.preventDefault ev;
                        dispatch
                          (State.Backspace_start
                             {
                               pane = opts.pane;
                               embed_host;
                               page_id = nav_page_id;
                               zoom = opts.zoom_block_id;
                               block_id = blk.id;
                             });
                        Js._false)
                | "ArrowUp" when alt ->
                    Dom.preventDefault ev;
                    dispatch
                      (State.Move_block
                         {
                           pane = opts.pane;
                           embed_host;
                           block_id = blk.id;
                           delta = -1;
                           caret_pos = sel_start;
                         });
                    Js._false
                | "ArrowDown" when alt ->
                    Dom.preventDefault ev;
                    dispatch
                      (State.Move_block
                         {
                           pane = opts.pane;
                           embed_host;
                           block_id = blk.id;
                           delta = 1;
                           caret_pos = sel_start;
                         });
                    Js._false
                | "ArrowUp" when shift ->
                    if sel_start = 0 then (
                      Dom.preventDefault ev;
                      Dom_html.stopPropagation ev;
                      dispatch
                        (State.Start_selection_from_editor
                           {
                             pane = opts.pane;
                             embed_host;
                             page_id = nav_page_id;
                             zoom = opts.zoom_block_id;
                             anchor_id = blk.id;
                             delta = -1;
                           });
                      Js._false)
                    else Js._true
                | "ArrowDown" when shift ->
                    if sel_end = String.length text_val then (
                      Dom.preventDefault ev;
                      Dom_html.stopPropagation ev;
                      dispatch
                        (State.Start_selection_from_editor
                           {
                             pane = opts.pane;
                             embed_host;
                             page_id = nav_page_id;
                             zoom = opts.zoom_block_id;
                             anchor_id = blk.id;
                             delta = 1;
                           });
                      Js._false)
                    else Js._true
                | "ArrowUp" when not shift ->
                    let before =
                      String.sub text_val 0 (min sel_start (String.length text_val))
                    in
                    if not (String.contains before '\n') then (
                      Dom.preventDefault ev;
                      dispatch
                        (State.Move_focus_vertical
                           {
                             pane = opts.pane;
                             embed_host;
                             page_id = nav_page_id;
                             zoom = opts.zoom_block_id;
                             block_id = blk.id;
                             delta = -1;
                           });
                      Js._false)
                    else Js._true
                | "ArrowDown" when not shift ->
                    let len = String.length text_val in
                    let pos = min sel_end len in
                    let after = String.sub text_val pos (len - pos) in
                    if not (String.contains after '\n') then (
                      Dom.preventDefault ev;
                      dispatch
                        (State.Move_focus_vertical
                           {
                             pane = opts.pane;
                             embed_host;
                             page_id = nav_page_id;
                             zoom = opts.zoom_block_id;
                             block_id = blk.id;
                             delta = 1;
                           });
                      Js._false)
                    else Js._true
                | ("Home" | "End") when not meta_or_ctrl && not alt ->
                    Dom.preventDefault ev;
                    move_textarea_home_end ta ~to_end:(key = "End") ~extend:shift;
                    Js._false
                | ("e" | "E") when meta_or_ctrl ->
                    Dom.preventDefault ev;
                    dispatch (State.Switch_edit_mode State.Wysiwyg);
                    Js._false
                | "." when meta_or_ctrl ->
                    Dom.preventDefault ev;
                    dispatch (State.Toggle_collapse blk.id);
                    Js._false
                | ("p" | "P") when meta_or_ctrl && shift ->
                    Dom.preventDefault ev;
                    dispatch
                      (State.Insert_pomo_and_start
                         { block_id = blk.id; minutes = st.doc.settings.default_pomo_minutes });
                    Js._false
                | "Escape" ->
                    Dom.preventDefault ev;
                    dispatch
                      (State.Blur_block
                         { pane = opts.pane; embed_host; block_id = blk.id });
                    Js._false
                | _ -> Js._true)));

  ta##.onkeypress :=
    Dom_html.handler (fun ev ->
        let key = event_key ev in
        let shift = Js.to_bool ev##.shiftKey in
        if (key = "Enter" || ev##.keyCode = 13) && not shift then (
          Dom.preventDefault ev;
          Js._false)
        else Js._true);

  ta##.onblur :=
    Dom_html.handler (fun _ ->
        if not st.is_rendering then (
          if !pointer_is_down then
            pending_blur := Some (opts.pane, embed_host, blk.id)
          else
            dispatch
              (State.Blur_block
                 { pane = opts.pane; embed_host; block_id = blk.id }));
        Js._true);
  ta

(* WYSIWYG contenteditable editor: preserves heading, checkbox, hidden #today,
   live Pomodoro widget, and rich inline formatting while editing seamlessly.
   Right-click (or ⌘E) drops into raw syntax mode whenever needed. *)
let render_wysiwyg_editor (st : State.t) dispatch (opts : pane_opts)
    ~(embed_host : Doc.block_id option) ~(nav_page_id : Doc.page_id)
    (blk : Doc.block) =
  let parts = Syntax.decompose_wysiwyg blk.content in
  let is_done =
    match parts.todo with Some (Syntax.Done, _) -> true | _ -> false
  in
  let h_cls =
    match parts.heading with
    | 1 -> " is-h1"
    | 2 -> " is-h2"
    | 3 -> " is-h3"
    | _ -> ""
  in
  let wrap =
    div
      ~cls:
        (Printf.sprintf "block-wysiwyg-wrap%s%s" h_cls
           (if is_done then " is-done" else ""))
      ()
  in
  let ed = span ~cls:"block-wysiwyg" () in
  set_attr ed "contenteditable" "true";
  (* Defer macOS/browser spellcheck until first edit so holding Up/Down doesn't
     trigger AppleSpell IPC on every block passed through! *)
  set_attr ed "spellcheck" "false";
  let spellcheck_enabled = ref false in
  set_attr ed "data-editor-mode" "wysiwyg";
  set_attr ed "data-editor-pane" (pane_attr opts.pane);
  set_attr ed "data-editor-host" (host_attr embed_host);
  set_attr ed "data-editor-block" blk.id;
  set_attr ed "data-placeholder" "Type '/' for commands, '[[' to link…";

  let tokens =
    Render_inline.clean_display_tokens (Syntax.parse_inline parts.body)
  in
  Render_inline.render_wysiwyg_tokens st tokens ed;

  let sync_live_content () =
    normalize_wysiwyg_inline_spans ed;
    let body =
      Syntax.hoist_leading_block_prefix
        (Render_inline.serialize_editable_node ed)
    in
    let typed_meta = Syntax.parse_block_meta body in
    let _, typed_pomo = Syntax.strip_pomo_tokens typed_meta.body in
    let promoted =
      typed_meta.heading > 0
      || (Option.is_some typed_meta.todo && Option.is_none parts.todo)
      || (Option.is_some typed_pomo && Option.is_none parts.pomo)
    in
    let full = Syntax.recompose_wysiwyg { parts with body } in
    if promoted then (
      let caret_off, _, _, _, _ = get_editable_caret_info ed in
      let next_parts = Syntax.decompose_wysiwyg full in
      let caret =
        if Option.is_some typed_pomo && Option.is_none parts.pomo then `End
        else
          let stripped = max 0 (String.length body - String.length next_parts.body) in
          `Pos (max 0 (caret_off - stripped))
      in
      dispatch
        (State.Promote_wysiwyg_block
           {
             pane = opts.pane;
             embed_host;
             block_id = blk.id;
             content = full;
             caret;
           }))
    else (
      dispatch
        (State.Edit_block_live { pane = opts.pane; block_id = blk.id; content = full });
      (* Avoid DOM Range cloning + getBoundingClientRect() layout reflow on
         normal typing when no slash/link menu is open and body has no '/' or '['! *)
      let need_trigger_check =
        Option.is_some st.slash_menu || Option.is_some st.link_menu
        || String.contains body '/' || String.contains body '['
      in
      if need_trigger_check then (
        let before_txt = text_before_editable_caret ed in
        match detect_slash_trigger before_txt (String.length before_txt) with
        | Some q ->
            let x, top_y, bottom_y = get_rect ed in
            dispatch
              (State.Open_slash_menu
                 {
                   pane = opts.pane;
                   embed_host;
                   block_id = blk.id;
                   query = q;
                   selected = 0;
                   x;
                   top_y;
                   bottom_y;
                 })
        | None -> (
            if Option.is_some st.slash_menu then dispatch State.Close_slash_menu;
            match detect_link_trigger before_txt (String.length before_txt) with
            | Some q ->
                let x, top_y, bottom_y = get_rect ed in
                dispatch
                  (State.Open_link_menu
                     {
                       pane = opts.pane;
                       embed_host;
                       block_id = blk.id;
                       query = q;
                       selected = 0;
                       x;
                       top_y;
                       bottom_y;
                     })
            | None ->
                if Option.is_some st.link_menu then dispatch State.Close_link_menu)))
  in

  ignore
    (Dom_html.addEventListener ed (Dom.Event.make "input")
       (Dom_html.handler (fun _ ->
            if not !spellcheck_enabled then (
              spellcheck_enabled := true;
              set_attr ed "spellcheck" "true");
            sync_live_content ();
            Js._true))
       Js._false);

  (* Smart paste: clipboard images -> uploaded ![alt](api/media/...) inline preview,
     browser links -> live [title](url) links (and wrap selected text on URL paste),
     otherwise clean plain text so arbitrary external HTML never pollutes the outline. *)
  ignore
    (Dom_html.addEventListener ed (Dom.Event.make "paste")
       (Dom_html.handler (fun ev ->
            try
              let cd = Js.Unsafe.get ev (Js.string "clipboardData") in
              if Js.Optdef.test cd then (
                Dom.preventDefault ev;
                match extract_clipboard_image cd with
                | Some (file, alt) ->
                    dispatch (State.Show_toast "Uploading image…");
                    Storage.upload_image file (function
                      | Error err -> dispatch (State.Show_toast err)
                      | Ok url ->
                          if insert_image_in_editable ed ~url ~alt then (
                            sync_live_content ();
                            dispatch (State.Show_toast "Image added"))
                          else
                            dispatch
                              (State.Append_image_to_block
                                 { block_id = blk.id; alt; url }));
                    Js._false
                | None ->
                    let plain_js : Js.js_string Js.t =
                      Js.Unsafe.meth_call cd "getData"
                        [| Js.Unsafe.inject (Js.string "text/plain") |]
                    in
                    let plain = Js.to_string plain_js in
                    (match Markdown.parse_pasted_outline plain with
                    | Some _ ->
                        let before_body, after_body =
                          match clone_editable_split ed with
                          | Some (b_frag, a_frag) ->
                              ( Render_inline.serialize_editable_node b_frag,
                                Render_inline.serialize_editable_node a_frag )
                          | None ->
                              (Render_inline.serialize_editable_node ed, "")
                        in
                        sync_live_content ();
                        let all_selected =
                          String.trim before_body = ""
                          && String.trim after_body = ""
                        in
                        let prefix =
                          if all_selected then ""
                          else
                            Syntax.recompose_wysiwyg
                              { parts with body = before_body }
                        in
                        dispatch
                          (State.Paste_outline
                             {
                               pane = opts.pane;
                               embed_host;
                               block_id = blk.id;
                               prefix;
                               suffix = after_body;
                               all_selected;
                               raw_text = plain;
                             })
                    | None ->
                        let selected_text =
                          try
                            let sel =
                              Js.Unsafe.meth_call win "getSelection" [||]
                            in
                            let s : Js.js_string Js.t =
                              Js.Unsafe.meth_call sel "toString" [||]
                            in
                            Js.to_string s
                          with _ -> ""
                        in
                        (match extract_pasted_parts cd ~selected_text with
                        | Some parts ->
                            if not (insert_pasted_parts_in_editable ed parts)
                            then
                              let md = pasted_parts_to_markdown parts in
                              ignore
                                (Js.Unsafe.meth_call doc "execCommand"
                                   [|
                                     Js.Unsafe.inject (Js.string "insertText");
                                     Js.Unsafe.inject Js._false;
                                     Js.Unsafe.inject (Js.string md);
                                   |])
                        | None ->
                            ignore
                              (Js.Unsafe.meth_call doc "execCommand"
                                 [|
                                   Js.Unsafe.inject (Js.string "insertText");
                                   Js.Unsafe.inject Js._false;
                                   Js.Unsafe.inject plain_js;
                                 |]));
                        sync_live_content ());
                    Js._false)
              else Js._true
            with _ -> Js._true))
       Js._false);

  ed##.onkeydown :=
    Dom_html.handler (fun ev ->
        let key = event_key ev in
        let meta_or_ctrl = Js.to_bool ev##.metaKey || Js.to_bool ev##.ctrlKey in
        let shift = Js.to_bool ev##.shiftKey in
        let alt = Js.to_bool ev##.altKey in
        (* Lazy caret measurement: avoids forcing getBoundingClientRect() layout
           reflow on normal character typing or Left/Right arrow movement! *)
        let caret_info = lazy (get_editable_caret_info ed) in
        let get_ci () = Lazy.force caret_info in

        (* 1. Slash Menu navigation *)
        match st.slash_menu with
        | Some sm when sm.block_id = blk.id && sm.embed_host = embed_host -> (
            let items = State.filter_slash_items sm.query in
            let count = List.length items in
            match key with
            | "ArrowDown" when count > 0 ->
                Dom.preventDefault ev;
                dispatch (State.Update_slash_selection ((sm.selected + 1) mod count));
                Js._false
            | "ArrowUp" when count > 0 ->
                Dom.preventDefault ev;
                dispatch
                  (State.Update_slash_selection ((sm.selected - 1 + count) mod count));
                Js._false
            | ("Enter" | "Tab") when count > 0 ->
                Dom.preventDefault ev;
                let idx = max 0 (min (count - 1) sm.selected) in
                let chosen = List.nth items idx in
                dispatch
                  (State.Exec_slash_command
                     {
                       pane = opts.pane;
                       embed_host;
                       block_id = blk.id;
                       cmd_id = chosen.cmd_id;
                     });
                Js._false
            | "Escape" ->
                Dom.preventDefault ev;
                dispatch State.Close_slash_menu;
                Js._false
            | _ -> Js._true)
        | _ -> (
            (* 2. Wiki Link Autocomplete navigation *)
            match st.link_menu with
            | Some lm when lm.block_id = blk.id && lm.embed_host = embed_host -> (
                let pages =
                  Doc.all_pages st.doc
                  |> List.filter (fun (p : Doc.page) ->
                         lm.query = "" || Doc.contains_ci ~needle:lm.query p.title)
                in
                let candidates =
                  let titles = List.map (fun (p : Doc.page) -> p.title) pages in
                  let trimmed = String.trim lm.query in
                  if
                    trimmed <> ""
                    && not
                         (List.exists
                            (fun t ->
                              String.lowercase_ascii t = String.lowercase_ascii trimmed)
                            titles)
                  then titles @ [ trimmed ]
                  else titles
                in
                let count = List.length candidates in
                match key with
                | "ArrowDown" when count > 0 ->
                    Dom.preventDefault ev;
                    dispatch (State.Update_link_selection ((lm.selected + 1) mod count));
                    Js._false
                | "ArrowUp" when count > 0 ->
                    Dom.preventDefault ev;
                    dispatch
                      (State.Update_link_selection ((lm.selected - 1 + count) mod count));
                    Js._false
                | ("Enter" | "Tab") when count > 0 ->
                    Dom.preventDefault ev;
                    let idx = max 0 (min (count - 1) lm.selected) in
                    let title = List.nth candidates idx in
                    dispatch
                      (State.Exec_link_complete
                         { pane = opts.pane; embed_host; block_id = blk.id; title });
                    Js._false
                | "Escape" ->
                    Dom.preventDefault ev;
                    dispatch State.Close_link_menu;
                    Js._false
                | _ -> Js._true)
            | _ -> (
                (* 3. WYSIWYG Outliner & Formatting Shortcuts *)
                match key with
                | ("b" | "B") when meta_or_ctrl ->
                    Dom.preventDefault ev;
                    ignore
                      (Js.Unsafe.meth_call doc "execCommand"
                         [| Js.Unsafe.inject (Js.string "bold") |]);
                    sync_live_content ();
                    Js._false
                | ("i" | "I") when meta_or_ctrl ->
                    Dom.preventDefault ev;
                    ignore
                      (Js.Unsafe.meth_call doc "execCommand"
                         [| Js.Unsafe.inject (Js.string "italic") |]);
                    sync_live_content ();
                    Js._false
                | ("h" | "H")
                  when (Js.to_bool ev##.ctrlKey && not (Js.to_bool ev##.metaKey))
                       || (Js.to_bool ev##.metaKey && shift) ->
                    Dom.preventDefault ev;
                    if toggle_selection_highlight ed then sync_live_content ();
                    Js._false
                | ("Home" | "End") when not meta_or_ctrl && not alt ->
                    Dom.preventDefault ev;
                    move_editable_home_end ed ~to_end:(key = "End") ~extend:shift;
                    Js._false
                | ("e" | "E") when meta_or_ctrl ->
                    Dom.preventDefault ev;
                    dispatch (State.Switch_edit_mode State.Raw);
                    Js._false
                | "Enter" when meta_or_ctrl && shift ->
                    Dom.preventDefault ev;
                    dispatch (State.Toggle_archive blk.id);
                    Js._false
                | ("s" | "S" | "\xc3\x9f") when alt && not meta_or_ctrl ->
                    Dom.preventDefault ev;
                    dispatch (State.Open_snooze_picker [ blk.id ]);
                    Js._false
                | "Enter" when meta_or_ctrl ->
                    Dom.preventDefault ev;
                    (match blk.mail with
                    | Some { kind = Doc.Mail_draft; _ } ->
                        dispatch (State.Mail_send_draft blk.id)
                    | _ -> dispatch (State.Toggle_todo blk.id));
                    Js._false
                | "Enter" when not shift -> (
                    match blk.mail with
                    | Some { kind = Doc.Mail_draft; _ } ->
                        Dom.preventDefault ev;
                        ignore
                          (Js.Unsafe.meth_call doc "execCommand"
                             [| Js.Unsafe.inject (Js.string "insertLineBreak") |]);
                        sync_live_content ();
                        Js._false
                    | _ ->
                        Dom.preventDefault ev;
                        let caret_off, sel_len, _, _, _ = get_ci () in
                        let before_body, after_body =
                          match clone_editable_split ed with
                          | Some (b_frag, a_frag) ->
                              ( Render_inline.serialize_editable_node b_frag,
                                Render_inline.serialize_editable_node a_frag )
                          | None -> (Render_inline.serialize_editable_node ed, "")
                        in
                        let at_start =
                          caret_off = 0 && sel_len = 0 && String.trim after_body <> ""
                        in
                        let before_content =
                          Syntax.recompose_wysiwyg { parts with body = before_body }
                        in
                        dispatch
                          (State.Split_block_explicit
                             {
                               pane = opts.pane;
                               embed_host;
                               block_id = blk.id;
                               at_start;
                               before_content;
                               after_content = after_body;
                             });
                        Js._false)
                | "Tab" when shift ->
                    Dom.preventDefault ev;
                    let caret_off, _, _, _, _ = get_ci () in
                    dispatch
                      (State.Outdent_block
                         {
                           pane = opts.pane;
                           embed_host;
                           block_id = blk.id;
                           zoom = opts.zoom_block_id;
                           caret_pos = caret_off;
                         });
                    Js._false
                | "Tab" ->
                    Dom.preventDefault ev;
                    let caret_off, _, _, _, _ = get_ci () in
                    dispatch
                      (State.Indent_block
                         {
                           pane = opts.pane;
                           embed_host;
                           block_id = blk.id;
                           caret_pos = caret_off;
                         });
                    Js._false
                | "Backspace" ->
                    let caret_off, sel_len, total_len, _, _ = get_ci () in
                    if caret_off = 0 && sel_len = 0 then (
                      Dom.preventDefault ev;
                      let body = Render_inline.serialize_editable_node ed in
                      if parts.heading > 0 then
                        let unwrapped =
                          Syntax.recompose_wysiwyg { parts with heading = 0; body }
                        in
                        dispatch
                          (State.Promote_wysiwyg_block
                             {
                               pane = opts.pane;
                               embed_host;
                               block_id = blk.id;
                               content = unwrapped;
                               caret = `Start;
                             })
                      else if
                        Option.is_some parts.todo
                        && (total_len > 0 || Option.is_none embed_host)
                      then
                        let unwrapped =
                          Syntax.recompose_wysiwyg { parts with todo = None; body }
                        in
                        dispatch
                          (State.Promote_wysiwyg_block
                             {
                               pane = opts.pane;
                               embed_host;
                               block_id = blk.id;
                               content = unwrapped;
                               caret = `Start;
                             })
                      else (
                        match blk.mail with
                        | Some { kind = Doc.Mail_draft; _ } -> ()
                        | _ ->
                            if
                              Option.is_some parts.todo && total_len = 0
                              && blk.children = []
                            then
                              dispatch
                                (State.Edit_block_live
                                   { pane = opts.pane; block_id = blk.id; content = "" });
                            dispatch
                              (State.Backspace_start
                                 {
                                   pane = opts.pane;
                                   embed_host;
                                   page_id = nav_page_id;
                                   zoom = opts.zoom_block_id;
                                   block_id = blk.id;
                                 }));
                      Js._false)
                    else Js._true
                | "ArrowUp" when alt ->
                    Dom.preventDefault ev;
                    let caret_off, _, _, _, _ = get_ci () in
                    dispatch
                      (State.Move_block
                         {
                           pane = opts.pane;
                           embed_host;
                           block_id = blk.id;
                           delta = -1;
                           caret_pos = caret_off;
                         });
                    Js._false
                | "ArrowDown" when alt ->
                    Dom.preventDefault ev;
                    let caret_off, _, _, _, _ = get_ci () in
                    dispatch
                      (State.Move_block
                         {
                           pane = opts.pane;
                           embed_host;
                           block_id = blk.id;
                           delta = 1;
                           caret_pos = caret_off;
                         });
                    Js._false
                | "ArrowUp" when shift ->
                    let caret_off, _, _, _, _ = get_ci () in
                    if caret_off = 0 then (
                      Dom.preventDefault ev;
                      Dom_html.stopPropagation ev;
                      dispatch
                        (State.Start_selection_from_editor
                           {
                             pane = opts.pane;
                             embed_host;
                             page_id = nav_page_id;
                             zoom = opts.zoom_block_id;
                             anchor_id = blk.id;
                             delta = -1;
                           });
                      Js._false)
                    else Js._true
                | "ArrowDown" when shift ->
                    let caret_off, sel_len, total_len, _, _ = get_ci () in
                    if caret_off + sel_len >= total_len then (
                      Dom.preventDefault ev;
                      Dom_html.stopPropagation ev;
                      dispatch
                        (State.Start_selection_from_editor
                           {
                             pane = opts.pane;
                             embed_host;
                             page_id = nav_page_id;
                             zoom = opts.zoom_block_id;
                             anchor_id = blk.id;
                             delta = 1;
                           });
                      Js._false)
                    else Js._true
                | "ArrowUp" when not shift ->
                    let _, _, _, at_first, _ = get_ci () in
                    if at_first then (
                      Dom.preventDefault ev;
                      dispatch
                        (State.Move_focus_vertical
                           {
                             pane = opts.pane;
                             embed_host;
                             page_id = nav_page_id;
                             zoom = opts.zoom_block_id;
                             block_id = blk.id;
                             delta = -1;
                           });
                      Js._false)
                    else Js._true
                | "ArrowDown" when not shift ->
                    let _, _, _, _, at_last = get_ci () in
                    if at_last then (
                      Dom.preventDefault ev;
                      dispatch
                        (State.Move_focus_vertical
                           {
                             pane = opts.pane;
                             embed_host;
                             page_id = nav_page_id;
                             zoom = opts.zoom_block_id;
                             block_id = blk.id;
                             delta = 1;
                           });
                      Js._false)
                    else Js._true
                | "." when meta_or_ctrl ->
                    Dom.preventDefault ev;
                    dispatch (State.Toggle_collapse blk.id);
                    Js._false
                | ("p" | "P") when meta_or_ctrl && shift ->
                    Dom.preventDefault ev;
                    dispatch
                      (State.Insert_pomo_and_start
                         { block_id = blk.id; minutes = st.doc.settings.default_pomo_minutes });
                    Js._false
                | "Escape" ->
                    Dom.preventDefault ev;
                    dispatch
                      (State.Blur_block
                         { pane = opts.pane; embed_host; block_id = blk.id });
                    Js._false
                | _ -> Js._true)));

  ed##.onkeypress :=
    Dom_html.handler (fun ev ->
        let key = event_key ev in
        let shift = Js.to_bool ev##.shiftKey in
        if (key = "Enter" || ev##.keyCode = 13) && not shift then (
          Dom.preventDefault ev;
          Js._false)
        else Js._true);

  ignore
    (Dom_html.addEventListener ed Dom_html.Event.blur
       (Dom_html.handler (fun _ ->
            if not st.is_rendering then (
              if !pointer_is_down then
                pending_blur := Some (opts.pane, embed_host, blk.id)
              else
                dispatch
                  (State.Blur_block
                     { pane = opts.pane; embed_host; block_id = blk.id }));
            Js._true))
       Js._false);

  (* Click, click-drag, and double-click in the right margin past the end of
     an active WYSIWYG item: single-click/drag starts live text selection from
     the line end, and double-click selects the entire item. *)
  let handle_margin_mousedown (ev : Dom_html.mouseEvent Js.t) =
    if ev##.button <> 0 || Js.to_bool ev##.shiftKey then Js._true
    else
      let inside_ed_or_interactive =
        match Js.Opt.to_option ev##.target with
        | None -> false
        | Some tgt ->
            let in_ed : bool =
              Js.to_bool
                (Js.Unsafe.meth_call ed "contains" [| Js.Unsafe.inject tgt |])
            in
            in_ed || target_is_interactive ev
      in
      if inside_ed_or_interactive then Js._true
      else (
        Dom.preventDefault ev;
        focus_no_scroll ed;
        let cx = Js.float_of_number ev##.clientX in
        let cy = Js.float_of_number ev##.clientY in
        let detail : int = Js.Unsafe.get ev (Js.string "detail") in
        let now = now_ms () in
        let is_dbl =
          detail >= 2
          ||
          match !last_margin_click with
          | Some (p, eh, bid, ts, lx, ly) ->
              p = opts.pane && eh = embed_host && bid = blk.id
              && now -. ts < 450.0
              && Float.abs (cx -. lx) < 12.0
              && Float.abs (cy -. ly) < 12.0
          | None -> false
        in
        if is_dbl then (
          last_margin_click := None;
          active_margin_drag := None;
          select_all_in_editable ed)
        else (
          last_margin_click :=
            Some (opts.pane, embed_host, blk.id, now, cx, cy);
          place_caret_near_point_editable ed cx cy;
          active_margin_drag := Some ed);
        Js._false)
  in
  wrap##.onmousedown := Dom_html.handler handle_margin_mousedown;

  append wrap ed;
  let pomo_mins_opt =
    match parts.pomo with
    | Some mins -> Some mins
    | None ->
        if blk.pomo_done > 0 || State.is_block_pomo_active st blk.id then
          Some st.doc.settings.default_pomo_minutes
        else None
  in
  (match pomo_mins_opt with
  | Some mins ->
      if parts.body <> "" then append wrap (text " ");
      append wrap (Render_inline.render_pomo_widget st dispatch blk mins)
  | None -> ());
  (wrap, handle_margin_mousedown)

let attach_drag_and_drop (st : State.t) dispatch
    (node_el : Dom_html.divElement Js.t) (row : Dom_html.divElement Js.t)
    (bullet_btn : Dom_html.buttonElement Js.t) (blk : Doc.block) =
  set_attr bullet_btn "draggable" "true";

  ignore
    (Dom_html.addEventListener bullet_btn Dom_html.Event.dragstart
       (Dom_html.handler (fun ev ->
            drag.source_id <- Some blk.id;
            drag.dragging_node <- Some node_el;
            node_el##.classList##add (Js.string "is-dragging");
            (try
               let dt = Js.Unsafe.get ev (Js.string "dataTransfer") in
               if Js.Optdef.test dt then (
                 Js.Unsafe.set dt (Js.string "effectAllowed") (Js.string "move");
                 ignore
                   (Js.Unsafe.meth_call dt "setData"
                      [|
                        Js.Unsafe.inject (Js.string "text/plain");
                        Js.Unsafe.inject (Js.string blk.id);
                      |]))
             with _ -> ());
            Js._true))
       Js._false);

  ignore
    (Dom_html.addEventListener bullet_btn Dom_html.Event.dragend
       (Dom_html.handler (fun _ ->
            clear_all_drag_visuals ();
            drag.source_id <- None;
            Js._true))
       Js._false);

  ignore
    (Dom_html.addEventListener row Dom_html.Event.dragover
       (Dom_html.handler (fun ev ->
            match drag.source_id with
            | Some src_id when src_id <> blk.id ->
                let moving_ids =
                  match st.selection with
                  | Some s when List.mem src_id s.block_ids -> s.block_ids
                  | _ -> [ src_id ]
                in
                let src_sub = Doc.subtree_ids st.doc moving_ids in
                if List.mem blk.id src_sub then Js._true
                else (
                  Dom.preventDefault ev;
                  Dom_html.stopPropagation ev;
                  (try
                     let dt = Js.Unsafe.get ev (Js.string "dataTransfer") in
                     if Js.Optdef.test dt then
                       Js.Unsafe.set dt (Js.string "dropEffect") (Js.string "move")
                   with _ -> ());
                  let r = row##getBoundingClientRect in
                  let top = Js.to_float r##.top in
                  let bottom = Js.to_float r##.bottom in
                  let left = Js.to_float r##.left in
                  let h = max 1.0 (bottom -. top) in
                  let cy = Js.float_of_number ev##.clientY in
                  let cx = Js.float_of_number ev##.clientX in
                  let rel_y = (cy -. top) /. h in
                  let rel_x = cx -. left in
                  let placement =
                    if rel_y < 0.28 then Ops.Before
                    else if rel_y > 0.72 && rel_x < 52.0 then Ops.After
                    else Ops.Inside
                  in
                  set_row_drop_visual row placement;
                  Js._false)
            | _ -> Js._true))
       Js._false);

  ignore
    (Dom_html.addEventListener row Dom_html.Event.dragleave
       (Dom_html.handler (fun _ ->
            (match drag.active_row with
            | Some r when r == row ->
                clear_row_drop_classes row;
                drag.active_row <- None
            | _ -> ());
            Js._true))
       Js._false);

  ignore
    (Dom_html.addEventListener row Dom_html.Event.drop
       (Dom_html.handler (fun ev ->
            let src_opt =
              match drag.source_id with
              | Some id -> Some id
              | None -> (
                  try
                    let dt = Js.Unsafe.get ev (Js.string "dataTransfer") in
                    if Js.Optdef.test dt then
                      let s : Js.js_string Js.t =
                        Js.Unsafe.meth_call dt "getData"
                          [| Js.Unsafe.inject (Js.string "text/plain") |]
                      in
                      let s = Js.to_string s in
                      if s = "" then None else Some s
                    else None
                  with _ -> None)
            in
            let placement =
              Option.value drag.active_placement ~default:Ops.After
            in
            clear_all_drag_visuals ();
            drag.source_id <- None;
            match src_opt with
            | Some source_id when source_id <> blk.id ->
                Dom.preventDefault ev;
                Dom_html.stopPropagation ev;
                dispatch
                  (State.Drop_block { source_id; target_id = blk.id; placement });
                Js._false
            | _ -> Js._true))
       Js._false)

let attach_raw_contextmenu dispatch (row : #Dom_html.element Js.t)
    ~(pane : State.pane_id) ~(embed_host : Doc.block_id option)
    (block_id : Doc.block_id) =
  ignore
    (Dom_html.addEventListener row (Dom.Event.make "contextmenu")
       (Dom_html.handler (fun ev ->
            Dom.preventDefault ev;
            Dom_html.stopPropagation ev;
            pending_blur := None;
            pointer_is_down := false;
            dispatch
              (State.Focus_block
                 { pane; embed_host; block_id; mode = State.Raw; caret = `End });
            Js._false))
       Js._false)

let make_raw_badge dispatch =
  let b =
    btn ~cls:"raw-mode-badge"
      ~title:"Editing raw syntax — click or press ⌘E for WYSIWYG"
      ~txt:"RAW"
      ~on_click:(fun ev ->
        Dom_html.stopPropagation ev;
        dispatch (State.Switch_edit_mode State.Wysiwyg))
      ()
  in
  b##.onmousedown :=
    Dom_html.handler (fun ev ->
        Dom.preventDefault ev;
        Js._false);
  b

(* Direct O(1) DOM node registries for normal and transcluded rows: avoids
   document.querySelector scans and full-pane rebuilds on arrow navigation! *)
type embed_node_entry = {
  node_el : Dom_html.divElement Js.t;
  source_page_id : Doc.page_id;
  ancestor_labels : string list;
  depth : int;
}

type row_context =
  | Normal_row
  | Embed_row of {
      query_blk_id : Doc.block_id;
      source_page : Doc.page;
      ancestor_labels : string list;
    }

type rendered_node = {
  el : Dom_html.divElement Js.t;
  blk : Doc.block;
  depth : int;
  edit_mode : State.edit_mode option;
  is_selected : bool;
  is_pomo_active : bool;
  has_active_children : bool;
  snoozed_ids : Doc.block_id list;
  archived_ids : Doc.block_id list;
  snoozed_open : bool;
  archived_open : bool;
  derived_sig : string;
}

type rendered_tree = {
  container : Dom_html.divElement Js.t;
  page_id : Doc.page_id;
  zoom_block_id : Doc.block_id option;
  snoozed_roots : Doc.block_id list;
  archived_roots : Doc.block_id list;
  snoozed_open : bool;
  archived_open : bool;
  inbox_filter : [ `All | `Unread ];
  inbox_visible_limit : int;
  inbox_remaining : int;
}

let node_dom_index : (string, rendered_node) Hashtbl.t = Hashtbl.create 512

let embed_dom_index : (string, embed_node_entry) Hashtbl.t = Hashtbl.create 128

let main_rendered_tree : rendered_tree option ref = ref None
let right_rendered_tree : rendered_tree option ref = ref None

let set_rendered_tree pane t =
  match pane with
  | State.Main_pane -> main_rendered_tree := Some t
  | State.Right_pane -> right_rendered_tree := Some t

let get_rendered_tree = function
  | State.Main_pane -> !main_rendered_tree
  | State.Right_pane -> !right_rendered_tree

let node_index_key pane bid = pane_attr pane ^ ":" ^ bid

let embed_index_key pane query_blk_id bid =
  pane_attr pane ^ ":" ^ query_blk_id ^ ":" ^ bid

let clear_node_index_for_pane pane =
  (match pane with
  | State.Main_pane -> main_rendered_tree := None
  | State.Right_pane -> right_rendered_tree := None);
  let pref = pane_attr pane ^ ":" in
  let plen = String.length pref in
  let clear_tbl tbl =
    let to_rm = ref [] in
    Hashtbl.iter
      (fun k _ ->
        if String.length k >= plen && String.sub k 0 plen = pref then
          to_rm := k :: !to_rm)
      tbl;
    List.iter (Hashtbl.remove tbl) !to_rm
  in
  clear_tbl node_dom_index;
  clear_tbl embed_dom_index

(* Collect active headings up to [max_level] on [opts.page_id] / [zoom_block_id].
   Single source of truth used by both [compute_derived_sig] and [render_toc_widget]. *)
let collect_toc_headings (st : State.t) (opts : pane_opts) ~now
    ~(self_id : Doc.block_id) ~(max_level : int) :
    (Doc.block_id * int * string) list =
  let root_ids =
    match opts.zoom_block_id with
    | Some zid -> (
        match Doc.get_block st.doc zid with
        | Some zb -> zb.children
        | None -> [])
    | None -> (
        match Doc.get_page st.doc opts.page_id with
        | Some p -> p.children
        | None -> [])
  in
  let headings = ref [] in
  let visited = ref Doc.StringSet.empty in
  let rec walk ids =
    List.iter
      (fun bid ->
        if bid <> self_id && not (Doc.StringSet.mem bid !visited) then (
          visited := Doc.StringSet.add bid !visited;
          match Doc.get_block st.doc bid with
          | None -> ()
          | Some b when Doc.is_block_hidden ~now_ms:now b -> ()
          | Some b ->
              let m = Syntax.parse_block_meta b.content in
              if m.heading >= 1 && m.heading <= max_level then (
                let lbl = Syntax.plain_label b.content in
                if lbl <> "" && lbl <> "Untitled task" then
                  headings := (b.id, m.heading, lbl) :: !headings);
              walk b.children))
      ids
  in
  walk root_ids;
  List.rev !headings

(* Pure signature of any cross-block derived data that [blk]'s rendered row
   depends on (TOC headings, Query embed results/focus, ((block_ref)) target,
   or Daily #streak stats). Any change to these inputs automatically triggers
   re-rendering ONLY this node — zero ad-hoc feature invalidation matrices! *)
let compute_derived_sig (st : State.t) (opts : pane_opts) ~now
    ~(edit_mode : State.edit_mode option) (blk : Doc.block) : string =
  match edit_mode with
  | Some _ -> ""
  | None -> (
      match Syntax.parse_toc_block blk.content with
      | Some max_level ->
          let hs =
            collect_toc_headings st opts ~now ~self_id:blk.id ~max_level
          in
          let buf = Buffer.create 128 in
          Buffer.add_string buf (if blk.collapsed then "toc:1:" else "toc:0:");
          List.iter
            (fun (hid, lvl, lbl) ->
              Buffer.add_string buf hid;
              Buffer.add_char buf ':';
              Buffer.add_string buf (string_of_int lvl);
              Buffer.add_char buf ':';
              Buffer.add_string buf lbl;
              Buffer.add_char buf '\x1f')
            hs;
          Buffer.contents buf
      | None -> (
          match Query.parse_block blk.content with
          | Some q ->
              let ctx_date = context_date_for_page st opts.page_id in
              let results =
                Query.eval ~now_ms:now st.doc ~context_date:ctx_date
                  ~self_block_id:blk.id q
              in
              let buf = Buffer.create 256 in
              Buffer.add_string buf (if blk.collapsed then "q:1:" else "q:0:");
              (* Include focus, selection, and active pomo inside this embed *)
              (match st.focused with
              | Some f when f.pane = opts.pane && f.embed_host = Some blk.id ->
                  Buffer.add_string buf "F:";
                  Buffer.add_string buf f.block_id;
                  Buffer.add_char buf
                    (match f.mode with State.Raw -> 'R' | State.Wysiwyg -> 'W');
                  Buffer.add_char buf ';'
              | _ -> ());
              (match st.selection with
              | Some s when s.pane = opts.pane && s.embed_host = Some blk.id ->
                  Buffer.add_string buf "S:";
                  List.iter
                    (fun id ->
                      Buffer.add_string buf id;
                      Buffer.add_char buf ',')
                    s.block_ids;
                  Buffer.add_char buf ';'
              | _ -> ());
              let rec add_blk_sig visited (b : Doc.block) =
                if not (Doc.StringSet.mem b.id visited) then (
                  let visited = Doc.StringSet.add b.id visited in
                  Buffer.add_string buf b.id;
                  Buffer.add_char buf '\x1e';
                  Buffer.add_string buf b.content;
                  Buffer.add_char buf '\x1e';
                  if b.collapsed then Buffer.add_char buf 'c';
                  if b.archived then Buffer.add_char buf 'a';
                  if Doc.is_block_snoozed ~now_ms:now b then
                    Buffer.add_char buf 's';
                  if State.is_block_pomo_active st b.id then
                    Buffer.add_char buf 'p';
                  if Doc.StringSet.mem b.id st.expanded_archives then
                    Buffer.add_char buf 'A';
                  if Doc.StringSet.mem b.id st.expanded_snoozed then
                    Buffer.add_char buf 'S';
                  Buffer.add_string buf (string_of_int b.pomo_done);
                  Buffer.add_char buf '\x1f';
                  if not b.collapsed then
                    List.iter
                      (fun cid ->
                        match Doc.get_block st.doc cid with
                        | Some ch -> add_blk_sig visited ch
                        | None -> ())
                      b.children)
              in
              List.iter
                (fun (r : Query.result) ->
                  Buffer.add_string buf r.source_page.title;
                  Buffer.add_char buf ':';
                  add_blk_sig Doc.StringSet.empty r.block)
                results;
              Buffer.contents buf
          | None -> (
              match Doc.resolved_ref_block st.doc blk with
              | Some target ->
                  Printf.sprintf "ref:%s:%b:%b:%s" target.id target.archived
                    (Doc.is_block_snoozed ~now_ms:now target) target.content
              | None ->
                  if opts.is_daily_note then
                    let as_of = context_date_for_page st opts.page_id in
                    match Streak.stats_for_block st.doc ~as_of blk with
                    | Some s ->
                        Printf.sprintf "st:%d:%b:%d" s.current s.done_today
                          s.best
                    | None -> ""
                  else "")))

let make_drawer_count_pill ?(suffix = "") ~kind (st : State.t) dispatch
    ~drawer_key ~count =
  let is_open, base_cls, icon, noun, action =
    match kind with
    | `Archived ->
        ( Doc.StringSet.mem drawer_key st.expanded_archives,
          "archived-count-pill",
          Icons.archive,
          "archived",
          State.Toggle_archive_drawer drawer_key )
    | `Snoozed ->
        ( Doc.StringSet.mem drawer_key st.expanded_snoozed,
          "snoozed-count-pill",
          Icons.snooze,
          "snoozed",
          State.Toggle_snooze_drawer drawer_key )
  in
  let b =
    btn
      ~cls:(Printf.sprintf "%s%s" base_cls (if is_open then " is-open" else ""))
      ~title:
        (Printf.sprintf "%s %d %s item%s"
           (if is_open then "Hide" else "Show")
           count noun
           (if count = 1 then "" else "s"))
      ~on_click:(fun ev ->
        Dom_html.stopPropagation ev;
        pending_blur := None;
        dispatch action)
      ()
  in
  append b (svg_icon ~cls:"icon-xxs" icon);
  append b
    (span
       ~txt:
         (if suffix = "" then string_of_int count
          else Printf.sprintf "%d %s" count suffix)
       ());
  b

(* Determine the date badge to show on archived rows (instead of the Today
   button): completion timestamp if DONE, else archive timestamp, with graceful
   fallback to updated_at for items archived before timestamp tracking. *)
let archived_date_info (blk : Doc.block) : (bool * string * float) option =
  if not blk.archived then None
  else
    let is_done =
      match (Syntax.parse_block_meta blk.content).todo with
      | Some (Syntax.Done, _) -> true
      | _ -> false
    in
    if is_done then
      match blk.completed_at with
      | Some t when t > 0.0 -> Some (true, "Completed", t)
      | _ -> (
          match blk.archived_at with
          | Some t when t > 0.0 -> Some (true, "Archived", t)
          | _ ->
              if blk.updated_at > 0.0 then
                Some (true, "Last updated", blk.updated_at)
              else None)
    else
      match blk.archived_at with
      | Some t when t > 0.0 -> Some (false, "Archived", t)
      | _ ->
          if blk.updated_at > 0.0 then
            Some (false, "Last updated", blk.updated_at)
          else None

(* Single unified hover-actions builder used identically for BOTH normal rows
   and transcluded rows (at every depth!), guaranteeing consistent button order:
   [✓/+ Today | Archived date]  [Snooze]  [Archive/Restore]  [↗ on depth-0 embed] *)
let format_mail_short_date (ts : float) : string =
  if ts <= 0.0 then ""
  else
    let d = new%js Js.date_fromTimeValue (Js.number_of_float ts) in
    let now_d = new%js Js.date_now in
    let same_day =
      d##getFullYear = now_d##getFullYear
      && d##getMonth = now_d##getMonth
      && d##getDate = now_d##getDate
    in
    if same_day then
      let h24 = d##getHours in
      let m = d##getMinutes in
      let ampm = if h24 >= 12 then "PM" else "AM" in
      let h12 =
        let r = h24 mod 12 in
        if r = 0 then 12 else r
      in
      Printf.sprintf "%d:%02d %s" h12 m ampm
    else
      let months =
        [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]
      in
      let mon = months.(max 0 (min 11 d##getMonth)) in
      if d##getFullYear = now_d##getFullYear then
        Printf.sprintf "%s %d" mon d##getDate
      else Printf.sprintf "%s %d, %d" mon d##getDate d##getFullYear

let format_mail_full_date (ts : float) : string =
  if ts <= 0.0 then ""
  else
    let d = new%js Js.date_fromTimeValue (Js.number_of_float ts) in
    let months =
      [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]
    in
    let mon = months.(max 0 (min 11 d##getMonth)) in
    let h24 = d##getHours in
    let m = d##getMinutes in
    let ampm = if h24 >= 12 then "PM" else "AM" in
    let h12 =
      let r = h24 mod 12 in
      if r = 0 then 12 else r
    in
    Printf.sprintf "%s %d, %d %d:%02d %s" mon d##getDate d##getFullYear h12 m ampm

let short_mail_sender (raw : string) : string =
  let s = String.trim raw in
  match String.index_opt s '<' with
  | Some idx when idx > 0 ->
      let name = String.trim (String.sub s 0 idx) in
      let n = String.length name in
      let unq =
        if n >= 2 && name.[0] = '"' && name.[n - 1] = '"' then
          String.sub name 1 (n - 2)
        else name
      in
      if String.trim unq <> "" then String.trim unq else s
  | _ -> s

let format_att_size (bytes : int) : string =
  if bytes >= 1024 * 1024 then
    Printf.sprintf "%.1f MB" (float_of_int bytes /. 1048576.0)
  else if bytes >= 1024 then
    Printf.sprintf "%d KB" (max 1 (bytes / 1024))
  else Printf.sprintf "%d B" bytes

let encode_uri_component (s : string) : string =
  let fn = Js.Unsafe.get Js.Unsafe.global (Js.string "encodeURIComponent") in
  Js.to_string (Js.Unsafe.fun_call fn [| Js.Unsafe.inject (Js.string s) |])

let sanitize_sender_page_title (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let prev_sp = ref true in
  String.iter
    (fun c ->
      let c =
        match c with '[' | ']' | '\r' | '\n' | '\t' -> ' ' | _ -> c
      in
      if c = ' ' then (
        if not !prev_sp then (
          Buffer.add_char buf ' ';
          prev_sp := true))
      else (
        Buffer.add_char buf c;
        prev_sp := false))
    s;
  String.trim (Buffer.contents buf)

let render_mail_message_header dispatch (m : Doc.mail_meta) =
  let hdr = div ~cls:"mail-msg-hdr" () in
  let left = div ~cls:"mail-msg-meta" () in
  let sender_label = short_mail_sender m.from_addr in
  let sender_title = sanitize_sender_page_title sender_label in
  let from_el =
    if sender_title <> "" then
      (btn ~cls:"mail-msg-from is-link" ~txt:sender_label
         ~title:
           (if m.from_addr <> "" then
              m.from_addr ^ " · Click to open [[" ^ sender_title ^ "]] (Shift+click for right pane)"
            else "Open [[" ^ sender_title ^ "]]")
         ~on_click:(fun ev ->
           Dom_html.stopPropagation ev;
           pending_blur := None;
           let in_right_pane = Js.to_bool ev##.shiftKey in
           dispatch (State.Open_page_by_title { title = sender_title; in_right_pane }))
         ()
        :> Dom_html.element Js.t)
    else span ~cls:"mail-msg-from" ~txt:sender_label ()
  in
  append left from_el;
  if m.to_addrs <> "" then (
    let to_el =
      span ~cls:"mail-msg-to" ~txt:(" → " ^ short_mail_sender m.to_addrs) ()
    in
    to_el##.title := Js.string ("To: " ^ m.to_addrs ^ (if m.cc_addrs <> "" then "\nCc: " ^ m.cc_addrs else ""));
    append left to_el);
  let dt = format_mail_full_date m.date_ms in
  if dt <> "" then append left (span ~cls:"mail-msg-date" ~txt:dt ());
  append hdr left;

  if m.attachments <> [] then (
    let atts = div ~cls:"mail-msg-atts" () in
    List.iter
      (fun (a : Doc.mail_attachment) ->
        let link = Dom_html.createA doc in
        set_classes link "mail-att-chip";
        let url =
          Printf.sprintf "api/mail/message/%s/attachment/%s?filename=%s&mime=%s"
            (encode_uri_component m.message_id)
            (encode_uri_component a.att_id)
            (encode_uri_component a.filename)
            (encode_uri_component a.mime_type)
        in
        link##.href := Js.string url;
        set_attr link "download" a.filename;
        link##.onclick :=
          Dom_html.handler (fun ev ->
              Dom_html.stopPropagation ev;
              Js._true);
        append link (svg_icon ~cls:"icon-xxs" Icons.paperclip);
        append link
          (span
             ~txt:(Printf.sprintf "%s (%s)" a.filename (format_att_size a.size))
             ());
        append atts link)
      m.attachments;
    let wrap = div ~cls:"mail-msg-hdr-wrap" () in
    append_all wrap [ hdr; atts ];
    wrap)
  else hdr

let expanded_draft_headers : (Doc.block_id, bool) Hashtbl.t = Hashtbl.create 16

let render_mail_draft_header (st : State.t) dispatch (blk : Doc.block)
    (m : Doc.mail_meta) =
  let card = div ~cls:"mail-draft-hdr" () in
  let stop_ev ev = Dom_html.stopPropagation ev in
  card##.onmousedown := Dom_html.handler (fun ev -> stop_ev ev; Js._true);
  card##.onclick := Dom_html.handler (fun ev -> stop_ev ev; Js._true);

  let from_ref = ref m.from_addr in
  let to_ref = ref m.to_addrs in
  let cc_ref = ref m.cc_addrs in
  let subj_ref = ref m.subject in

  let commit_meta () =
    dispatch
      (State.Mail_update_draft_meta
         {
           block_id = blk.id;
           from_addr = !from_ref;
           to_addrs = !to_ref;
           cc_addrs = !cc_ref;
           subject = !subj_ref;
         })
  in

  let is_reply = m.thread_id <> "" in
  let fields_expanded =
    match Hashtbl.find_opt expanded_draft_headers blk.id with
    | Some v -> ref v
    | None -> ref (not is_reply)
  in

  let top = div ~cls:"mail-draft-topbar" () in
  let summary_text () =
    if not is_reply then "New Email Draft"
    else
      let to_short =
        let s = short_mail_sender !to_ref in
        if s = "" then "(no recipient)" else s
      in
      let cc_note =
        if String.trim !cc_ref <> "" then " +Cc" else ""
      in
      let from_note =
        if String.trim !from_ref <> "" then " · via " ^ !from_ref else ""
      in
      Printf.sprintf "Reply to %s%s%s" to_short cc_note from_note
  in
  let summary_lbl = span ~cls:"mail-draft-summary-txt" ~txt:(summary_text ()) () in
  let summary_chev =
    span ~cls:"mail-draft-summary-chev"
      ~txt:(if !fields_expanded then "▴" else "▾")
      ()
  in
  let fields = div ~cls:"mail-draft-fields" () in
  if not !fields_expanded then
    fields##.classList##add (Js.string "is-collapsed");
  let summary_btn =
    btn ~cls:"mail-draft-summary-btn"
      ~title:"Click to edit From / To / Cc / Subject"
      ~on_click:(fun ev ->
        Dom_html.stopPropagation ev;
        fields_expanded := not !fields_expanded;
        Hashtbl.replace expanded_draft_headers blk.id !fields_expanded;
        if !fields_expanded then (
          fields##.classList##remove (Js.string "is-collapsed");
          summary_chev##.textContent := Js.some (Js.string "▴"))
        else (
          fields##.classList##add (Js.string "is-collapsed");
          summary_chev##.textContent := Js.some (Js.string "▾");
          summary_lbl##.textContent := Js.some (Js.string (summary_text ()))))
      ()
  in
  append summary_btn (svg_icon ~cls:"icon-xxs" (if is_reply then Icons.reply else Icons.edit_compose));
  append summary_btn summary_lbl;
  append summary_btn summary_chev;
  append top summary_btn;

  let btns = div ~cls:"mail-draft-btns" () in
  let is_sending =
    match st.pending_send with Some (bid, _) -> bid = blk.id | None -> false
  in
  let send_b =
    btn
      ~cls:
        (Printf.sprintf "mail-draft-send-btn%s"
           (if is_sending then " is-sending" else ""))
      ~title:"Send email (⌘↵ · 5-second Undo Send window)"
      ~on_click:(fun ev ->
        Dom_html.stopPropagation ev;
        commit_meta ();
        dispatch (State.Mail_send_draft blk.id))
      ()
  in
  append send_b (svg_icon ~cls:"icon-xs" Icons.send);
  append send_b (span ~txt:(if is_sending then "Sending…" else "Send") ());
  let disc_b =
    btn ~cls:"mail-draft-discard-btn" ~txt:"Discard"
      ~title:"Discard this draft"
      ~on_click:(fun ev ->
        Dom_html.stopPropagation ev;
        dispatch (State.Mail_discard_draft blk.id))
      ()
  in
  append_all btns [ send_b; disc_b ];
  append top btns;
  append card top;
  (* From (Send-As selector) *)
  let aliases =
    match st.mail_status with
    | Some ms when ms.ms_send_as <> [] -> ms.ms_send_as
    | Some ms when ms.ms_email <> "" ->
        [
          {
            Storage.sa_email = ms.ms_email;
            sa_display_name = "";
            sa_is_default = true;
            sa_is_primary = true;
          };
        ]
    | _ -> []
  in
  if aliases <> [] then (
    let row_f = div ~cls:"mail-draft-row" () in
    append row_f (span ~cls:"mail-draft-lbl" ~txt:"From" ());
    let sel = Dom_html.createSelect doc in
    set_classes sel "mail-draft-select";
    let matched = ref false in
    List.iter
      (fun (a : Storage.mail_send_as) ->
        let opt = Dom_html.createOption doc in
        opt##.value := Js.string a.sa_email;
        let lbl =
          if a.sa_display_name <> "" then
            Printf.sprintf "%s <%s>" a.sa_display_name a.sa_email
          else a.sa_email
        in
        opt##.textContent := Js.some (Js.string lbl);
        if
          String.lowercase_ascii (String.trim a.sa_email)
          = String.lowercase_ascii (String.trim !from_ref)
        then (
          opt##.selected := Js._true;
          matched := true);
        append sel opt)
      aliases;
    if (not !matched) && !from_ref = "" then (
      match
        List.find_opt (fun a -> a.Storage.sa_is_default) aliases
        |> Option.fold ~none:(List.nth_opt aliases 0) ~some:Option.some
      with
      | Some a ->
          from_ref := a.sa_email;
          sel##.value := Js.string a.sa_email
      | None -> ());
    sel##.onchange :=
      Dom_html.handler (fun _ ->
          from_ref := Js.to_string sel##.value;
          commit_meta ();
          Js._true);
    append row_f sel;
    append fields row_f);

  let mk_input_row lbl placeholder init_val setter =
    let r = div ~cls:"mail-draft-row" () in
    append r (span ~cls:"mail-draft-lbl" ~txt:lbl ());
    let inp = Dom_html.createInput ~_type:(Js.string "text") doc in
    set_classes inp "mail-draft-input";
    inp##.value := Js.string init_val;
    set_attr inp "placeholder" placeholder;
    inp##.oninput :=
      Dom_html.handler (fun _ ->
          setter (Js.to_string inp##.value);
          Js._true);
    inp##.onblur :=
      Dom_html.handler (fun _ ->
          commit_meta ();
          Js._true);
    inp##.onkeydown :=
      Dom_html.handler (fun ev ->
          Dom_html.stopPropagation ev;
          Js._true);
    append r inp;
    append fields r
  in
  mk_input_row "To" "recipient@example.com" !to_ref (fun v -> to_ref := v);
  mk_input_row "Cc" "optional cc" !cc_ref (fun v -> cc_ref := v);
  mk_input_row "Subj" "Subject" !subj_ref (fun v -> subj_ref := v);
  append card fields;
  card

let populate_row_actions (st : State.t) dispatch (opts : pane_opts)
    ~(ctx : row_context) ~depth (blk : Doc.block)
    (tray : Dom_html.divElement Js.t) =
  let now = now_ms () in
  let is_query =
    match ctx with
    | Normal_row ->
        Query.is_query_block blk.content || Syntax.is_toc_block blk.content
    | Embed_row _ -> false
  in
  let non_empty = (not is_query) && String.trim blk.content <> "" in
  let has_today = Syntax.has_tag ~tag:"today" blk.content in
  let show_today =
    non_empty
    && (not blk.archived)
    &&
    match ctx with
    | Normal_row -> (not opts.is_daily_note) && not opts.is_template
    | Embed_row _ -> true
  in
  if show_today then (
    let today_btn =
      btn
        ~cls:
          (if has_today then "block-action-pill is-today-on"
           else "block-action-pill is-today-off")
        ~title:
          (if has_today then "Unmark #today (removes from Today's live embeds)"
           else "Mark #today (embeds live into Today's note)")
        ~txt:(if has_today then "✓ Today" else "+ Today")
        ~on_click:(fun ev ->
          Dom_html.stopPropagation ev;
          dispatch (State.Toggle_tag { block_id = blk.id; tag = "today" }))
        ()
    in
    append tray today_btn)
  else if blk.archived && (not is_query) && String.trim blk.content <> "" then (
    match archived_date_info blk with
    | None -> ()
    | Some (is_done, verb, ts) ->
        let label =
          if is_done then "✓ " ^ format_short_date ts else format_short_date ts
        in
        let badge =
          span
            ~cls:
              (if is_done then "archived-date-badge is-completed"
               else "archived-date-badge")
            ~txt:label ()
        in
        badge##.title :=
          Js.string (Printf.sprintf "%s %s" verb (format_full_date_time ts));
        append tray badge);

  if non_empty || (blk.archived && (not is_query) && String.trim blk.content <> "") then (
    let is_snz = Doc.is_block_snoozed ~now_ms:now blk in
    if not blk.archived then (
      let snz_btn =
        btn
          ~cls:
            (if is_snz then "block-action-icon is-snooze-active"
             else "block-action-icon")
          ~title:
            (if is_snz then "Reschedule or unsnooze (Alt+S)"
             else "Snooze item (Alt+S)")
          ~on_click:(fun ev ->
            Dom_html.stopPropagation ev;
            dispatch (State.Open_snooze_picker [ blk.id ]))
          ()
      in
      append snz_btn (svg_icon ~cls:"icon-xs" Icons.snooze);
      append tray snz_btn);

    (* Mail thread quick actions (Reply, Reply All, Mark Read/Unread, Open in Gmail) *)
  (match blk.mail with
  | Some ({ kind = Doc.Mail_thread; _ } as tm) ->
      let rep_b =
        btn ~cls:"block-action-icon" ~title:"Reply"
          ~on_click:(fun ev ->
            Dom_html.stopPropagation ev;
            dispatch
              (State.Mail_start_reply
                 {
                   thread_block_id = blk.id;
                   message_block_id = None;
                   reply_all = false;
                 }))
          ()
      in
      append rep_b (svg_icon ~cls:"icon-xs" Icons.reply);
      append tray rep_b;
      if tm.cc_addrs <> "" || String.contains tm.to_addrs ',' then (
        let rep_all_b =
          btn ~cls:"block-action-pill" ~txt:"All" ~title:"Reply All"
            ~on_click:(fun ev ->
              Dom_html.stopPropagation ev;
              dispatch
                (State.Mail_start_reply
                   {
                     thread_block_id = blk.id;
                     message_block_id = None;
                     reply_all = true;
                   }))
            ()
        in
        append tray rep_all_b);
      let unread_b =
        btn ~cls:"block-action-icon"
          ~title:(if tm.unread then "Mark as read" else "Mark as unread")
          ~on_click:(fun ev ->
            Dom_html.stopPropagation ev;
            dispatch (State.Mail_toggle_unread blk.id))
          ()
      in
      append unread_b
        (svg_icon ~cls:"icon-xs"
           (if tm.unread then Icons.mail_open else Icons.mail));
      append tray unread_b;
      if tm.thread_id <> "" then (
        let ext = Dom_html.createA doc in
        set_classes ext "block-action-icon";
        ext##.href :=
          Js.string ("https://mail.google.com/mail/u/0/#all/" ^ tm.thread_id);
        set_attr ext "target" "_blank";
        set_attr ext "rel" "noopener noreferrer";
        ext##.title := Js.string "Open thread in Gmail";
        ext##.onclick :=
          Dom_html.handler (fun ev ->
              Dom_html.stopPropagation ev;
              Js._true);
        append ext (svg_icon ~cls:"icon-xs" Icons.external_link);
        append tray ext)
  | Some ({ kind = Doc.Mail_message; _ } as mm) ->
      let thread_bid =
        match Doc.find_parent st.doc blk.id with
        | Some (Doc.Block_parent pid) -> pid
        | _ -> Doc.mail_thread_block_id mm.thread_id
      in
      let rep_b =
        btn ~cls:"block-action-icon"
          ~title:("Reply to " ^ short_mail_sender mm.from_addr)
          ~on_click:(fun ev ->
            Dom_html.stopPropagation ev;
            dispatch
              (State.Mail_start_reply
                 {
                   thread_block_id = thread_bid;
                   message_block_id = Some blk.id;
                   reply_all = false;
                 }))
          ()
      in
      append rep_b (svg_icon ~cls:"icon-xs" Icons.reply);
      append tray rep_b;
      if mm.cc_addrs <> "" || String.contains mm.to_addrs ',' then (
        let rep_all_b =
          btn ~cls:"block-action-pill" ~txt:"All"
            ~title:"Reply All to this message"
            ~on_click:(fun ev ->
              Dom_html.stopPropagation ev;
              dispatch
                (State.Mail_start_reply
                   {
                     thread_block_id = thread_bid;
                     message_block_id = Some blk.id;
                     reply_all = true;
                   }))
            ()
        in
        append tray rep_all_b);
      if mm.has_html && mm.message_id <> "" then (
        let html_b =
          btn ~cls:"block-action-icon" ~title:"View original HTML email"
            ~on_click:(fun ev ->
              Dom_html.stopPropagation ev;
              dispatch
                (State.Open_mail_html
                   {
                     message_id = mm.message_id;
                     subject = mm.subject;
                     from_addr = mm.from_addr;
                   }))
            ()
        in
        append html_b (svg_icon ~cls:"icon-xs" Icons.code_html);
        append tray html_b)
  | _ -> ());

  let recur_opt =
      if blk.archived then None else Syntax.parse_recurrence blk.content
    in
    let arch_cls, arch_title, arch_icon =
      if blk.archived then
        ( "block-action-icon is-restore",
          "Restore from archive (⌘⇧Enter)",
          Icons.archive_restore )
      else
        match recur_opt with
        | Some r ->
            let ts =
              next_recurrence_ms ~morning_hour:st.doc.settings.morning_hour r
            in
            ( "block-action-icon is-recur-snooze",
              Printf.sprintf "Snooze until %s (%s) (⌘⇧Enter)"
                (format_snooze_until ts) r.Syntax.raw_label,
              Icons.repeat )
        | None ->
            ("block-action-icon", "Archive item (⌘⇧Enter)", Icons.archive)
    in
    let arch_btn =
      btn ~cls:arch_cls ~title:arch_title
        ~on_click:(fun ev ->
          Dom_html.stopPropagation ev;
          dispatch (State.Toggle_archive blk.id))
        ()
    in
    append arch_btn (svg_icon ~cls:"icon-xs" arch_icon);
    append tray arch_btn);

  match ctx with
  | Embed_row { source_page; ancestor_labels; _ } when depth = 0 ->
      let trail =
        if ancestor_labels = [] then source_page.title
        else source_page.title ^ " › " ^ String.concat " › " ancestor_labels
      in
      let src_btn =
        btn ~cls:"query-src-link"
          ~title:("Open source: " ^ trail)
          ~txt:"↗"
          ~on_click:(fun ev ->
            Dom_html.stopPropagation ev;
            if source_page.id = st.doc.settings.backlog_page_id && st.right_open
            then (
              dispatch (State.Select_right_tab source_page.id);
              dispatch
                (State.Focus_block
                   {
                     pane = State.Right_pane;
                     embed_host = None;
                     block_id = blk.id;
                     mode = State.Wysiwyg;
                     caret = `End;
                   }))
            else
              dispatch
                (State.Open_page { page_id = source_page.id; zoom = None }))
          ()
      in
      append tray src_btn
  | _ -> ()

let render_row_actions (st : State.t) dispatch (opts : pane_opts)
    ~(ctx : row_context) ~depth (row : Dom_html.divElement Js.t)
    (blk : Doc.block) =
  let has_today = Syntax.has_tag ~tag:"today" blk.content in
  let pinned_today =
    (not blk.archived)
    &&
    match ctx with
    | Normal_row -> has_today && (not opts.is_daily_note) && not opts.is_template
    | Embed_row _ -> false
  in
  let pinned_archived_date =
    blk.archived
    && String.trim blk.content <> ""
    && Option.is_some (archived_date_info blk)
  in
  let has_pinned = pinned_today || pinned_archived_date in
  let tray =
    div
      ~cls:
        (Printf.sprintf "block-actions%s"
           (if has_pinned then " has-pinned-pill" else ""))
      ()
  in
  if has_pinned then
    populate_row_actions st dispatch opts ~ctx ~depth blk tray
  else (
    let populated = ref false in
    ignore
      (Dom_html.addEventListener row (Dom.Event.make "mouseenter")
         (Dom_html.handler (fun _ ->
              if not !populated then (
                populated := true;
                populate_row_actions st dispatch opts ~ctx ~depth blk tray);
              Js._true))
         Js._false));
  tray

(* Unified row & subtree renderer shared by BOTH normal outline nodes and
   transcluded {{query: ...}} nodes so layout, shortcuts, checkboxes, archiving,
   and hover buttons stay 100% consistent everywhere. *)
let scroll_thread_to_bottom ~(pane : State.pane_id) (block_id : Doc.block_id) =
  let run () =
    try
      let scroll_id =
        match pane with
        | State.Main_pane -> "main-pane-scroll"
        | State.Right_pane -> "right-pane-scroll"
      in
      let sel =
        Printf.sprintf {|.block-node[data-node-pane="%s"][data-block-id="%s"]|}
          (pane_attr pane) block_id
      in
      match
        ( Js.Opt.to_option (doc##getElementById (Js.string scroll_id)),
          Js.Opt.to_option (doc##querySelector (Js.string sel)) )
      with
      | Some scroller, Some target ->
          let sc_rect = scroller##getBoundingClientRect in
          let tg_rect = target##getBoundingClientRect in
          let sc_bottom = Js.to_float sc_rect##.bottom in
          let tg_bottom = Js.to_float tg_rect##.bottom in
          let pad = 28.0 in
          if tg_bottom > sc_bottom -. pad then (
            let cur_top = Js.float_of_number scroller##.scrollTop in
            let next_top = max 0.0 (cur_top +. (tg_bottom -. sc_bottom) +. pad) in
            let opts =
              Js.Unsafe.obj
                [|
                  ("top", Js.Unsafe.inject next_top);
                  ("behavior", Js.Unsafe.inject (Js.string "smooth"));
                |]
            in
            ignore (Js.Unsafe.meth_call scroller "scrollTo" [| opts |]))
      | _ -> ()
    with _ -> ()
  in
  ignore
    (Dom_html.window##requestAnimationFrame
       (Js.wrap_callback (fun _ ->
            ignore
              (Dom_html.window##requestAnimationFrame
                 (Js.wrap_callback (fun _ -> run ()))))))

let rec build_row (st : State.t) dispatch (opts : pane_opts) ~(ctx : row_context)
    ~depth ~(node_el : Dom_html.divElement Js.t) (blk : Doc.block) =
  let embed_host, nav_page_id, sel_zoom =
    match ctx with
    | Normal_row -> (None, opts.page_id, opts.zoom_block_id)
    | Embed_row { query_blk_id; source_page; _ } ->
        (Some query_blk_id, source_page.id, None)
  in
  let now = now_ms () in
  let active_children, snoozed_children, archived_children =
    Doc.partition_children ~now_ms:now st.doc blk.children
  in
  let has_children = active_children <> [] in
  let snoozed_count = List.length snoozed_children in
  let archived_count = List.length archived_children in
  let is_snz = Doc.is_block_snoozed ~now_ms:now blk in
  let edit_mode =
    match st.focused with
    | Some f
      when f.pane = opts.pane && f.embed_host = embed_host && f.block_id = blk.id ->
        Some f.mode
    | _ -> None
  in
  let is_editing = Option.is_some edit_mode in
  let is_raw_editing = edit_mode = Some State.Raw in
  let is_pomo_active = State.is_block_pomo_active st blk.id in
  let is_query =
    ctx = Normal_row && (not is_editing) && Query.is_query_block blk.content
  in
  let is_toc =
    ctx = Normal_row && (not is_editing) && Syntax.is_toc_block blk.content
  in
  let is_widget = is_query || is_toc in
  let is_sel =
    (not is_widget)
    && is_block_selected st ~pane:opts.pane ~embed_host blk.id
  in
  let meta = Syntax.parse_block_meta blk.content in
  let mail_cls =
    match blk.mail with
    | Some { kind = Doc.Mail_thread; unread = true; _ } ->
        " is-mail-thread is-mail-unread"
    | Some { kind = Doc.Mail_thread; _ } -> " is-mail-thread"
    | Some { kind = Doc.Mail_message; _ } -> " is-mail-message"
    | Some { kind = Doc.Mail_draft; _ } -> " is-mail-draft"
    | None -> ""
  in
  (match ctx with
  | Normal_row ->
      set_classes node_el
        (Printf.sprintf "block-node%s%s%s%s%s%s%s%s%s%s"
           (if is_editing then " is-editing" else "")
           (if is_raw_editing then " is-raw-editing" else "")
           (if is_pomo_active then " is-pomo-active" else "")
           (if meta.heading > 0 && depth = 0 then " is-section-root" else "")
           (if is_query then " is-query-node" else "")
           (if is_toc then " is-toc-node" else "")
           (if is_sel then " is-selected" else "")
           (if blk.archived then " is-archived" else "")
           (if is_snz then " is-snoozed" else "")
           mail_cls);
      set_attr node_el "data-block-id" blk.id;
      set_attr node_el "data-node-pane" (pane_attr opts.pane);
      set_attr node_el "data-node-depth" (string_of_int depth)
  | Embed_row _ ->
      set_classes node_el
        (Printf.sprintf "embed-node%s%s%s%s%s%s"
           (if is_editing then " is-editing" else "")
           (if is_raw_editing then " is-raw-editing" else "")
           (if is_pomo_active then " is-pomo-active" else "")
           (if is_sel then " is-selected" else "")
           (if blk.archived then " is-archived" else "")
           (if is_snz then " is-snoozed" else ""));
      set_attr node_el "data-embed-block-id" blk.id);

  let row =
    div
      ~cls:(match ctx with Normal_row -> "block-row" | Embed_row _ -> "block-row query-result-row")
      ()
  in
  if not is_widget then
    attach_selection_mousedown st dispatch row ~pane:opts.pane ~embed_host
      ~page_id:nav_page_id ~zoom:sel_zoom blk;
  if not is_raw_editing then
    attach_raw_contextmenu dispatch row ~pane:opts.pane ~embed_host blk.id;

  let collapse_btn =
    btn
      ~cls:
        (Printf.sprintf "block-collapse%s%s"
           (if has_children then " has-children" else "")
           (if blk.collapsed then " is-collapsed" else ""))
      ~title:(if blk.collapsed then "Expand children" else "Collapse children")
      ~on_click:(fun ev ->
        Dom_html.stopPropagation ev;
        if has_children then dispatch (State.Toggle_collapse blk.id))
      ()
  in
  if has_children then
    append collapse_btn
      (svg_icon ~cls:"icon-xxs"
         (if blk.collapsed then Icons.chevron_right else Icons.chevron_down));
  append row collapse_btn;

  (* Keep checkbox as bullet & drag handle in both resting AND WYSIWYG modes! *)
  let eff_todo =
    if is_raw_editing || is_widget then None
    else Render_inline.effective_todo_of_block st blk
  in
  let is_hr = edit_mode = None && Syntax.is_horizontal_rule blk.content in
  let drag_handle =
    match eff_todo with
    | Some (st_todo, todo_target_id) -> (
        match ctx with
        | Normal_row ->
            Render_inline.render_checkbox ~extra_cls:"is-bullet-handle"
              ~on_shift_click:(fun () ->
                dispatch
                  (State.Open_page { page_id = opts.page_id; zoom = Some blk.id }))
              st dispatch ~target_block_id:todo_target_id st_todo
        | Embed_row _ ->
            Render_inline.render_checkbox ~extra_cls:"is-bullet-handle" st
              dispatch ~target_block_id:todo_target_id st_todo)
    | None ->
        let b =
          btn
            ~cls:
              (Printf.sprintf "block-bullet-btn%s%s%s"
                 (if has_children && blk.collapsed then " has-hidden-children" else "")
                 (if ctx = Normal_row && meta.heading > 0 then " is-heading-bullet" else "")
                 (if is_hr then " is-hr-bullet" else ""))
            ~title:
              (match ctx with
              | Normal_row -> "Click to zoom · Drag to reorder or nest"
              | Embed_row _ -> "Drag to reorder or nest")
            ~on_click:(fun ev ->
              Dom_html.stopPropagation ev;
              match ctx with
              | Normal_row ->
                  dispatch
                    (State.Open_page { page_id = opts.page_id; zoom = Some blk.id })
              | Embed_row _ ->
                  dispatch
                    (State.Focus_block
                       {
                         pane = opts.pane;
                         embed_host;
                         block_id = blk.id;
                         mode = State.Wysiwyg;
                         caret = `End;
                       }))
            ()
        in
        append b (span ~cls:"block-bullet-dot" ());
        b
  in
  append row drag_handle;
  attach_drag_and_drop st dispatch node_el row drag_handle blk;

  let body_wrap = div ~cls:"block-body" () in
  (match blk.mail with
  | Some ({ kind = Doc.Mail_message; _ } as mm) ->
      append body_wrap (render_mail_message_header dispatch mm)
  | Some ({ kind = Doc.Mail_draft; _ } as dm) ->
      append body_wrap (render_mail_draft_header st dispatch blk dm)
  | _ -> ());
  let show_snz_pill = snoozed_count > 0 && not is_widget in
  let show_arch_pill = archived_count > 0 && not is_widget in
  let make_snooze_until_badge () =
    match blk.snoozed_until with
    | Some ts when is_snz ->
        let lbl = format_snooze_until ts in
        let b =
          btn ~cls:"snooze-until-badge"
            ~title:("Snoozed until " ^ lbl ^ " · Click to reschedule or unsnooze")
            ~on_click:(fun ev ->
              Dom_html.stopPropagation ev;
              pending_blur := None;
              dispatch (State.Open_snooze_picker [ blk.id ]))
            ()
        in
        append b (svg_icon ~cls:"icon-xxs" Icons.snooze);
        append b (span ~txt:lbl ());
        Some b
    | _ -> None
  in
  let make_streak_badge () =
    if is_widget || not (opts.is_daily_note || opts.is_template) then None
    else
      let as_of =
        if opts.is_daily_note then context_date_for_page st opts.page_id
        else st.today
      in
      match Streak.stats_for_block st.doc ~as_of blk with
      | None -> None
      | Some s ->
          let cls =
            if s.done_today && s.current > 0 then "streak-pill is-done-today"
            else if s.current > 0 then "streak-pill is-alive"
            else "streak-pill is-zero"
          in
          let title =
            if s.done_today && s.current > 0 then
              Printf.sprintf
                "%d-day streak (done today) · Best: %d · Click for details"
                s.current s.best
            else if s.current > 0 then
              Printf.sprintf
                "%d-day streak (pending today) · Best: %d · Click for details"
                s.current s.best
            else
              Printf.sprintf "Streak: 0 · Best: %d · Click for details" s.best
          in
          let b =
            btn ~cls ~title
              ~on_click:(fun ev ->
                Dom_html.stopPropagation ev;
                pending_blur := None;
                dispatch
                  (State.Open_streak_modal
                     { key = s.key; label = s.label; as_of = s.as_of }))
              ()
          in
          append b (svg_icon ~cls:"icon-xxs" Icons.flame);
          append b (span ~txt:(string_of_int s.current) ());
          Some b
  in
  (match edit_mode with
  | Some State.Raw ->
      append body_wrap
        (render_editor st dispatch opts ~embed_host ~nav_page_id blk)
  | Some State.Wysiwyg ->
      let wrap, on_margin_md =
        render_wysiwyg_editor st dispatch opts ~embed_host ~nav_page_id blk
      in
      append body_wrap wrap;
      ignore
        (Dom_html.addEventListener row Dom_html.Event.mousedown
           (Dom_html.handler (fun ev ->
                let in_wrap =
                  match Js.Opt.to_option ev##.target with
                  | Some tgt ->
                      Js.to_bool
                        (Js.Unsafe.meth_call wrap "contains"
                           [| Js.Unsafe.inject tgt |])
                  | None -> false
                in
                if in_wrap then Js._true else on_margin_md ev))
           Js._false)
  | None -> (
      match (ctx, Query.parse_block blk.content, Syntax.parse_toc_block blk.content) with
      | Normal_row, Some q, _ ->
          append body_wrap (render_query_embed st dispatch opts blk q);
          let below = div ~cls:"query-below-catcher" () in
          below##.title :=
            Js.string "Click to place caret below this transcluded block";
          let line = span ~cls:"query-below-line" () in
          let hint = span ~cls:"query-below-hint" ~txt:"+ note below" () in
          append_all below [ line; hint ];
          below##.onclick :=
            Dom_html.handler (fun ev ->
                Dom_html.stopPropagation ev;
                pending_blur := None;
                dispatch
                  (State.Insert_or_focus_after_block
                     { pane = opts.pane; block_id = blk.id });
                Js._false);
          append body_wrap below
      | Normal_row, None, Some max_level ->
          append body_wrap (render_toc_widget st dispatch opts blk max_level)
      | _ ->
          let display =
            Render_inline.render_block_display ~show_checkbox:false st dispatch
              ~pane:opts.pane blk
          in
          let append_inline_chip el =
            match Js.Opt.to_option display##.lastChild with
            | Some last -> (
                match Js.Opt.to_option (Dom_html.CoerceTo.element last) with
                | Some rich_el -> append rich_el el
                | None -> append display el)
            | None -> append display el
          in
          (match blk.mail with
          | Some ({ kind = Doc.Mail_thread; _ } as tm) ->
              if tm.message_count > 1 then
                append_inline_chip
                  (span ~cls:"mail-count-pill"
                     ~txt:(string_of_int tm.message_count)
                     ());
              if tm.attachments <> [] then (
                let att_i = span ~cls:"mail-att-ind" () in
                att_i##.title :=
                  Js.string
                    (Printf.sprintf "%d attachment(s)" (List.length tm.attachments));
                append att_i (svg_icon ~cls:"icon-xxs" Icons.paperclip);
                append_inline_chip att_i);
              let dt = format_mail_short_date tm.date_ms in
              if dt <> "" then
                append_inline_chip (span ~cls:"mail-date-pill" ~txt:dt ())
          | _ -> ());
          (match make_streak_badge () with
          | Some badge -> append_inline_chip badge
          | None -> ());
          (match make_snooze_until_badge () with
          | Some badge -> append_inline_chip badge
          | None -> ());
          if show_snz_pill then
            append_inline_chip
              (make_drawer_count_pill ~kind:`Snoozed st dispatch
                 ~drawer_key:blk.id ~count:snoozed_count);
          if show_arch_pill then
            append_inline_chip
              (make_drawer_count_pill ~kind:`Archived st dispatch
                 ~drawer_key:blk.id ~count:archived_count);
          let handle_resting_click ev =
            if target_is_interactive ev then Js._true
            else (
              Dom_html.stopPropagation ev;
              if
                !suppress_next_click
                || (!last_pointer_drag_px > 5.0
                    && Dom_util.browser_selection_non_empty ())
              then Js._false
              else (
                pending_blur := None;
                let is_mail_thread =
                  match blk.mail with
                  | Some { kind = Doc.Mail_thread; _ } -> true
                  | _ -> false
                in
                if is_mail_thread && not (Js.to_bool ev##.altKey) then (
                  if blk.collapsed && has_children then
                    dispatch (State.Toggle_collapse blk.id);
                  scroll_thread_to_bottom ~pane:opts.pane blk.id;
                  Js._false)
                else (
                  let cx = Js.float_of_number ev##.clientX in
                  let cy = Js.float_of_number ev##.clientY in
                  if is_point_past_text_end display cx cy then
                    last_margin_click :=
                      Some (opts.pane, embed_host, blk.id, now_ms (), cx, cy)
                  else last_margin_click := None;
                  let r = display##getBoundingClientRect in
                  let dx = cx -. Js.to_float r##.left in
                  let dy = cy -. Js.to_float r##.top in
                  dispatch
                    (State.Focus_block
                       {
                         pane = opts.pane;
                         embed_host;
                         block_id = blk.id;
                         mode = State.Wysiwyg;
                         caret = `Point (dx, dy);
                       });
                  Js._false)))
          in
          row##.onclick := Dom_html.handler handle_resting_click;
          append body_wrap display));
  append row body_wrap;

  if is_raw_editing then append row (make_raw_badge dispatch);
  if is_editing then (
    (match make_snooze_until_badge () with
    | Some badge -> append row badge
    | None -> ());
    if show_snz_pill then
      append row
        (make_drawer_count_pill ~kind:`Snoozed st dispatch ~drawer_key:blk.id
           ~count:snoozed_count);
    if show_arch_pill then
      append row
        (make_drawer_count_pill ~kind:`Archived st dispatch ~drawer_key:blk.id
           ~count:archived_count));
  append row (render_row_actions st dispatch opts ~ctx ~depth row blk);
  row

and render_node (st : State.t) dispatch (opts : pane_opts) ~(ctx : row_context)
    ~depth (blk : Doc.block) =
  let now = now_ms () in
  let active_children, snoozed_children, archived_children =
    Doc.partition_children ~now_ms:now st.doc blk.children
  in
  let node_el =
    div ~cls:(match ctx with Normal_row -> "block-node" | Embed_row _ -> "embed-node") ()
  in
  (match ctx with
  | Normal_row ->
      let edit_mode =
        match st.focused with
        | Some f
          when f.pane = opts.pane && f.embed_host = None && f.block_id = blk.id
          ->
            Some f.mode
        | _ -> None
      in
      let is_widget =
        Option.is_none edit_mode
        && (Query.is_query_block blk.content || Syntax.is_toc_block blk.content)
      in
      let is_selected =
        (not is_widget)
        && is_block_selected st ~pane:opts.pane ~embed_host:None blk.id
      in
      let is_pomo_active = State.is_block_pomo_active st blk.id in
      let snoozed_open =
        snoozed_children <> [] && Doc.StringSet.mem blk.id st.expanded_snoozed
      in
      let archived_open =
        archived_children <> [] && Doc.StringSet.mem blk.id st.expanded_archives
      in
      let derived_sig = compute_derived_sig st opts ~now ~edit_mode blk in
      Hashtbl.replace node_dom_index (node_index_key opts.pane blk.id)
        {
          el = node_el;
          blk;
          depth;
          edit_mode;
          is_selected;
          is_pomo_active;
          has_active_children = active_children <> [];
          snoozed_ids = snoozed_children;
          archived_ids = archived_children;
          snoozed_open;
          archived_open;
          derived_sig;
        }
  | Embed_row { query_blk_id; source_page; ancestor_labels } ->
      Hashtbl.replace embed_dom_index
        (embed_index_key opts.pane query_blk_id blk.id)
        { node_el; source_page_id = source_page.id; ancestor_labels; depth });
  let row = build_row st dispatch opts ~ctx ~depth ~node_el blk in
  append node_el row;

  if snoozed_children <> [] && Doc.StringSet.mem blk.id st.expanded_snoozed then (
    let tray = div ~cls:"snoozed-children-tray" () in
    append tray (div ~cls:"snoozed-tray-label" ~children:[ text "Snoozed" ] ());
    List.iter
      (fun cid ->
        match Doc.get_block st.doc cid with
        | None -> ()
        | Some child ->
            append tray
              (render_node st dispatch opts ~ctx ~depth:(depth + 1) child))
      snoozed_children;
    append node_el tray);

  if archived_children <> [] && Doc.StringSet.mem blk.id st.expanded_archives then (
    let tray = div ~cls:"archived-children-tray" () in
    append tray (div ~cls:"archived-tray-label" ~children:[ text "Archived" ] ());
    List.iter
      (fun cid ->
        match Doc.get_block st.doc cid with
        | None -> ()
        | Some child ->
            append tray
              (render_node st dispatch opts ~ctx ~depth:(depth + 1) child))
      archived_children;
    append node_el tray);

  if active_children <> [] && not blk.collapsed then (
    let children_wrap = div ~cls:"block-children" () in
    List.iter
      (fun cid ->
        match Doc.get_block st.doc cid with
        | None -> ()
        | Some child ->
            append children_wrap
              (render_node st dispatch opts ~ctx ~depth:(depth + 1) child))
      active_children;
    append node_el children_wrap);

  node_el

(* Render a live {{query: ...}} / {{embed: ...}} block inline *)
and render_query_embed (st : State.t) dispatch (opts : pane_opts)
    (blk : Doc.block) (q : Query.t) =
  let ctx_date = context_date_for_page st opts.page_id in
  let raw_results =
    Query.eval ~now_ms:(now_ms ()) st.doc ~context_date:ctx_date
      ~self_block_id:blk.id q
  in
  let hit_set =
    List.fold_left
      (fun s (r : Query.result) -> Doc.StringSet.add r.block.id s)
      Doc.StringSet.empty raw_results
  in
  let results =
    List.filter
      (fun (r : Query.result) ->
        match Doc.find_lineage st.doc r.block.id with
        | Some (_, ancs) ->
            not (List.exists (fun aid -> Doc.StringSet.mem aid hit_set) ancs)
        | None -> true)
      raw_results
  in

  let box = div ~cls:"query-embed" () in
  attach_raw_contextmenu dispatch box ~pane:opts.pane ~embed_host:None blk.id;

  let tools = div ~cls:"query-embed-tools" () in
  let filter_ico = span ~cls:"query-filter-dot" () in
  filter_ico##.title := Js.string "Live transclusion · Right-click to edit filter";
  append filter_ico (svg_icon ~cls:"icon-xxs query-ico" Icons.sparkles);
  attach_raw_contextmenu dispatch filter_ico ~pane:opts.pane ~embed_host:None blk.id;
  append tools filter_ico;

  let can_add =
    (not opts.is_template) && Option.is_some (Query.find_insert_parent st.doc q)
  in
  if can_add then (
    let add_b =
      btn ~cls:"query-add-btn"
        ~title:"Add a new item directly into this category"
        ~on_click:(fun ev ->
          Dom_html.stopPropagation ev;
          dispatch
            (State.Add_block_for_query
               { pane = opts.pane; query_block_id = blk.id }))
        ()
    in
    append add_b (svg_icon ~cls:"icon-xxs" Icons.plus);
    append tools add_b);
  append box tools;

  if results = [] then (
    let empty_row = div ~cls:"query-empty" () in
    append empty_row
      (span ~cls:"muted"
         ~txt:
           (if opts.is_template then "Live transclusion · right-click to edit"
            else "No matching items")
         ());
    if can_add then (
      let add_inline =
        btn ~cls:"query-empty-add"
          ~title:"Add a new item directly into this category"
          ~txt:"+ Add"
          ~on_click:(fun ev ->
            Dom_html.stopPropagation ev;
            dispatch
              (State.Add_block_for_query
                 { pane = opts.pane; query_block_id = blk.id }))
          ()
      in
      append empty_row add_inline);
    append box empty_row)
  else (
    let list_el = div ~cls:"query-results" () in
    List.iter
      (fun (res : Query.result) ->
        let ctx =
          Embed_row
            {
              query_blk_id = blk.id;
              source_page = res.source_page;
              ancestor_labels = res.ancestor_labels;
            }
        in
        append list_el (render_node st dispatch opts ~ctx ~depth:0 res.block))
      results;
    append box list_el);
  box

(* Render a sticky pinned outline ({{toc}} / {{outline}}) of page H1..H2 headings *)
and render_toc_widget (st : State.t) dispatch (opts : pane_opts)
    (blk : Doc.block) (max_level : int) =
  let now = now_ms () in
  let headings =
    collect_toc_headings st opts ~now ~self_id:blk.id ~max_level
  in
  let count = List.length headings in
  let card =
    div
      ~cls:(Printf.sprintf "toc-card%s" (if blk.collapsed then " is-collapsed" else ""))
      ()
  in
  attach_raw_contextmenu dispatch card ~pane:opts.pane ~embed_host:None blk.id;
  let toggle_b =
    btn ~cls:"toc-toggle-btn"
      ~title:
        (if blk.collapsed then "Expand pinned outline"
         else "Collapse pinned outline · Right-click to edit {{toc}}")
      ~on_click:(fun ev ->
        Dom_html.stopPropagation ev;
        dispatch (State.Toggle_collapse blk.id))
      ()
  in
  append toggle_b
    (svg_icon ~cls:"icon-xxs"
       (if blk.collapsed then Icons.chevron_right else Icons.chevron_down));
  if blk.collapsed then (
    append toggle_b
      (span ~cls:"toc-collapsed-lbl"
         ~txt:(Printf.sprintf "Outline · %d" count)
         ());
    append card toggle_b)
  else (
    (* Group headings into (optional H1, subheadings under it) so each H1 sits
       on its own line with its H2s (and H3s if enabled) horizontally scrollable
       directly underneath. *)
    let groups =
      let rec collect cur_h1 cur_subs acc = function
        | [] -> (
            match (cur_h1, cur_subs) with
            | None, [] -> List.rev acc
            | _ -> List.rev ((cur_h1, List.rev cur_subs) :: acc))
        | (hid, 1, lbl) :: rest ->
            let acc =
              match (cur_h1, cur_subs) with
              | None, [] -> acc
              | _ -> (cur_h1, List.rev cur_subs) :: acc
            in
            collect (Some (hid, lbl)) [] acc rest
        | (hid, lvl, lbl) :: rest ->
            collect cur_h1 ((hid, lvl, lbl) :: cur_subs) acc rest
      in
      collect None [] [] headings
    in
    let body = div ~cls:"toc-groups" () in
    if groups = [] then
      append body
        (span ~cls:"toc-empty"
           ~txt:"No # or ## headings yet · Right-click to edit {{toc}}"
           ())
    else
      List.iter
        (fun (h1_opt, subs) ->
          let grp = div ~cls:"toc-group" () in
          (match h1_opt with
          | Some (hid, lbl) ->
              let h1_row = div ~cls:"toc-h1-row" () in
              let h1_btn =
                btn ~cls:"toc-h1-btn" ~txt:lbl ~title:("Jump to " ^ lbl)
                  ~on_click:(fun ev ->
                    Dom_html.stopPropagation ev;
                    pending_blur := None;
                    dispatch
                      (State.Jump_to_heading { pane = opts.pane; block_id = hid }))
                  ()
              in
              append h1_row h1_btn;
              append grp h1_row
          | None -> ());
          if subs <> [] then (
            let h2_row = div ~cls:"toc-h2-row" () in
            List.iter
              (fun (hid, lvl, lbl) ->
                let chip =
                  btn
                    ~cls:(Printf.sprintf "toc-chip is-h%d" lvl)
                    ~txt:lbl
                    ~title:("Jump to " ^ lbl)
                    ~on_click:(fun ev ->
                      Dom_html.stopPropagation ev;
                      pending_blur := None;
                      dispatch
                        (State.Jump_to_heading
                           { pane = opts.pane; block_id = hid }))
                    ()
                in
                append h2_row chip)
              subs;
            append grp h2_row);
          append body grp)
        groups;
    append card body);
  let ctrls = div ~cls:"toc-controls" () in
  if not blk.collapsed then append ctrls toggle_b;
  let edit_b =
    btn ~cls:"toc-edit-btn" ~title:"Edit or remove {{toc}}" ~txt:"✎"
      ~on_click:(fun ev ->
        Dom_html.stopPropagation ev;
        pending_blur := None;
        dispatch
          (State.Focus_block
             {
               pane = opts.pane;
               embed_host = None;
               block_id = blk.id;
               mode = State.Raw;
               caret = `End;
             }))
      ()
  in
  append ctrls edit_b;
  append card ctrls;
  card

let render_block_node (st : State.t) dispatch (opts : pane_opts) ~depth
    (blk : Doc.block) =
  render_node st dispatch opts ~ctx:Normal_row ~depth blk

let scroll_to_heading_in_pane ~(pane : State.pane_id) ~(block_id : Doc.block_id) =
  try
    let scroll_id =
      match pane with
      | State.Main_pane -> "main-pane-scroll"
      | State.Right_pane -> "right-pane-scroll"
    in
    let sel =
      Printf.sprintf {|.block-node[data-node-pane="%s"][data-block-id="%s"]|}
        (pane_attr pane) block_id
    in
    match
      ( Js.Opt.to_option (doc##getElementById (Js.string scroll_id)),
        Js.Opt.to_option (doc##querySelector (Js.string sel)) )
    with
    | Some scroller, Some target ->
        let sc_rect = scroller##getBoundingClientRect in
        let tg_rect = target##getBoundingClientRect in
        let toc_h =
          match
            Js.Opt.to_option
              (scroller##querySelector (Js.string ".block-node.is-toc-node"))
          with
          | Some toc_el ->
              let r = toc_el##getBoundingClientRect in
              Js.to_float r##.bottom -. Js.to_float r##.top +. 8.0
          | None -> 8.0
        in
        let cur_top = Js.float_of_number scroller##.scrollTop in
        let next_top =
          max 0.0
            (cur_top +. Js.to_float tg_rect##.top -. Js.to_float sc_rect##.top
           -. toc_h)
        in
        ignore
          (Js.Unsafe.meth_call scroller "scrollTo"
             [|
               Js.Unsafe.inject
                 (Js.Unsafe.obj
                    [|
                      ("top", Js.Unsafe.inject next_top);
                      ("behavior", Js.Unsafe.inject (Js.string "smooth"));
                    |]);
             |]);
        (match Js.Opt.to_option (target##querySelector (Js.string ".block-row")) with
        | Some row ->
            row##.classList##remove (Js.string "is-jump-flash");
            ignore row##.offsetWidth;
            row##.classList##add (Js.string "is-jump-flash");
            ignore
              (win##setTimeout
                 (Js.wrap_callback (fun () ->
                      row##.classList##remove (Js.string "is-jump-flash")))
                 (Js.number_of_float 1100.0))
        | None -> ())
    | _ -> ()
  with _ -> ()

(* Principled keyed tree reconciler: compares each node's pure render inputs
   (physical Doc.block identity, focus/selection/pomo/drawer state, and
   [compute_derived_sig]) against what was last rendered to the DOM.
   - Unchanged nodes perform ZERO DOM writes.
   - Derived views (TOC, Queries, Block Refs, Streaks) ALWAYS stay in sync
     for ANY edit/action/combination with zero ad-hoc invalidation rules.
   - When [preserve_active_editor] is true (live typing), the actively focused
     editor DOM element is left untouched so caret/IME state is never disturbed
     while TOCs, embeds, refs, and the opposite pane update live! *)
let find_direct_children_wrap (node_el : Dom_html.divElement Js.t) =
  let nodes = node_el##.childNodes in
  let n = nodes##.length in
  let found = ref None in
  for i = n - 1 downto 0 do
    if Option.is_none !found then
      match Js.Opt.to_option (nodes##item i) with
      | Some ch -> (
          match Js.Opt.to_option (Dom_html.CoerceTo.element ch) with
          | Some el
            when Js.to_bool
                   (el##.classList##contains (Js.string "block-children")) ->
              found := Some el
          | _ -> ())
      | None -> ()
  done;
  !found

let rec reconcile_block_list (st : State.t) dispatch (opts : pane_opts) ~now
    ~preserve_active_editor ~(parent_el : #Dom.node Js.t)
    ~(tail_anchor : Dom.node Js.t Js.opt) ~(depth : int)
    (next_ids : Doc.block_id list) =
  let next_set =
    List.fold_left (fun s id -> Doc.StringSet.add id s) Doc.StringSet.empty
      next_ids
  in
  (* 1. Remove any direct .block-node child no longer present in [next_ids] *)
  let to_remove = ref [] in
  let chs = parent_el##.childNodes in
  for i = 0 to chs##.length - 1 do
    match Js.Opt.to_option (chs##item i) with
    | None -> ()
    | Some ch -> (
        match Js.Opt.to_option (Dom_html.CoerceTo.element ch) with
        | Some el
          when Js.to_bool (el##.classList##contains (Js.string "block-node")) -> (
            match Js.Opt.to_option (el##getAttribute (Js.string "data-block-id")) with
            | Some bid_js ->
                let bid = Js.to_string bid_js in
                if not (Doc.StringSet.mem bid next_set) then
                  to_remove := (bid, ch) :: !to_remove
            | None -> ())
        | _ -> ())
  done;
  List.iter
    (fun (bid, ch) ->
      ignore (parent_el##removeChild ch);
      if Option.is_none (Doc.get_block st.doc bid) then
        Hashtbl.remove node_dom_index (node_index_key opts.pane bid))
    !to_remove;
  (* 2. Reconcile each child in [next_ids] and position with backward anchor
        so unchanged siblings incur ZERO DOM mutations! *)
  let reconciled_els =
    List.filter_map
      (fun bid ->
        match Doc.get_block st.doc bid with
        | None -> None
        | Some blk ->
            Some
              (reconcile_node st dispatch opts ~now ~preserve_active_editor
                 ~depth blk))
      next_ids
  in
  let anchor = ref tail_anchor in
  List.iter
    (fun el ->
      let node = (el :> Dom.node Js.t) in
      let already_in_place =
        Js.Opt.case node##.parentNode
          (fun () -> false)
          (fun p -> p == (parent_el :> Dom.node Js.t))
        && node##.nextSibling == !anchor
      in
      if not already_in_place then ignore (parent_el##insertBefore node !anchor);
      anchor := Js.some node)
    (List.rev reconciled_els)

and reconcile_node (st : State.t) dispatch (opts : pane_opts) ~now
    ~preserve_active_editor ~depth (blk : Doc.block) : Dom_html.divElement Js.t
    =
  let active_children, snoozed_children, archived_children =
    Doc.partition_children ~now_ms:now st.doc blk.children
  in
  let edit_mode =
    match st.focused with
    | Some f
      when f.pane = opts.pane && f.embed_host = None && f.block_id = blk.id ->
        Some f.mode
    | _ -> None
  in
  let is_widget =
    Option.is_none edit_mode
    && (Query.is_query_block blk.content || Syntax.is_toc_block blk.content)
  in
  let is_selected =
    (not is_widget)
    && is_block_selected st ~pane:opts.pane ~embed_host:None blk.id
  in
  let is_pomo_active = State.is_block_pomo_active st blk.id in
  let has_active_children = active_children <> [] in
  let snoozed_open =
    snoozed_children <> [] && Doc.StringSet.mem blk.id st.expanded_snoozed
  in
  let archived_open =
    archived_children <> [] && Doc.StringSet.mem blk.id st.expanded_archives
  in
  let key = node_index_key opts.pane blk.id in
  let focus_inside_this_query =
    preserve_active_editor && Option.is_none edit_mode
    && Query.is_query_block blk.content
    &&
    match st.focused with
    | Some f -> f.pane = opts.pane && f.embed_host = Some blk.id
    | None -> false
  in
  let derived_sig =
    if focus_inside_this_query then
      match Hashtbl.find_opt node_dom_index key with
      | Some prev -> prev.derived_sig
      | None -> compute_derived_sig st opts ~now ~edit_mode blk
    else compute_derived_sig st opts ~now ~edit_mode blk
  in
  match Hashtbl.find_opt node_dom_index key with
  | Some prev
    when Js.to_bool (Js.Unsafe.get prev.el (Js.string "isConnected"))
         && prev.depth = depth ->
      let drawers_unchanged =
        prev.snoozed_open = snoozed_open
        && prev.archived_open = archived_open
        && (not snoozed_open || prev.snoozed_ids = snoozed_children)
        && (not archived_open || prev.archived_ids = archived_children)
      in
      if not drawers_unchanged then (
        let fresh = render_block_node st dispatch opts ~depth blk in
        (match Js.Opt.to_option prev.el##.parentNode with
        | Some par ->
            ignore
              (par##replaceChild
                 (fresh :> Dom.node Js.t)
                 (prev.el :> Dom.node Js.t))
        | None -> ());
        fresh)
      else (
        let keep_active_editor =
          preserve_active_editor && Option.is_some edit_mode
          && edit_mode = prev.edit_mode
        in
        let row_unchanged =
          keep_active_editor
          || (prev.blk == blk && prev.edit_mode = edit_mode
             && prev.is_selected = is_selected
             && prev.is_pomo_active = is_pomo_active
             && prev.has_active_children = has_active_children
             && List.length prev.snoozed_ids = List.length snoozed_children
             && List.length prev.archived_ids = List.length archived_children
             && prev.snoozed_open = snoozed_open
             && prev.archived_open = archived_open
             && prev.derived_sig = derived_sig)
        in
        if not row_unchanged then (
          match Js.Opt.to_option prev.el##.firstChild with
          | Some old_row ->
              let new_row =
                build_row st dispatch opts ~ctx:Normal_row ~depth
                  ~node_el:prev.el blk
              in
              ignore (prev.el##replaceChild (new_row :> Dom.node Js.t) old_row)
          | None -> ());
        let show_children = has_active_children && not blk.collapsed in
        (match (find_direct_children_wrap prev.el, show_children) with
        | Some wrap, false ->
            ignore (prev.el##removeChild (wrap :> Dom.node Js.t))
        | None, false -> ()
        | Some wrap, true ->
            reconcile_block_list st dispatch opts ~now ~preserve_active_editor
              ~parent_el:wrap ~tail_anchor:Js.null ~depth:(depth + 1)
              active_children
        | None, true ->
            let wrap = div ~cls:"block-children" () in
            List.iter
              (fun cid ->
                match Doc.get_block st.doc cid with
                | None -> ()
                | Some child ->
                    append wrap
                      (reconcile_node st dispatch opts ~now
                         ~preserve_active_editor ~depth:(depth + 1) child))
              active_children;
            append prev.el wrap);
        if snoozed_open then
          List.iter
            (fun cid ->
              match Doc.get_block st.doc cid with
              | None -> ()
              | Some child ->
                  ignore
                    (reconcile_node st dispatch opts ~now ~preserve_active_editor
                       ~depth:(depth + 1) child))
            snoozed_children;
        if archived_open then
          List.iter
            (fun cid ->
              match Doc.get_block st.doc cid with
              | None -> ()
              | Some child ->
                  ignore
                    (reconcile_node st dispatch opts ~now ~preserve_active_editor
                       ~depth:(depth + 1) child))
            archived_children;
        Hashtbl.replace node_dom_index key
          {
            el = prev.el;
            blk = (if keep_active_editor then prev.blk else blk);
            depth;
            edit_mode;
            is_selected;
            is_pomo_active;
            has_active_children;
            snoozed_ids = snoozed_children;
            archived_ids = archived_children;
            snoozed_open;
            archived_open;
            derived_sig;
          };
        prev.el)
  | _ -> render_block_node st dispatch opts ~depth blk

let reconcile_pane (st : State.t) dispatch (opts : pane_opts)
    ~(preserve_active_editor : bool) : bool =
  match get_rendered_tree opts.pane with
  | None -> false
  | Some prev ->
      if
        prev.page_id <> opts.page_id
        || prev.zoom_block_id <> opts.zoom_block_id
        || not (Js.to_bool (Js.Unsafe.get prev.container (Js.string "isConnected")))
      then false
      else
        let now = now_ms () in
        let root_ids =
          match opts.zoom_block_id with
          | Some zid -> (
              match Doc.get_block st.doc zid with
              | Some b -> b.children
              | None -> [])
          | None -> (
              match Doc.get_page st.doc opts.page_id with
              | Some p -> p.children
              | None -> [])
        in
        let active_roots, snoozed_roots, archived_roots =
          Doc.partition_children ~now_ms:now st.doc root_ids
        in
        let is_inbox_root =
          opts.page_id = Doc.inbox_page_id && opts.zoom_block_id = None
        in
        let filtered_active =
          if is_inbox_root && st.inbox_filter = `Unread then
            List.filter
              (fun bid ->
                match Doc.get_block st.doc bid with
                | Some { mail = Some { kind = Doc.Mail_draft; _ }; _ } -> true
                | Some { mail = Some { kind = Doc.Mail_thread; unread = true; _ }; _ } ->
                    true
                | _ -> false)
              active_roots
          else active_roots
        in
        let take_n n xs =
          let rec go k acc = function
            | [] -> List.rev acc
            | _ when k <= 0 -> List.rev acc
            | x :: r -> go (k - 1) (x :: acc) r
          in
          go n [] xs
        in
        let visible_active, inbox_remaining =
          if is_inbox_root then
            let total = List.length filtered_active in
            if total > st.inbox_visible_limit then
              (take_n st.inbox_visible_limit filtered_active, total - st.inbox_visible_limit)
            else (filtered_active, 0)
          else (filtered_active, 0)
        in
        let drawer_key =
          match opts.zoom_block_id with
          | Some zid -> zid
          | None -> "page:" ^ opts.page_id
        in
        let snoozed_open =
          snoozed_roots <> [] && Doc.StringSet.mem drawer_key st.expanded_snoozed
        in
        let archived_open =
          archived_roots <> [] && Doc.StringSet.mem drawer_key st.expanded_archives
        in
        if
          prev.snoozed_roots <> snoozed_roots
          || prev.archived_roots <> archived_roots
          || prev.snoozed_open <> snoozed_open
          || prev.archived_open <> archived_open
          || (is_inbox_root
             && (prev.inbox_filter <> st.inbox_filter
                || prev.inbox_visible_limit <> st.inbox_visible_limit
                || prev.inbox_remaining <> inbox_remaining))
        then false
        else (
          let tail_anchor =
            let chs = prev.container##.childNodes in
            let found = ref Js.null in
            for i = 0 to chs##.length - 1 do
              if not (Js.Opt.test !found) then
                match Js.Opt.to_option (chs##item i) with
                | Some ch -> (
                    match Js.Opt.to_option (Dom_html.CoerceTo.element ch) with
                    | Some el
                      when Js.to_bool
                             (el##.classList##contains (Js.string "block-node")) ->
                        ()
                    | _ -> found := Js.some ch)
                | None -> ()
            done;
            !found
          in
          reconcile_block_list st dispatch opts ~now ~preserve_active_editor
            ~parent_el:prev.container ~tail_anchor ~depth:0 visible_active;
          if snoozed_open then
            List.iter
              (fun bid ->
                match Doc.get_block st.doc bid with
                | None -> ()
                | Some blk ->
                    ignore
                      (reconcile_node st dispatch opts ~now
                         ~preserve_active_editor ~depth:0 blk))
              snoozed_roots;
          if archived_open then
            List.iter
              (fun bid ->
                match Doc.get_block st.doc bid with
                | None -> ()
                | Some blk ->
                    ignore
                      (reconcile_node st dispatch opts ~now
                         ~preserve_active_editor ~depth:0 blk))
              archived_roots;
          true)

let render_tree (st : State.t) dispatch (opts : pane_opts) root_ids =
  clear_node_index_for_pane opts.pane;
  let container = div ~cls:"outliner-tree" () in
  let active_roots, snoozed_roots, archived_roots =
    Doc.partition_children ~now_ms:(now_ms ()) st.doc root_ids
  in
  let is_inbox_root =
    opts.page_id = Doc.inbox_page_id && opts.zoom_block_id = None
  in
  let filtered_active =
    if is_inbox_root && st.inbox_filter = `Unread then
      List.filter
        (fun bid ->
          match Doc.get_block st.doc bid with
          | Some { mail = Some { kind = Doc.Mail_draft; _ }; _ } -> true
          | Some { mail = Some { kind = Doc.Mail_thread; unread = true; _ }; _ } ->
              true
          | _ -> false)
        active_roots
    else active_roots
  in
  let take_n n xs =
    let rec go k acc = function
      | [] -> List.rev acc
      | _ when k <= 0 -> List.rev acc
      | x :: r -> go (k - 1) (x :: acc) r
    in
    go n [] xs
  in
  let visible_active, inbox_remaining =
    if is_inbox_root then
      let total = List.length filtered_active in
      if total > st.inbox_visible_limit then
        (take_n st.inbox_visible_limit filtered_active, total - st.inbox_visible_limit)
      else (filtered_active, 0)
    else (filtered_active, 0)
  in
  let drawer_key =
    match opts.zoom_block_id with
    | Some zid -> zid
    | None -> "page:" ^ opts.page_id
  in
  set_rendered_tree opts.pane
    {
      container;
      page_id = opts.page_id;
      zoom_block_id = opts.zoom_block_id;
      snoozed_roots;
      archived_roots;
      snoozed_open =
        snoozed_roots <> [] && Doc.StringSet.mem drawer_key st.expanded_snoozed;
      archived_open =
        archived_roots <> [] && Doc.StringSet.mem drawer_key st.expanded_archives;
      inbox_filter = st.inbox_filter;
      inbox_visible_limit = st.inbox_visible_limit;
      inbox_remaining;
    };
  List.iter
    (fun bid ->
      match Doc.get_block st.doc bid with
      | None -> ()
      | Some blk ->
          append container (render_block_node st dispatch opts ~depth:0 blk))
    visible_active;
  if is_inbox_root && inbox_remaining > 0 then (
    let more_wrap = div ~cls:"mail-show-more-wrap" () in
    let more_b =
      btn ~cls:"subtle-action-btn mail-show-more-btn"
        ~txt:(Printf.sprintf "Show 100 more (%d remaining)" inbox_remaining)
        ~on_click:(fun _ -> dispatch State.Inbox_show_more)
        ()
    in
    append more_wrap more_b;
    append container more_wrap);
  if snoozed_roots <> [] || archived_roots <> [] then (
    let drawer_key =
      match opts.zoom_block_id with
      | Some zid -> zid
      | None -> "page:" ^ opts.page_id
    in
    let footer = div ~cls:"page-archived-footer" () in
    if snoozed_roots <> [] then
      append footer
        (make_drawer_count_pill ~suffix:"snoozed" ~kind:`Snoozed st dispatch
           ~drawer_key ~count:(List.length snoozed_roots));
    if archived_roots <> [] then
      append footer
        (make_drawer_count_pill ~suffix:"archived" ~kind:`Archived st dispatch
           ~drawer_key ~count:(List.length archived_roots));
    append container footer;
    if snoozed_roots <> [] && Doc.StringSet.mem drawer_key st.expanded_snoozed
    then (
      let tray = div ~cls:"snoozed-children-tray is-root-tray" () in
      List.iter
        (fun bid ->
          match Doc.get_block st.doc bid with
          | None -> ()
          | Some blk ->
              append tray (render_block_node st dispatch opts ~depth:0 blk))
        snoozed_roots;
      append container tray);
    if archived_roots <> [] && Doc.StringSet.mem drawer_key st.expanded_archives
    then (
      let tray = div ~cls:"archived-children-tray is-root-tray" () in
      List.iter
        (fun bid ->
          match Doc.get_block st.doc bid with
          | None -> ()
          | Some blk ->
              append tray (render_block_node st dispatch opts ~depth:0 blk))
        archived_roots;
      append container tray));
  let tail = div ~cls:"outliner-tail-click" () in
  tail##.onclick :=
    Dom_html.handler (fun _ ->
        dispatch
          (State.Append_block
             { pane = opts.pane; page_id = opts.page_id; zoom = opts.zoom_block_id });
        Js._false);
  append container tail;
  container

let position_floating_menu (menu : Dom_html.divElement Js.t) ~x ~top_y ~bottom_y
    ~item_count =
  let vw, vh = viewport_size () in
  let menu_w = 264.0 in
  let est_h = min 270.0 (32.0 +. float_of_int item_count *. 28.0) in
  let left = max 8.0 (min x (vw -. menu_w -. 8.0)) in
  let space_below = vh -. bottom_y -. 10.0 in
  let space_above = top_y -. 44.0 in
  menu##.style##.left := Js.string (Printf.sprintf "%.0fpx" left);
  if space_below >= est_h || space_below >= space_above then (
    let top = bottom_y +. 4.0 in
    let max_h = max 120.0 (min 270.0 (vh -. top -. 10.0)) in
    menu##.style##.top := Js.string (Printf.sprintf "%.0fpx" top);
    menu##.style##.maxHeight := Js.string (Printf.sprintf "%.0fpx" max_h))
  else (
    let max_h = max 120.0 (min 270.0 (top_y -. 46.0)) in
    let actual_h = min est_h max_h in
    let top = max 42.0 (top_y -. actual_h -. 4.0) in
    menu##.style##.top := Js.string (Printf.sprintf "%.0fpx" top);
    menu##.style##.maxHeight := Js.string (Printf.sprintf "%.0fpx" max_h))

let is_touch_or_narrow () =
  try
    if win##.innerWidth <= 768 then true
    else
      let matches_mq q =
        let mm =
          Js.Unsafe.meth_call win "matchMedia" [| Js.Unsafe.inject (Js.string q) |]
        in
        Js.to_bool (Js.Unsafe.get mm (Js.string "matches"))
      in
      matches_mq "(pointer: coarse)" || matches_mq "(hover: none)"
  with _ -> false

let render_floating_popups (st : State.t) dispatch =
  let layer = div ~cls:"floating-popups" () in
  (match st.slash_menu with
  | Some sm ->
      let items = State.filter_slash_items sm.query in
      if items <> [] then (
        let menu = div ~cls:"floating-menu" () in
        position_floating_menu menu ~x:sm.x ~top_y:sm.top_y ~bottom_y:sm.bottom_y
          ~item_count:(List.length items);
        let hdr = div ~cls:"floating-menu-header" () in
        hdr##.textContent := Js.some (Js.string "Slash Commands");
        append menu hdr;
        List.iteri
          (fun idx (item : State.slash_item) ->
            let row =
              div
                ~cls:
                  (Printf.sprintf "floating-menu-item%s"
                     (if idx = sm.selected then " is-selected" else ""))
                ()
            in
            row##.onmousedown :=
              Dom_html.handler (fun ev ->
                  Dom.preventDefault ev;
                  dispatch
                    (State.Exec_slash_command
                       {
                         pane = sm.pane;
                         embed_host = sm.embed_host;
                         block_id = sm.block_id;
                         cmd_id = item.cmd_id;
                       });
                  Js._false);
            append row (span ~cls:"fm-label" ~txt:item.label ());
            append row (span ~cls:"fm-hint" ~txt:item.hint ());
            append menu row)
          items;
        append layer menu)
  | None -> ());

  (match st.link_menu with
  | Some lm ->
      let pages =
        Doc.all_pages st.doc
        |> List.filter (fun (p : Doc.page) ->
               lm.query = "" || Doc.contains_ci ~needle:lm.query p.title)
      in
      let titles = List.map (fun (p : Doc.page) -> (p.title, false)) pages in
      let trimmed = String.trim lm.query in
      let candidates =
        if
          trimmed <> ""
          && not
               (List.exists
                  (fun (t, _) ->
                    String.lowercase_ascii t = String.lowercase_ascii trimmed)
                  titles)
        then titles @ [ (trimmed, true) ]
        else titles
      in
      let rec take n xs =
        if n <= 0 then [] else match xs with [] -> [] | h :: t -> h :: take (n - 1) t
      in
      let candidates = take 8 candidates in
      if candidates <> [] then (
        let menu = div ~cls:"floating-menu" () in
        position_floating_menu menu ~x:lm.x ~top_y:lm.top_y ~bottom_y:lm.bottom_y
          ~item_count:(List.length candidates);
        let hdr = div ~cls:"floating-menu-header" () in
        hdr##.textContent := Js.some (Js.string "Link to Page");
        append menu hdr;
        List.iteri
          (fun idx (title, is_new) ->
            let row =
              div
                ~cls:
                  (Printf.sprintf "floating-menu-item%s"
                     (if idx = lm.selected then " is-selected" else ""))
                ()
            in
            row##.onmousedown :=
              Dom_html.handler (fun ev ->
                  Dom.preventDefault ev;
                  dispatch
                    (State.Exec_link_complete
                       {
                         pane = lm.pane;
                         embed_host = lm.embed_host;
                         block_id = lm.block_id;
                         title;
                       });
                  Js._false);
            append row (span ~cls:"fm-label" ~txt:title ());
            append row
              (span ~cls:"fm-hint"
                 ~txt:(if is_new then "Create page" else "Page")
                 ());
            append menu row)
          candidates;
        append layer menu)
  | None -> ());
  (* Mobile / touch keyboard accessory toolbar — only construct DOM on narrow or
     coarse-pointer / touch devices so desktop ArrowUp/ArrowDown does ZERO floating DOM churn! *)
  (match (is_touch_or_narrow (), st.focused, st.selection) with
  | true, Some f, None ->
      let active_zoom =
        match (f.pane, st.main_view) with
        | State.Main_pane, State.Page_view { zoom_block_id; _ } -> zoom_block_id
        | _ -> None
      in
      let current_caret () =
        match Js.Opt.to_option doc##.activeElement with
        | Some el -> (
            match f.mode with
            | State.Wysiwyg ->
                let off, _, _, _, _ = get_editable_caret_info el in
                off
            | State.Raw -> (
                match Js.Opt.to_option (Dom_html.CoerceTo.textarea el) with
                | Some ta -> fst (get_caret ta)
                | None -> 0))
        | None -> 0
      in
      let bar = div ~cls:"mobile-kbd-toolbar" () in
      let mk_btn ?(cls = "mkbd-btn") ~label ~title on_press =
        let b = btn ~cls ~txt:label ~title () in
        b##.onmousedown :=
          Dom_html.handler (fun ev ->
              Dom.preventDefault ev;
              Dom_html.stopPropagation ev;
              on_press ();
              Js._false);
        b
      in
      let blk_opt = Doc.get_block st.doc f.block_id in
      let has_today =
        match blk_opt with
        | Some b -> Syntax.has_tag ~tag:"today" b.content
        | None -> false
      in
      let is_todo =
        match blk_opt with
        | Some b -> Option.is_some (Syntax.parse_block_meta b.content).todo
        | None -> false
      in
      append bar
        (mk_btn ~label:"⇤" ~title:"Outdent" (fun () ->
             dispatch
               (State.Outdent_block
                  {
                    pane = f.pane;
                    embed_host = f.embed_host;
                    block_id = f.block_id;
                    zoom = active_zoom;
                    caret_pos = current_caret ();
                  })));
      append bar
        (mk_btn ~label:"⇥" ~title:"Indent" (fun () ->
             dispatch
               (State.Indent_block
                  {
                    pane = f.pane;
                    embed_host = f.embed_host;
                    block_id = f.block_id;
                    caret_pos = current_caret ();
                  })));
      let todo_btn =
        mk_btn
          ~cls:(if is_todo then "mkbd-btn is-active" else "mkbd-btn")
          ~label:"" ~title:"Toggle TODO / DONE" (fun () ->
            dispatch (State.Toggle_todo f.block_id))
      in
      append todo_btn (svg_icon ~cls:"icon-sm" Icons.check_square);
      append bar todo_btn;
      let is_archived =
        match blk_opt with Some b -> b.archived | None -> false
      in
      let is_snoozed =
        match blk_opt with
        | Some b -> Doc.is_block_snoozed ~now_ms:(now_ms ()) b
        | None -> false
      in
      if not is_archived then (
        let snz_btn =
          mk_btn
            ~cls:(if is_snoozed then "mkbd-btn is-active" else "mkbd-btn")
            ~label:""
            ~title:(if is_snoozed then "Reschedule or unsnooze" else "Snooze item")
            (fun () -> dispatch (State.Open_snooze_picker [ f.block_id ]))
        in
        append snz_btn (svg_icon ~cls:"icon-sm" Icons.snooze);
        append bar snz_btn);
      let recur_opt =
        match blk_opt with
        | Some b when not b.archived -> Syntax.parse_recurrence b.content
        | _ -> None
      in
      let arch_title, arch_icon =
        if is_archived then ("Restore from archive", Icons.archive_restore)
        else
          match recur_opt with
          | Some r -> ("Snooze to next " ^ r.Syntax.raw_label, Icons.repeat)
          | None -> ("Archive item", Icons.archive)
      in
      let arch_btn =
        mk_btn
          ~cls:(if is_archived then "mkbd-btn is-active" else "mkbd-btn")
          ~label:"" ~title:arch_title (fun () ->
            dispatch (State.Toggle_archive f.block_id))
      in
      append arch_btn (svg_icon ~cls:"icon-sm" arch_icon);
      append bar arch_btn;
      if f.mode = State.Wysiwyg then
        append bar
          (mk_btn ~label:"^^" ~title:"Highlight selection" (fun () ->
               match Js.Opt.to_option doc##.activeElement with
               | Some el ->
                   if toggle_selection_highlight el then (
                     let ev =
                       Js.Unsafe.new_obj
                         (Js.Unsafe.get Js.Unsafe.global (Js.string "Event"))
                         [|
                           Js.Unsafe.inject (Js.string "input");
                           Js.Unsafe.inject
                             (Js.Unsafe.obj
                                [| ("bubbles", Js.Unsafe.inject Js._true) |]);
                         |]
                     in
                     ignore (Js.Unsafe.meth_call el "dispatchEvent" [| ev |]))
               | None -> ()));
      append bar
        (mk_btn
           ~cls:(if has_today then "mkbd-btn is-active" else "mkbd-btn")
           ~label:"Today" ~title:"Toggle #today" (fun () ->
             dispatch
               (State.Toggle_tag { block_id = f.block_id; tag = "today" })));
      append bar
        (mk_btn ~label:"↑" ~title:"Move block up" (fun () ->
             dispatch
               (State.Move_block
                  {
                    pane = f.pane;
                    embed_host = f.embed_host;
                    block_id = f.block_id;
                    delta = -1;
                    caret_pos = current_caret ();
                  })));
      append bar
        (mk_btn ~label:"↓" ~title:"Move block down" (fun () ->
             dispatch
               (State.Move_block
                  {
                    pane = f.pane;
                    embed_host = f.embed_host;
                    block_id = f.block_id;
                    delta = 1;
                    caret_pos = current_caret ();
                  })));
      append bar
        (mk_btn
           ~cls:(if f.mode = State.Raw then "mkbd-btn is-active" else "mkbd-btn")
           ~label:(if f.mode = State.Raw then "Rich" else "Raw")
           ~title:"Toggle WYSIWYG / Raw syntax" (fun () ->
             dispatch
               (State.Switch_edit_mode
                  (if f.mode = State.Raw then State.Wysiwyg else State.Raw))));
      append bar
        (mk_btn ~cls:"mkbd-btn mkbd-done" ~label:"Done" ~title:"Dismiss keyboard"
           (fun () ->
             dispatch
               (State.Blur_block
                  {
                    pane = f.pane;
                    embed_host = f.embed_host;
                    block_id = f.block_id;
                  })));
      append layer bar
  | _ -> ());
  layer

let restore_focus (st : State.t) =
  match st.focused with
  | None -> ()
  | Some f -> (
      let pane_str = pane_attr f.pane in
      let query_in_node selector =
        let node_opt =
          match f.embed_host with
          | None -> (
              match
                Hashtbl.find_opt node_dom_index (node_index_key f.pane f.block_id)
              with
              | Some rn -> Some rn.el
              | None -> None)
          | Some qid -> (
              match
                Hashtbl.find_opt embed_dom_index
                  (embed_index_key f.pane qid f.block_id)
              with
              | Some entry -> Some entry.node_el
              | None -> None)
        in
        match node_opt with
        | Some node_el
          when Js.to_bool (Js.Unsafe.get node_el (Js.string "isConnected")) -> (
            match Js.Opt.to_option (node_el##querySelector (Js.string selector)) with
            | Some _ as hit -> hit
            | None -> Js.Opt.to_option (doc##querySelector (Js.string selector)))
        | _ -> Js.Opt.to_option (doc##querySelector (Js.string selector))
      in
      match f.mode with
      | State.Raw -> (
          let selector =
            Printf.sprintf
              {|textarea[data-editor-pane="%s"][data-editor-host="%s"][data-editor-block="%s"]|}
              pane_str (host_attr f.embed_host) f.block_id
          in
          match query_in_node selector with
          | None -> ()
          | Some el -> (
              match Js.Opt.to_option (Dom_html.CoerceTo.textarea el) with
              | None -> ()
              | Some ta ->
                  auto_resize_textarea ta;
                  focus_no_scroll ta;
                  let len = ta##.value##.length in
                  let pos =
                    match f.caret with
                    | `Start -> 0
                    | `End | `Point _ -> len
                    | `Pos p -> max 0 (min len p)
                    | `Range (_, e) -> max 0 (min len e)
                  in
                  set_caret ta pos))
      | State.Wysiwyg -> (
          let selector =
            Printf.sprintf
              {|[data-editor-mode="wysiwyg"][data-editor-pane="%s"][data-editor-host="%s"][data-editor-block="%s"]|}
              pane_str (host_attr f.embed_host) f.block_id
          in
          match query_in_node selector with
          | None -> ()
          | Some el -> (
              focus_no_scroll el;
              match f.caret with
              | `Start -> place_caret_in_editable el 0
              | `End -> place_caret_end_editable el
              | `Pos p -> place_caret_in_editable el p
              | `Range (s, e) -> select_range_in_editable el s e
              | `Point (dx, dy) ->
                  (* Resolve click point relative to the block wrapper so even if a
                     previously-focused raw block above collapsed in height, the caret
                     still lands on the exact character clicked! *)
                  let ref_el =
                    match Js.Opt.to_option el##.parentNode with
                    | Some p -> (
                        match Js.Opt.to_option (Dom_html.CoerceTo.element p) with
                        | Some pel -> pel
                        | None -> el)
                    | None -> el
                  in
                  let r = ref_el##getBoundingClientRect in
                  let top = Js.to_float r##.top in
                  let bot = Js.to_float r##.bottom in
                  let px = Js.to_float r##.left +. dx in
                  let py =
                    max (top +. 2.0) (min (bot -. 2.0) (top +. dy))
                  in
                  place_caret_at_point_editable el px py)))
