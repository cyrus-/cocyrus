(* Center workspace views:
   - Daily Note Dashboard & Normal/Template Page Editor (with Zoom Breadcrumbs & Backlinks)
   - All Pages Index (graph explorer)
   - Templates Studio (live Daily Routine Template editor + settings) *)

open Js_of_ocaml
open Cocyrus_core
open Dom_util

let render_backlinks (st : State.t) dispatch page_id =
  let links = Doc.backlinks_for_page st.doc page_id in
  let sec = div ~cls:"backlinks-section" () in
  let hdr = div ~cls:"backlinks-header" () in
  append hdr
    (span ~cls:"backlinks-title"
       ~txt:(Printf.sprintf "Linked References (%d)" (List.length links))
       ());
  append sec hdr;
  if links = [] then
    append sec
      (div ~cls:"backlinks-empty"
         ~children:
           [
             span ~cls:"muted"
               ~txt:"No other pages link here yet. Reference this page with [[Page Title]]."
               ();
           ]
         ())
  else (
    let list_el = div ~cls:"backlinks-list" () in
    List.iter
      (fun (bl : Doc.backlink) ->
        let card = div ~cls:"backlink-card" () in
        let card_hdr = div ~cls:"backlink-source" () in
        let page_btn =
          btn ~cls:"backlink-page-link"
            ~txt:bl.source_page.title
            ~on_click:(fun ev ->
              let shift = Js.to_bool ev##.shiftKey in
              if shift then (
                if not st.right_open then dispatch State.Toggle_right_pane;
                dispatch (State.Select_right_tab bl.source_page.id))
              else
                dispatch
                  (State.Open_page { page_id = bl.source_page.id; zoom = None }))
            ()
        in
        append card_hdr page_btn;
        if bl.ancestor_labels <> [] then
          append card_hdr
            (span ~cls:"backlink-trail"
               ~txt:(" › " ^ String.concat " › " bl.ancestor_labels)
               ());
        append card card_hdr;
        let snippet =
          Render_inline.render_block_display st dispatch ~pane:State.Main_pane
            bl.block
        in
        snippet##.onclick :=
          Dom_html.handler (fun _ ->
              dispatch
                (State.Open_page
                   { page_id = bl.source_page.id; zoom = Some bl.block.id });
              Js._false);
        append card snippet;
        append list_el card)
      links;
    append sec list_el);
  sec

let render_zoom_breadcrumbs (st : State.t) dispatch (page : Doc.page) zoom_id =
  let trail = div ~cls:"zoom-breadcrumbs" () in
  let root_btn =
    btn ~cls:"crumb-btn" ~txt:page.title
      ~on_click:(fun _ ->
        dispatch (State.Open_page { page_id = page.id; zoom = None }))
      ()
  in
  append trail root_btn;
  let ancestors =
    match Doc.find_lineage st.doc zoom_id with
    | Some (_, ancs) -> ancs
    | None -> []
  in
  List.iter
    (fun aid ->
      match Doc.get_block st.doc aid with
      | None -> ()
      | Some b ->
          append trail (span ~cls:"crumb-sep" ~txt:"›" ());
          let b_btn =
            btn ~cls:"crumb-btn" ~txt:(Syntax.plain_label b.content)
              ~on_click:(fun _ ->
                dispatch (State.Open_page { page_id = page.id; zoom = Some aid }))
              ()
          in
          append trail b_btn)
    ancestors;
  (match Doc.get_block st.doc zoom_id with
  | Some zb ->
      append trail (span ~cls:"crumb-sep" ~txt:"›" ());
      append trail
        (span ~cls:"crumb-current" ~txt:(Syntax.plain_label zb.content) ())
  | None -> ());
  trail

let render_page_view (st : State.t) dispatch ~page_id ~zoom_block_id =
  let container = div ~cls:"page-container" () in
  match Doc.get_page st.doc page_id with
  | None ->
      append container (span ~cls:"muted" ~txt:"Page not found." ());
      container
  | Some page ->
      let stats = Query.page_stats st.doc ~today:st.today page.id in
      let is_daily =
        match page.kind with Doc.Daily _ -> true | _ -> false
      in

      (* Zoom breadcrumbs if zoomed *)
      (match zoom_block_id with
      | Some zid -> append container (render_zoom_breadcrumbs st dispatch page zid)
      | None -> ());

      (* Compact Page Header: Title + Actions on one row, stats tight below *)
      let hdr = div ~cls:"page-header" () in
      let top_bar = div ~cls:"page-header-top" () in

      let title_el =
        match zoom_block_id with
        | Some zid -> (
            match Doc.get_block st.doc zid with
            | Some zb ->
                let h = Dom_html.createH1 doc in
                set_classes h "page-title is-zoomed";
                h##.textContent := Js.some (Js.string (Syntax.plain_label zb.content));
                (h :> Dom_html.element Js.t)
            | None ->
                let h = Dom_html.createH1 doc in
                set_classes h "page-title";
                h##.textContent := Js.some (Js.string page.title);
                (h :> Dom_html.element Js.t))
        | None when not is_daily ->
            let inp = Dom_html.createInput ~_type:(Js.string "text") doc in
            set_classes inp "page-title-input";
            inp##.value := Js.string page.title;
            inp##.onblur :=
              Dom_html.handler (fun _ ->
                  if not st.is_rendering then (
                    let next = String.trim (Js.to_string inp##.value) in
                    if next <> "" && next <> page.title then
                      dispatch (State.Rename_page { page_id = page.id; title = next }));
                  Js._true);
            inp##.onkeydown :=
              Dom_html.handler (fun ev ->
                  if event_key ev = "Enter" then (
                    inp##blur;
                    Js._false)
                  else Js._true);
            (inp :> Dom_html.element Js.t)
        | None ->
            let h = Dom_html.createH1 doc in
            set_classes h "page-title";
            h##.textContent := Js.some (Js.string page.title);
            (h :> Dom_html.element Js.t)
      in
      append top_bar title_el;

      let actions = div ~cls:"page-header-actions" () in
      (match page.kind with
      | Doc.Daily iso -> (
          match Date.of_iso iso with
          | Some d ->
              let prev_b =
                btn ~cls:"daily-nav-btn" ~title:"Previous day"
                  ~on_click:(fun _ -> dispatch (State.Open_daily (Date.prev_day d)))
                  ()
              in
              append prev_b (svg_icon ~cls:"icon-xs" Icons.arrow_left);
              let is_today = Date.equal d st.today in
              let today_pill =
                btn
                  ~cls:
                    (Printf.sprintf "daily-today-pill%s"
                       (if is_today then " is-today" else ""))
                  ~txt:"Today"
                  ~title:(if is_today then "Viewing Today" else "Jump to Today")
                  ~on_click:(fun _ -> dispatch (State.Open_daily st.today))
                  ()
              in
              let next_b =
                btn ~cls:"daily-nav-btn" ~title:"Next day"
                  ~on_click:(fun _ -> dispatch (State.Open_daily (Date.next_day d)))
                  ()
              in
              append next_b (svg_icon ~cls:"icon-xs" Icons.arrow_right);
              let tmpl_btn =
                btn ~cls:"subtle-action-btn"
                  ~title:"Insert Daily Routine template"
                  ~on_click:(fun _ ->
                    dispatch
                      (State.Apply_template
                         {
                           template_id = st.doc.settings.daily_template_id;
                           target_page_id = page.id;
                         }))
                  ()
              in
              append tmpl_btn (svg_icon ~cls:"icon-xs" Icons.sparkles);
              append tmpl_btn (span ~cls:"action-label" ~txt:"Template" ());
              let md_btn =
                btn ~cls:"icon-btn" ~title:"Export Markdown"
                  ~on_click:(fun _ -> dispatch (State.Export_page_md page.id))
                  ()
              in
              append md_btn (svg_icon ~cls:"icon-xs" Icons.download);
              append_all actions [ prev_b; today_pill; next_b; tmpl_btn; md_btn ]
          | None -> ())
      | Doc.Normal | Doc.Template ->
          if page.kind = Doc.Template then (
            let apply_today =
              btn ~cls:"subtle-action-btn" ~txt:"→ Today"
                ~title:"Insert template into Today"
                ~on_click:(fun _ ->
                  dispatch
                    (State.Apply_template
                       {
                         template_id = page.id;
                         target_page_id = State.current_today_page_id st;
                       }))
                ()
            in
            append actions apply_today)
          else (
            let pin_btn =
              btn
                ~cls:
                  (Printf.sprintf "subtle-action-btn%s"
                     (if page.pinned then " is-active" else ""))
                ~title:(if page.pinned then "Unpin from sidebar" else "Pin to sidebar")
                ~on_click:(fun _ -> dispatch (State.Toggle_pin_page page.id))
                ()
            in
            append pin_btn (svg_icon ~cls:"icon-xs" Icons.pin);
            append pin_btn (span ~cls:"action-label" ~txt:(if page.pinned then "Pinned" else "Pin") ());
            append actions pin_btn;
            let open_side =
              btn ~cls:"subtle-action-btn"
                ~title:"Open in right split pane"
                ~on_click:(fun _ ->
                  if not st.right_open then dispatch State.Toggle_right_pane;
                  dispatch (State.Select_right_tab page.id))
                ()
            in
            append open_side (svg_icon ~cls:"icon-xs" Icons.sidebar_right);
            append open_side (span ~cls:"action-label" ~txt:"Side" ());
            append actions open_side);
          let md_btn =
            btn ~cls:"icon-btn" ~title:"Export Markdown"
              ~on_click:(fun _ -> dispatch (State.Export_page_md page.id))
              ()
          in
          append md_btn (svg_icon ~cls:"icon-xs" Icons.download);
          append actions md_btn);

      append top_bar actions;
      append hdr top_bar;

      (* Progress / Stats strip *)
      let total_todos = stats.todos_open + stats.todos_done in
      if total_todos > 0 || stats.pomos_done > 0 then (
        let strip = div ~cls:"page-stats-strip" () in
        if total_todos > 0 then (
          let pct =
            int_of_float
              (100.0 *. float_of_int stats.todos_done /. float_of_int total_todos)
          in
          let prog_wrap = div ~cls:"stats-progress-wrap" () in
          let track = div ~cls:"stats-progress-track" () in
          let fill = div ~cls:"stats-progress-fill" () in
          fill##.style##.width := Js.string (Printf.sprintf "%d%%" pct);
          append track fill;
          append prog_wrap track;
          append prog_wrap
            (span ~cls:"stats-text"
               ~txt:(Printf.sprintf "%d / %d done" stats.todos_done total_todos)
               ());
          append strip prog_wrap);
        if stats.pomos_done > 0 then (
          let mins = stats.pomos_done * st.doc.settings.default_pomo_minutes in
          let pomo_chip = div ~cls:"stats-pomo-chip" () in
          append pomo_chip (svg_icon ~cls:"icon-xxs" Icons.timer);
          append pomo_chip
            (span
               ~txt:(Printf.sprintf "%d pomo%s · ~%dm"
                       stats.pomos_done
                       (if stats.pomos_done = 1 then "" else "s")
                       mins)
               ());
          append strip pomo_chip);
        append hdr strip);

      append container hdr;

      (* Main Outliner Tree *)
      let root_ids =
        match zoom_block_id with
        | Some zid -> (
            match Doc.get_block st.doc zid with
            | Some b -> b.children
            | None -> [])
        | None -> page.children
      in
      let opts : Outliner_view.pane_opts =
        {
          pane = State.Main_pane;
          page_id = page.id;
          zoom_block_id;
          is_daily_note = is_daily;
          is_template = page.kind = Doc.Template;
        }
      in
      append container (Outliner_view.render_tree st dispatch opts root_ids);

      (* Backlinks (Linked References) when not zoomed *)
      if zoom_block_id = None && page.kind <> Doc.Template then
        append container (render_backlinks st dispatch page.id);

      container

let render_all_pages_view (st : State.t) dispatch =
  let container = div ~cls:"page-container" () in
  let hdr = div ~cls:"page-header" () in
  let h1 = Dom_html.createH1 doc in
  set_classes h1 "page-title";
  h1##.textContent := Js.some (Js.string "All Pages");
  append hdr h1;

  let bar = div ~cls:"all-pages-toolbar" () in
  let search = Dom_html.createInput ~_type:(Js.string "text") doc in
  search##.id := Js.string "all-pages-search-input";
  set_classes search "all-pages-search";
  search##.placeholder := Js.string "Filter pages or type a new page name + Enter...";
  search##.value := Js.string st.all_pages_search;
  search##.oninput :=
    Dom_html.handler (fun _ ->
        dispatch (State.Set_all_pages_search (Js.to_string search##.value));
        Js._true);
  search##.onkeydown :=
    Dom_html.handler (fun ev ->
        if event_key ev = "Enter" then (
          let q = String.trim (Js.to_string search##.value) in
          if q <> "" then (
            Dom.preventDefault ev;
            dispatch (State.Create_new_page { title = q; kind = Doc.Normal }));
          Js._false)
        else Js._true);
  append bar search;

  let new_btn =
    btn ~cls:"primary-btn"
      ~on_click:(fun _ ->
        let q = String.trim st.all_pages_search in
        let title = if q = "" then "Untitled Page" else q in
        dispatch (State.Create_new_page { title; kind = Doc.Normal }))
      ()
  in
  append new_btn (svg_icon ~cls:"icon-xs" Icons.plus);
  append new_btn (span ~txt:"New Page" ());
  append bar new_btn;
  append hdr bar;
  append container hdr;

  let q = String.trim st.all_pages_search in
  let pages =
    Doc.all_pages st.doc
    |> List.filter (fun (p : Doc.page) ->
           q = "" || Doc.contains_ci ~needle:q p.title)
  in
  let bl_counts = Doc.all_backlink_counts st.doc in
  let table = div ~cls:"pages-table" () in
  List.iter
    (fun (p : Doc.page) ->
      let stats = Doc.page_stats st.doc p.id in
      let bl_count =
        Option.value
          (Hashtbl.find_opt bl_counts (String.lowercase_ascii (String.trim p.title)))
          ~default:0
      in
      let row = div ~cls:"pages-row" () in
      row##.onclick :=
        Dom_html.handler (fun ev ->
            let shift = Js.to_bool ev##.shiftKey in
            if shift then (
              if not st.right_open then dispatch State.Toggle_right_pane;
              dispatch (State.Select_right_tab p.id))
            else dispatch (State.Open_page { page_id = p.id; zoom = None });
            Js._false);
      let left = div ~cls:"pages-row-left" () in
      let kind_ico =
        match p.kind with
        | Doc.Daily _ -> Icons.calendar
        | Doc.Template -> Icons.sparkles
        | Doc.Normal ->
            if p.id = st.doc.settings.backlog_page_id then Icons.list_checks
            else Icons.file_text
      in
      append left (svg_icon ~cls:"icon-xs muted-ico" kind_ico);
      append left (span ~cls:"pages-row-title" ~txt:p.title ());
      (match p.kind with
      | Doc.Template -> append left (span ~cls:"mini-pill" ~txt:"Template" ())
      | Doc.Daily _ -> append left (span ~cls:"mini-pill" ~txt:"Daily" ())
      | Doc.Normal -> ());
      append row left;

      let right = div ~cls:"pages-row-meta" () in
      if stats.todos_open > 0 then
        append right
          (span ~cls:"meta-stat"
             ~txt:(Printf.sprintf "%d open" stats.todos_open)
             ());
      if bl_count > 0 then
        append right
          (span ~cls:"meta-stat"
             ~txt:(Printf.sprintf "%d refs" bl_count)
             ());
      append right
        (span ~cls:"meta-stat muted"
           ~txt:(Printf.sprintf "%d blocks" stats.total_blocks)
           ());
      append row right;
      append table row)
    pages;
  append container table;
  container

let render_templates_view (st : State.t) dispatch ~selected_template_id =
  let container = div ~cls:"page-container" () in
  let templates = Doc.template_pages st.doc in
  let active_tid =
    match selected_template_id with
    | Some id when Option.is_some (Doc.get_page st.doc id) -> Some id
    | _ -> (
        if Option.is_some (Doc.get_page st.doc st.doc.settings.daily_template_id)
        then Some st.doc.settings.daily_template_id
        else match templates with p :: _ -> Some p.id | [] -> None)
  in

  let hdr = div ~cls:"page-header" () in
  let top_row = div ~cls:"page-meta-row" () in
  append top_row (span ~cls:"page-kind-badge" ~txt:"Daily Routine & Templates" ());
  let auto_wrap = div ~cls:"template-auto-toggle" () in
  let chk = Dom_html.createInput ~_type:(Js.string "checkbox") doc in
  chk##.checked := Js.bool st.doc.settings.auto_apply_daily_template;
  chk##.onchange :=
    Dom_html.handler (fun _ ->
        dispatch State.Toggle_auto_template;
        Js._true);
  append auto_wrap chk;
  append auto_wrap
    (span ~txt:"Auto-apply Daily Template on new days" ());
  append top_row auto_wrap;
  append hdr top_row;

  let h1 = Dom_html.createH1 doc in
  set_classes h1 "page-title";
  h1##.textContent := Js.some (Js.string "Templates");
  append hdr h1;

  (* Template switcher strip *)
  let strip = div ~cls:"template-tabs" () in
  List.iter
    (fun (tp : Doc.page) ->
      let is_sel = active_tid = Some tp.id in
      let is_daily_default = tp.id = st.doc.settings.daily_template_id in
      let b =
        btn
          ~cls:(Printf.sprintf "template-tab%s" (if is_sel then " is-active" else ""))
          ~on_click:(fun _ -> dispatch (State.Select_template tp.id))
          ()
      in
      append b (svg_icon ~cls:"icon-xs" Icons.sparkles);
      append b (span ~txt:tp.title ());
      if is_daily_default then
        append b (span ~cls:"mini-pill accent" ~txt:"Default" ());
      append strip b)
    templates;
  let add_t =
    btn ~cls:"template-tab is-add"
      ~on_click:(fun _ ->
        let n = List.length templates + 1 in
        dispatch
          (State.Create_new_page
             { title = Printf.sprintf "Template %d" n; kind = Doc.Template }))
      ()
  in
  append add_t (svg_icon ~cls:"icon-xs" Icons.plus);
  append add_t (span ~txt:"New Template" ());
  append strip add_t;
  append hdr strip;
  append container hdr;

  (match active_tid with
  | None -> ()
  | Some tid -> (
      match Doc.get_page st.doc tid with
      | None -> ()
      | Some tp ->
          let card = div ~cls:"template-editor-card" () in
          let card_hdr = div ~cls:"template-editor-hdr" () in
          let title_inp = Dom_html.createInput ~_type:(Js.string "text") doc in
          set_classes title_inp "template-name-input";
          title_inp##.value := Js.string tp.title;
          title_inp##.onblur :=
            Dom_html.handler (fun _ ->
                if not st.is_rendering then (
                  let v = String.trim (Js.to_string title_inp##.value) in
                  if v <> "" && v <> tp.title then
                    dispatch (State.Rename_page { page_id = tp.id; title = v }));
                Js._true);
          append card_hdr title_inp;

          let apply_btn =
            btn ~cls:"primary-btn"
              ~on_click:(fun _ ->
                dispatch
                  (State.Apply_template
                     {
                       template_id = tp.id;
                       target_page_id = State.current_today_page_id st;
                     }))
              ()
          in
          append apply_btn (svg_icon ~cls:"icon-xs" Icons.sparkles);
          append apply_btn (span ~txt:"Insert into Today" ());
          append card_hdr apply_btn;
          append card card_hdr;

          let hint =
            div ~cls:"template-hint"
              ~children:
                [
                  span
                    ~txt:
                      "Use ## for headings, TODO for tasks, {{pomo:25}} for timers, and {{query: #today !#admin}} or {{query: from:[[Long-Term Todos]] todo}} to embed live filtered blocks under any heading."
                    ();
                ]
              ()
          in
          append card hint;

          let opts : Outliner_view.pane_opts =
            {
              pane = State.Main_pane;
              page_id = tp.id;
              zoom_block_id = None;
              is_daily_note = false;
              is_template = true;
            }
          in
          append card (Outliner_view.render_tree st dispatch opts tp.children);
          append container card));
  container

let render (st : State.t) dispatch =
  let main_el = div ~cls:"main-pane" () in
  main_el##.id := Js.string "main-pane-scroll";
  let content =
    match st.main_view with
    | State.Page_view { page_id; zoom_block_id } ->
        render_page_view st dispatch ~page_id ~zoom_block_id
    | State.All_pages_view -> render_all_pages_view st dispatch
    | State.Templates_view { selected_template_id } ->
        render_templates_view st dispatch ~selected_template_id
  in
  append main_el content;
  main_el
