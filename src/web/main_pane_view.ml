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

let render_mail_setup_card (st : State.t) dispatch =
  let card = div ~cls:"mail-setup-card" () in
  let ms_opt = st.mail_status in
  let connected =
    match ms_opt with Some ms -> ms.ms_connected | None -> false
  in
  let configured =
    match ms_opt with Some ms -> ms.ms_configured | None -> false
  in
  let redirect_uri =
    match ms_opt with
    | Some ms when ms.ms_redirect_uri <> "" -> ms.ms_redirect_uri
    | _ ->
        let loc = Dom_html.window##.location in
        let origin = Js.to_string loc##.origin in
        let pathname = Js.to_string loc##.pathname in
        let base_path =
          match String.rindex_opt pathname '/' with
          | Some idx -> String.sub pathname 0 idx
          | None -> ""
        in
        origin ^ base_path ^ "/api/mail/oauth/callback"
  in
  let hdr = div ~cls:"mail-setup-hdr" () in
  append hdr
    (span ~cls:"mail-setup-title"
       ~txt:(if connected then "Gmail Connection" else "Connect Gmail to Inbox")
       ());
  if connected then (
    let close_b =
      btn ~cls:"icon-btn" ~title:"Hide settings"
        ~on_click:(fun _ -> dispatch State.Toggle_mail_setup)
        ()
    in
    append close_b (svg_icon ~cls:"icon-xs" Icons.x_mark);
    append hdr close_b);
  append card hdr;

  let mk_ext_link href txt =
    let a = Dom_html.createA doc in
    set_classes a "mail-setup-link";
    a##.href := Js.string href;
    set_attr a "target" "_blank";
    set_attr a "rel" "noopener noreferrer";
    a##.textContent := Js.some (Js.string txt);
    (a :> Dom_html.element Js.t)
  in

  if connected then (
    match ms_opt with
    | Some ms ->
        let info = div ~cls:"mail-setup-info" () in
        let alias_str =
          match ms.ms_send_as with
          | [] -> ms.ms_email
          | xs -> String.concat ", " (List.map (fun a -> a.Storage.sa_email) xs)
        in
        append info
          (div ~cls:"mail-setup-row"
             ~children:
               [
                 span ~cls:"muted" ~txt:"Account: " ();
                 span ~cls:"mail-setup-val" ~txt:ms.ms_email ();
               ]
             ());
        append info
          (div ~cls:"mail-setup-row"
             ~children:
               [
                 span ~cls:"muted" ~txt:"Send-As aliases: " ();
                 span ~cls:"mail-setup-val" ~txt:alias_str ();
               ]
             ());
        let sync_mode_txt =
          if ms.ms_watch_active then
            "Push active (instant via Pub/Sub, auto-renews)"
          else "Polling every 15s (Push not configured)"
        in
        append info
          (div ~cls:"mail-setup-row"
             ~children:
               [
                 span ~cls:"muted" ~txt:"Sync mode: " ();
                 span
                   ~cls:
                     ("mail-setup-val"
                     ^ if ms.ms_watch_active then " is-push-active" else "")
                   ~txt:sync_mode_txt ();
               ]
             ());
        (match ms.ms_last_error with
        | Some err ->
            append info
              (div ~cls:"mail-setup-err"
                 ~children:[ span ~txt:("Last sync error: " ^ err) () ]
                 ())
        | None -> ());
        append card info;

        (* Instant Push Notifications (Google Cloud Pub/Sub) section *)
        let push_box = div ~cls:"mail-push-section" () in
        append push_box
          (div ~cls:"mail-push-title"
             ~children:[ span ~txt:"Instant Push Notifications (Google Cloud Pub/Sub)" () ]
             ());
        let psteps = div ~cls:"mail-setup-steps" () in
        let ps1 = div ~cls:"mail-setup-step" () in
        append ps1 (span ~txt:"1. Enable the " ());
        append ps1
          (mk_ext_link
             "https://console.cloud.google.com/apis/library/pubsub.googleapis.com"
             "Cloud Pub/Sub API");
        append ps1 (span ~txt:" in the same Google Cloud project as your Gmail OAuth client." ());
        append psteps ps1;

        let ps2 = div ~cls:"mail-setup-step" () in
        append ps2 (span ~txt:"2. Open " ());
        append ps2
          (mk_ext_link
             "https://console.cloud.google.com/cloudpubsub/topic/list"
             "Pub/Sub → Topics");
        append ps2 (span ~txt:" → Create topic (e.g. " ());
        append ps2 (span ~cls:"mail-setup-code" ~txt:"cocyrus-gmail-push" ());
        append ps2 (span ~txt:"). On the topic's Permissions panel, click Add Principal → " ());
        append ps2
          (span ~cls:"mail-setup-code"
             ~txt:"gmail-api-push@system.gserviceaccount.com" ());
        append ps2 (span ~txt:" with role " ());
        append ps2 (span ~cls:"mail-setup-code" ~txt:"Pub/Sub Publisher" ());
        append ps2 (span ~txt:"." ());
        append psteps ps2;

        let ps3 = div ~cls:"mail-setup-step" () in
        append ps3
          (span
             ~txt:"3. Create a Push subscription on that topic with Endpoint URL set to: "
             ());
        if ms.ms_push_webhook_url <> "" then (
          append ps3 (span ~cls:"mail-setup-code" ~txt:ms.ms_push_webhook_url ());
          append ps3
            (btn ~cls:"subtle-action-btn mail-copy-btn" ~txt:"Copy"
               ~on_click:(fun _ ->
                 copy_to_clipboard ms.ms_push_webhook_url;
                 st.toast <- Some "Copied Push Webhook URL")
               ()));
        append psteps ps3;

        let ps4 = div ~cls:"mail-setup-step" () in
        append ps4
          (span
             ~txt:"4. Paste the full topic name (projects/<project-id>/topics/<topic-name>) below and click Enable Push."
             ());
        append psteps ps4;
        append push_box psteps;

        let topic_inp = Dom_html.createInput ~_type:(Js.string "text") doc in
        set_classes topic_inp "mail-setup-input";
        topic_inp##.value := Js.string ms.ms_pubsub_topic;
        set_attr topic_inp "placeholder"
          "projects/<your-project-id>/topics/cocyrus-gmail-push";
        set_attr topic_inp "autocomplete" "off";
        set_attr topic_inp "spellcheck" "false";
        append push_box (topic_inp :> Dom_html.element Js.t);

        (match ms.ms_watch_error with
        | Some err ->
            append push_box
              (div ~cls:"mail-setup-err"
                 ~children:[ span ~txt:("Watch error: " ^ err) () ]
                 ())
        | None -> ());

        let push_btns = div ~cls:"mail-setup-actions" () in
        let enable_btn =
          btn ~cls:"subtle-action-btn is-primary"
            ~txt:(if ms.ms_watch_active then "Re-register Push" else "Enable Push")
            ~on_click:(fun _ ->
              let pubsub_topic = String.trim (Js.to_string topic_inp##.value) in
              dispatch (State.Save_mail_push_config { pubsub_topic }))
            ()
        in
        append push_btns enable_btn;
        if ms.ms_pubsub_topic <> "" || ms.ms_watch_active then
          append push_btns
            (btn ~cls:"subtle-action-btn" ~txt:"Disable Push"
               ~on_click:(fun _ ->
                 dispatch (State.Save_mail_push_config { pubsub_topic = "" }))
               ());
        append push_box push_btns;
        append card push_box;

        let btns = div ~cls:"mail-setup-actions" () in
        let full_btn =
          btn ~cls:"subtle-action-btn" ~txt:"Full Resync"
            ~title:"Reconcile all threads currently in Gmail Primary INBOX"
            ~on_click:(fun _ -> dispatch (State.Trigger_mail_sync { full = true }))
            ()
        in
        let disc_btn =
          btn ~cls:"subtle-action-btn is-danger" ~txt:"Disconnect Gmail"
            ~on_click:(fun _ ->
              dispatch (State.Disconnect_mail { clear_credentials = false }))
            ()
        in
        append_all btns [ full_btn; disc_btn ];
        append card btns
    | None -> ())
  else (
    let origin_url =
      let loc = Dom_html.window##.location in
      let origin = Js.to_string loc##.origin in
      let pathname = Js.to_string loc##.pathname in
      let base_path =
        match String.rindex_opt pathname '/' with
        | Some idx -> String.sub pathname 0 (idx + 1)
        | None -> "/"
      in
      origin ^ base_path
    in
    let steps = div ~cls:"mail-setup-steps" () in
    let step1 = div ~cls:"mail-setup-step" () in
    append step1 (span ~txt:"1. Create or pick a project in " ());
    append step1 (mk_ext_link "https://console.cloud.google.com/projectcreate" "Google Cloud Console");
    append step1 (span ~txt:", then enable the " ());
    append step1 (mk_ext_link "https://console.cloud.google.com/apis/library/gmail.googleapis.com" "Gmail API");
    append step1 (span ~txt:"." ());
    append steps step1;

    let step2 = div ~cls:"mail-setup-step" () in
    append step2 (span ~txt:"2. Open " ());
    append step2 (mk_ext_link "https://console.cloud.google.com/auth/overview" "Google Auth Platform → Overview");
    append step2 (span ~txt:" → click Get Started (App name: cocyrus, Audience: External, your email)." ());
    append steps step2;

    let step3 = div ~cls:"mail-setup-step" () in
    append step3 (span ~txt:"3. Open " ());
    append step3 (mk_ext_link "https://console.cloud.google.com/auth/branding" "Branding");
    append step3 (span ~txt:", set Application home page & Privacy policy link to " ());
    append step3 (span ~cls:"mail-setup-code" ~txt:origin_url ());
    append step3 (span ~txt:" (leave App logo blank), add your domain under Authorized domains, and Save." ());
    append steps step3;

    let step4 = div ~cls:"mail-setup-step" () in
    append step4 (span ~txt:"4. Open " ());
    append step4 (mk_ext_link "https://console.cloud.google.com/auth/audience" "Audience");
    append step4 (span ~txt:" and click Publish app → In production (no Google verification needed for personal use; prevents 7-day token expiry)." ());
    append steps step4;

    let step5 = div ~cls:"mail-setup-step" () in
    append step5 (span ~txt:"5. Open " ());
    append step5 (mk_ext_link "https://console.cloud.google.com/auth/clients" "Clients");
    append step5 (span ~txt:" → Create client → Web application with Authorized redirect URI: " ());
    let code_el = span ~cls:"mail-setup-code" ~txt:redirect_uri () in
    let copy_b =
      btn ~cls:"subtle-action-btn mail-copy-btn" ~txt:"Copy"
        ~on_click:(fun _ ->
          copy_to_clipboard redirect_uri;
          st.toast <- Some "Copied Redirect URI")
        ()
    in
    append step5 code_el;
    append step5 copy_b;
    append steps step5;

    append steps
      (div ~cls:"mail-setup-step"
         ~children:
           [
             span
               ~txt:"6. Paste your Client ID & Client Secret (GOCSPX-...) below (stored locally on the daemon at 0600, never synced) and click Connect Gmail. On Google's unverified warning screen, click Advanced → Go to … (unsafe) once."
               ();
           ]
         ());
    append card steps;

    let form = div ~cls:"mail-setup-form" () in
    let cid_inp = Dom_html.createInput ~_type:(Js.string "text") doc in
    set_classes cid_inp "mail-setup-input";
    set_attr cid_inp "placeholder"
      (match ms_opt with
      | Some ms when ms.ms_client_id_preview <> "" ->
          "Client ID saved (" ^ ms.ms_client_id_preview ^ ") — paste to replace"
      | _ -> "Google OAuth Client ID (...apps.googleusercontent.com)");
    set_attr cid_inp "autocomplete" "off";
    set_attr cid_inp "name" "gmail_oauth_client_id";
    set_attr cid_inp "data-1p-ignore" "true";
    set_attr cid_inp "data-lpignore" "true";

    let sec_inp = Dom_html.createInput ~_type:(Js.string "text") doc in
    set_classes sec_inp "mail-setup-input is-secret-input";
    set_attr sec_inp "placeholder"
      (if configured then "Client Secret saved — paste GOCSPX-... to replace"
       else "Google OAuth Client Secret (GOCSPX-...)");
    set_attr sec_inp "autocomplete" "off";
    set_attr sec_inp "spellcheck" "false";
    set_attr sec_inp "name" "gmail_oauth_client_secret";
    set_attr sec_inp "data-1p-ignore" "true";
    set_attr sec_inp "data-lpignore" "true";

    append_all form [ (cid_inp :> Dom_html.element Js.t); (sec_inp :> Dom_html.element Js.t) ];

    let btns = div ~cls:"mail-setup-actions" () in
    let save_b =
      btn ~cls:"subtle-action-btn" ~txt:"Save Credentials"
        ~on_click:(fun _ ->
          let client_id = String.trim (Js.to_string cid_inp##.value) in
          let client_secret = String.trim (Js.to_string sec_inp##.value) in
          dispatch
            (State.Save_mail_config
               { client_id; client_secret; then_connect = false }))
        ()
    in
    let conn_b =
      btn ~cls:"subtle-action-btn is-primary"
        ~txt:"Connect Gmail"
        ~on_click:(fun _ ->
          let client_id = String.trim (Js.to_string cid_inp##.value) in
          let client_secret = String.trim (Js.to_string sec_inp##.value) in
          if client_id <> "" || client_secret <> "" then
            dispatch
              (State.Save_mail_config
                 { client_id; client_secret; then_connect = true })
          else dispatch State.Start_mail_oauth)
        ()
    in
    append_all btns [ save_b; conn_b ];
    append form btns;
    append card form);
  card

let render_page_view (st : State.t) dispatch ~page_id ~zoom_block_id =
  let container = div ~cls:"page-container" () in
  match Doc.get_page st.doc page_id with
  | None ->
      append container (span ~cls:"muted" ~txt:"Page not found." ());
      container
  | Some page ->
      let stats =
        Query.page_stats ~now_ms:(now_ms ()) st.doc ~today:st.today page.id
      in
      let is_daily =
        match page.kind with Doc.Daily _ -> true | _ -> false
      in
      let is_inbox = page.id = Doc.inbox_page_id && zoom_block_id = None in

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
        | None when not is_daily && not is_inbox ->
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
      let md_btn_ref : Dom_html.buttonElement Js.t option ref = ref None in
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
              let is_today = Date.equal d (today_date ()) in
              let today_pill =
                btn
                  ~cls:
                    (Printf.sprintf "daily-today-pill%s"
                       (if is_today then " is-today" else ""))
                  ~txt:"Today"
                  ~title:(if is_today then "Viewing Today" else "Jump to Today")
                  ~on_click:(fun _ -> dispatch (State.Open_daily (today_date ())))
                  ()
              in
              let next_b =
                btn ~cls:"daily-nav-btn" ~title:"Next day"
                  ~on_click:(fun _ -> dispatch (State.Open_daily (Date.next_day d)))
                  ()
              in
              append next_b (svg_icon ~cls:"icon-xs" Icons.arrow_right);
              let md_btn =
                btn ~cls:"icon-btn page-export-md-btn" ~title:"Export Markdown"
                  ~on_click:(fun _ -> dispatch (State.Export_page_md page.id))
                  ()
              in
              append md_btn (svg_icon ~cls:"icon-xs" Icons.download);
              md_btn_ref := Some md_btn;
              append_all actions [ prev_b; today_pill; next_b; md_btn ]
          | None -> ())
      | Doc.Normal | Doc.Template ->
          if is_inbox then (
            let comp_btn =
              btn ~cls:"subtle-action-btn is-primary mail-compose-btn"
                ~title:"Write a new email"
                ~on_click:(fun _ -> dispatch State.Mail_compose_new)
                ()
            in
            append comp_btn (svg_icon ~cls:"icon-xs" Icons.edit_compose);
            append comp_btn (span ~txt:"Compose" ());
            append actions comp_btn;

            let filter_wrap = div ~cls:"mail-filter-group" () in
            let all_f =
              btn
                ~cls:
                  (Printf.sprintf "mail-filter-btn%s"
                     (if st.inbox_filter = `All then " is-active" else ""))
                ~txt:"All"
                ~on_click:(fun _ -> dispatch (State.Set_inbox_filter `All))
                ()
            in
            let unread_f =
              btn
                ~cls:
                  (Printf.sprintf "mail-filter-btn%s"
                     (if st.inbox_filter = `Unread then " is-active" else ""))
                ~txt:"Unread"
                ~on_click:(fun _ -> dispatch (State.Set_inbox_filter `Unread))
                ()
            in
            append_all filter_wrap [ all_f; unread_f ];
            append actions filter_wrap;

            (match st.mail_status with
            | Some ms when ms.ms_connected ->
                let sync_lbl =
                  if ms.ms_syncing then
                    if ms.ms_total_count > 0 then
                      Printf.sprintf "Syncing %d/%d…" ms.ms_synced_count
                        ms.ms_total_count
                    else "Syncing…"
                  else "Sync"
                in
                let sync_b =
                  btn
                    ~cls:
                      (Printf.sprintf "subtle-action-btn%s"
                         (if ms.ms_syncing then " is-active" else ""))
                    ~title:"Sync Gmail now"
                    ~on_click:(fun _ ->
                      dispatch (State.Trigger_mail_sync { full = false }))
                    ()
                in
                append sync_b (svg_icon ~cls:"icon-xs" Icons.reset);
                append sync_b (span ~txt:sync_lbl ());
                append actions sync_b;

                let gear_b =
                  btn
                    ~cls:
                      (Printf.sprintf "subtle-action-btn%s"
                         (if st.mail_setup_open then " is-active" else ""))
                    ~title:("Connected: " ^ ms.ms_email)
                    ~on_click:(fun _ -> dispatch State.Toggle_mail_setup)
                    ()
                in
                append gear_b (svg_icon ~cls:"icon-xs" Icons.mail);
                append gear_b
                  (span ~cls:"action-label"
                     ~txt:(if ms.ms_email <> "" then ms.ms_email else "Gmail")
                     ());
                append actions gear_b
            | Some _ ->
                let conn_b =
                  btn ~cls:"subtle-action-btn"
                    ~title:"Connect Gmail account"
                    ~on_click:(fun _ -> dispatch State.Toggle_mail_setup)
                    ()
                in
                append conn_b (svg_icon ~cls:"icon-xs" Icons.mail);
                append conn_b (span ~txt:"Connect Gmail" ());
                append actions conn_b
            | None -> ()))
          else if page.kind = Doc.Template then (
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
            btn ~cls:"icon-btn page-export-md-btn" ~title:"Export Markdown"
              ~on_click:(fun _ -> dispatch (State.Export_page_md page.id))
              ()
          in
          append md_btn (svg_icon ~cls:"icon-xs" Icons.download);
          md_btn_ref := Some md_btn;
          append actions md_btn);

      append top_bar actions;
      append hdr top_bar;

      (* Hide Export Markdown if displaying it forces the header row onto an extra line *)
      (match !md_btn_ref with
      | Some md_btn ->
          let fit_md_btn () =
            try
              md_btn##.style##.display := Js.string "";
              let h_with =
                Js.float_of_number top_bar##getBoundingClientRect##.height
              in
              md_btn##.style##.display := Js.string "none";
              let h_without =
                Js.float_of_number top_bar##getBoundingClientRect##.height
              in
              if h_with <= h_without +. 4.0 then
                md_btn##.style##.display := Js.string ""
            with _ -> ()
          in
          ignore
            (Dom_html.window##requestAnimationFrame
               (Js.wrap_callback (fun _ -> fit_md_btn ())))
      | None -> ());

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

      (* Inbox Gmail setup / connection banner: wait until mail_status loads so
         an already-connected account never flashes the setup card on Inbox open *)
      if is_inbox then (
        let show_setup_card =
          st.mail_setup_open
          ||
          match st.mail_status with
          | Some ms -> not ms.ms_connected
          | None -> false
        in
        let connected =
          match st.mail_status with Some ms -> ms.ms_connected | None -> false
        in
        if show_setup_card then
          append container (render_mail_setup_card st dispatch);
        let active_cnt, unread_cnt = Doc.inbox_counts ~now_ms:(now_ms ()) st.doc in
        if active_cnt > 0 || connected then (
          let sub = div ~cls:"mail-inbox-summary" () in
          let txt =
            Printf.sprintf "%d in inbox · %d unread" active_cnt unread_cnt
          in
          append sub (span ~cls:"muted" ~txt ());
          append container sub));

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
      (* Empty new daily note: place Start Day button directly in the outline area *)
      let is_empty_daily =
        is_daily && zoom_block_id = None
        &&
        match page.children with
        | [] -> true
        | [ single_id ] -> (
            match Doc.get_block st.doc single_id with
            | Some b ->
                String.trim b.content = "" && b.children = []
                && not b.archived
            | None -> true)
        | _ -> false
      in
      if is_empty_daily then (
        let start_bar = div ~cls:"empty-day-start-bar" () in
        start_bar##.id := Js.string "empty-day-start-bar";
        let start_day_btn =
          btn ~cls:"subtle-action-btn start-day-btn is-primary"
            ~title:"Start Day (apply Daily Template)"
            ~on_click:(fun _ ->
              dispatch (State.Start_day { target_page_id = page.id }))
            ()
        in
        append start_day_btn (svg_icon ~cls:"icon-xs" Icons.sparkles);
        append start_day_btn (span ~cls:"start-day-label" ~txt:"Start Day" ());
        append start_bar start_day_btn;
        append start_bar
          (span ~cls:"empty-day-start-hint"
             ~txt:"Apply your Daily Template, or just start typing below." ());
        append container start_bar);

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
  let now = now_ms () in
  let bl_counts = Doc.all_backlink_counts st.doc in
  let table = div ~cls:"pages-table" () in
  List.iter
    (fun (p : Doc.page) ->
      let stats = Doc.page_stats ~now_ms:now st.doc p.id in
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
