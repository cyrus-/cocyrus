(* Renders resting (non-editing) rich inline block content:
   - Checkboxes (TODO / DOING / DONE)
   - Live Block References ((block_id)) with synchronized completion
   - Inline interactive Pomodoro timers {{pomo:25}}
   - Wiki links [[Page]], Tags #tag, bold, italic, code, strike, external links *)

open Js_of_ocaml
open Cocyrus_core
open Dom_util

let render_pomo_widget (st : State.t) dispatch (blk : Doc.block) mins =
  let is_running = State.is_block_pomo_running st blk.id in
  let is_active = State.is_block_pomo_active st blk.id in
  let is_done = blk.pomo_done > 0 in
  let rem = State.block_pomo_display_secs st blk mins in
  let wrap =
    span
      ~cls:
        (Printf.sprintf "inline-pomo%s%s%s"
           (if is_active then " is-active" else "")
           (if is_running then " is-running" else "")
           (if is_done && (not is_running) && not is_active then " is-done"
            else ""))
      ()
  in
  if is_done then
    wrap##.title :=
      Js.string
        (Printf.sprintf "%d pomodoro%s completed · Click to start another"
           blk.pomo_done
           (if blk.pomo_done = 1 then "" else "s"));
  set_attr wrap "data-pomo-pill" blk.id;
  wrap##.onclick :=
    Dom_html.handler (fun ev ->
        Dom_html.stopPropagation ev;
        dispatch (State.Pomo_toggle_block { block_id = blk.id; minutes = mins });
        Js._false);
  let ico_svg =
    if is_running then Icons.pause
    else if is_done && not is_active then Icons.check
    else Icons.play
  in
  let ico = svg_icon ~cls:"pomo-btn-icon" ico_svg in
  set_attr ico "data-pomo-icon" blk.id;
  let time_el = span ~cls:"pomo-time" ~txt:(format_mm_ss rem) () in
  set_attr time_el "data-pomo-time" blk.id;
  append wrap ico;
  append wrap time_el;
  if is_done then (
    let badge_txt =
      if is_running || is_active then
        if blk.pomo_done = 1 then "✓"
        else Printf.sprintf "✓%d" blk.pomo_done
      else if blk.pomo_done > 1 then Printf.sprintf "×%d" blk.pomo_done
      else ""
    in
    if badge_txt <> "" then (
      let badge = span ~cls:"pomo-done-pill" ~txt:badge_txt () in
      badge##.title :=
        Js.string
          (Printf.sprintf "%d pomodoro(s) completed on this block" blk.pomo_done);
      append wrap badge));
  wrap

(* Strip hidden metadata tags (like #today) from rendered tokens while keeping
   them in raw text when editing, and tidy adjacent spaces cleanly. *)
let clean_display_tokens tokens =
  let collapse_ws s =
    let buf = Buffer.create (String.length s) in
    let prev_sp = ref false in
    String.iter
      (fun c ->
        if c = ' ' then (
          if not !prev_sp then Buffer.add_char buf ' ';
          prev_sp := true)
        else (
          Buffer.add_char buf c;
          prev_sp := false))
      s;
    Buffer.contents buf
  in
  let is_hidden_display_tag t =
    let low = String.lowercase_ascii t in
    low = "today" || low = "streak"
  in
  let rec merge = function
    | [] -> []
    | Syntax.Tag t :: rest when is_hidden_display_tag t -> merge rest
    | Syntax.Text a :: Syntax.Text b :: rest ->
        merge (Syntax.Text (collapse_ws (a ^ b)) :: rest)
    | Syntax.Text a :: Syntax.Tag t :: rest when is_hidden_display_tag t ->
        merge (Syntax.Text a :: rest)
    | tok :: rest -> tok :: merge rest
  in
  let merged = merge tokens in
  (* Trim trailing space on final Text token if a hidden #today was at the end *)
  let rec trim_tail = function
    | [] -> []
    | [ Syntax.Text s ] ->
        let t =
          let i = ref (String.length s) in
          while !i > 0 && s.[!i - 1] = ' ' do
            decr i
          done;
          String.sub s 0 !i
        in
        if t = "" then [] else [ Syntax.Text t ]
    | hd :: tl -> hd :: trim_tail tl
  in
  trim_tail merged

let rec render_tokens ?(depth = 0) (st : State.t) dispatch ~(pane : State.pane_id)
    (blk : Doc.block) tokens container =
  List.iter
    (function
      | Syntax.Text s -> append container (text s)
      | Syntax.Bold s ->
          let el = Dom_html.createStrong doc in
          if depth < 2 then
            render_tokens ~depth:(depth + 1) st dispatch ~pane blk
              (clean_display_tokens (Syntax.parse_inline s))
              el
          else el##.textContent := Js.some (Js.string s);
          append container el
      | Syntax.Italic s ->
          let el = Dom_html.createEm doc in
          if depth < 2 then
            render_tokens ~depth:(depth + 1) st dispatch ~pane blk
              (clean_display_tokens (Syntax.parse_inline s))
              el
          else el##.textContent := Js.some (Js.string s);
          append container el
      | Syntax.Highlight s ->
          let el = Dom_html.document##createElement (Js.string "mark") in
          set_classes el "inline-hl";
          if depth < 2 then
            render_tokens ~depth:(depth + 1) st dispatch ~pane blk
              (clean_display_tokens (Syntax.parse_inline s))
              el
          else el##.textContent := Js.some (Js.string s);
          append container el
      | Syntax.Code s ->
          let el = Dom_html.createCode doc in
          set_classes el "inline-code";
          el##.textContent := Js.some (Js.string s);
          append container el
      | Syntax.Strike s ->
          let el = span ~cls:"inline-strike" ~txt:s () in
          append container el
      | Syntax.Pomo mins ->
          append container (render_pomo_widget st dispatch blk mins)
      | Syntax.Page_link title ->
          let el = span ~cls:"wiki-link" ~txt:title () in
          el##.title :=
            Js.string
              (Printf.sprintf "Open [[%s]] (Shift+Click for right sidebar)" title);
          el##.onclick :=
            Dom_html.handler (fun ev ->
                Dom_html.stopPropagation ev;
                let shift = Js.to_bool ev##.shiftKey in
                dispatch
                  (State.Open_page_by_title { title; in_right_pane = shift });
                Js._false);
          append container el
      | Syntax.Tag tag ->
          let el = span ~cls:"inline-tag" ~txt:("#" ^ tag) () in
          el##.title :=
            Js.string
              (Printf.sprintf "Open #%s page (Shift+Click for right sidebar)" tag);
          el##.onclick :=
            Dom_html.handler (fun ev ->
                Dom_html.stopPropagation ev;
                let shift = Js.to_bool ev##.shiftKey in
                dispatch
                  (State.Open_page_by_title
                     { title = tag; in_right_pane = shift });
                Js._false);
          append container el
      | Syntax.Block_ref target_id -> (
          match Doc.get_block st.doc target_id with
          | None ->
              let missing =
                span ~cls:"block-ref-missing"
                  ~txt:(Printf.sprintf "((missing:%s))" target_id)
                  ()
              in
              append container missing
          | Some target ->
              let target_meta = Syntax.parse_block_meta target.content in
              let ref_el = span ~cls:"block-ref-inline" () in
              render_tokens st dispatch ~pane target
                (clean_display_tokens (Syntax.parse_inline target_meta.body))
                ref_el;
              let badge = span ~cls:"block-ref-badge" ~txt:"↗" () in
              badge##.title := Js.string "Live block reference — click to inspect source";
              badge##.onclick :=
                Dom_html.handler (fun ev ->
                    Dom_html.stopPropagation ev;
                    (match Doc.find_page_of_block st.doc target_id with
                    | Some pid when pid = st.doc.settings.backlog_page_id ->
                        if not st.right_open then dispatch State.Toggle_right_pane;
                        dispatch (State.Select_right_tab pid);
                        dispatch
                          (State.Focus_block
                             {
                               pane = State.Right_pane;
                               embed_host = None;
                               block_id = target_id;
                               mode = State.Wysiwyg;
                               caret = `End;
                             })
                    | Some pid ->
                        dispatch (State.Open_page { page_id = pid; zoom = None })
                    | None -> ());
                    Js._false);
              append ref_el badge;
              append container ref_el)
      | Syntax.Ext_link { label; url } ->
          let a = Dom_html.createA doc in
          set_classes a "ext-link";
          a##.href := Js.string url;
          a##.target := Js.string "_blank";
          set_attr a "rel" "noopener noreferrer";
          a##.textContent := Js.some (Js.string label);
          a##.onclick :=
            Dom_html.handler (fun ev ->
                Dom_html.stopPropagation ev;
                Js._true);
          append container a
      | Syntax.Image { alt; url } ->
          let wrap = span ~cls:"inline-img-wrap" () in
          let img = Dom_html.createImg doc in
          set_classes img "inline-img";
          img##.src := Js.string url;
          img##.alt := Js.string alt;
          set_attr img "loading" "lazy";
          img##.title := Js.string "Click to enlarge";
          img##.onclick :=
            Dom_html.handler (fun ev ->
                Dom_html.stopPropagation ev;
                dispatch (State.Open_lightbox { url; alt });
                Js._false);
          append wrap img;
          append container wrap)
    tokens

let render_checkbox ?(extra_cls = "") ?on_shift_click (st : State.t) dispatch
    ~target_block_id state =
  let is_done = state = Syntax.Done in
  let is_doing = state = Syntax.Doing in
  let cb =
    btn
      ~cls:
        (Printf.sprintf "todo-checkbox%s%s%s"
           (if is_done then " is-done" else "")
           (if is_doing then " is-doing" else "")
           (if extra_cls <> "" then " " ^ extra_cls else ""))
      ~title:
        (if is_done then "Mark as TODO · Drag to move"
         else "Mark as DONE · Drag to move")
      ~on_click:(fun ev ->
        Dom_html.stopPropagation ev;
        match (Js.to_bool ev##.shiftKey, on_shift_click) with
        | true, Some f -> f ()
        | _ -> dispatch (State.Toggle_todo target_block_id))
      ()
  in
  ignore st;
  if is_done then append cb (svg_icon ~cls:"check-svg" Icons.check)
  else if is_doing then append cb (span ~cls:"doing-dot" ());
  cb

let effective_todo_of_block (st : State.t) (blk : Doc.block) =
  let ref_target = Doc.resolved_ref_block st.doc blk in
  let meta = Syntax.parse_block_meta blk.content in
  match (meta.todo, ref_target) with
  | Some (state, _), _ -> Some (state, blk.id)
  | None, Some target -> (
      match (Syntax.parse_block_meta target.content).todo with
      | Some (state, _) -> Some (state, target.id)
      | None -> None)
  | None, None -> None

let unwrap_email_hard_wraps (s : string) : string =
  if not (String.contains s '\n') then s
  else
    let is_structural line =
      let len = String.length line in
      if len = 0 then true
      else if len >= 2 && (line.[0] = ' ' || line.[0] = '\t') && (line.[1] = ' ' || line.[1] = '\t')
      then true
      else
        let t = String.trim line in
        let tl = String.length t in
        if tl = 0 then true
        else
          match t.[0] with
          | '-' | '*' | '>' | '#' -> true
          | '0' .. '9' ->
              let i = ref 0 in
              while !i < tl && t.[!i] >= '0' && t.[!i] <= '9' do
                incr i
              done;
              !i < tl && (t.[!i] = '.' || t.[!i] = ')')
          | _ -> false
    in
    let lines = String.split_on_char '\n' s in
    let buf = Buffer.create (String.length s) in
    let prev_len = ref 0 in
    let prev_colon = ref false in
    let first = ref true in
    List.iter
      (fun raw ->
        let trimmed = String.trim raw in
        if trimmed = "" then (
          if not !first then Buffer.add_char buf '\n';
          prev_len := 0;
          prev_colon := false;
          first := false)
        else if !first then (
          Buffer.add_string buf trimmed;
          prev_len := String.length trimmed;
          prev_colon := trimmed.[String.length trimmed - 1] = ':';
          first := false)
        else if !prev_len = 0 then (
          Buffer.add_char buf '\n';
          Buffer.add_string buf trimmed;
          prev_len := String.length trimmed;
          prev_colon := trimmed.[String.length trimmed - 1] = ':')
        else if (not !prev_colon) && !prev_len >= 52 && not (is_structural raw)
        then (
          Buffer.add_char buf ' ';
          Buffer.add_string buf trimmed;
          prev_len := String.length trimmed;
          prev_colon := trimmed.[String.length trimmed - 1] = ':')
        else (
          Buffer.add_char buf '\n';
          Buffer.add_string buf trimmed;
          prev_len := String.length trimmed;
          prev_colon := trimmed.[String.length trimmed - 1] = ':'))
      lines;
    Buffer.contents buf

(* Render the complete resting block display node *)
let render_block_display ?(show_checkbox = true) (st : State.t) dispatch
    ~(pane : State.pane_id) (blk : Doc.block) =
  let display_content =
    match blk.mail with
    | Some { kind = Doc.Mail_message; _ } -> unwrap_email_hard_wraps blk.content
    | _ -> blk.content
  in
  let ref_target = Doc.resolved_ref_block st.doc blk in
  let meta = Syntax.parse_block_meta display_content in
  let eff_todo = effective_todo_of_block st blk in
  let is_done =
    match eff_todo with Some (Syntax.Done, _) -> true | _ -> false
  in
  let is_ref = Option.is_some ref_target in
  let heading_cls =
    match meta.heading with
    | 1 -> " is-h1"
    | 2 -> " is-h2"
    | 3 -> " is-h3"
    | _ -> ""
  in
  let wrap =
    div
      ~cls:
        (Printf.sprintf "block-display%s%s%s%s" heading_cls
           (if is_done then " is-done" else "")
           (if is_ref then " is-live-ref" else "")
           (if Syntax.is_horizontal_rule blk.content then " is-hr" else ""))
      ()
  in
  if Syntax.is_horizontal_rule blk.content then (
    let hr = Dom_html.document##createElement (Js.string "hr") in
    set_classes hr "block-hr";
    append wrap hr;
    wrap)
  else (
  if show_checkbox then
    (match eff_todo with
    | Some (st_todo, todo_target_id) ->
        append wrap (render_checkbox st dispatch ~target_block_id:todo_target_id st_todo)
    | None -> ());
  let content_span = span ~cls:"block-rich-text" () in
  if String.trim blk.content = "" then (
    let ph = span ~cls:"block-placeholder" ~txt:"Type '/' for commands, '[[' to link..." () in
    append content_span ph)
  else (
    let tokens = clean_display_tokens (Syntax.parse_inline meta.body) in
    render_tokens st dispatch ~pane blk tokens content_span;
    (* If the block has completed pomos or an active pomo, even without explicit {{pomo:N}} text, show compact pill! *)
    let has_inline_pomo = Option.is_some (Syntax.extract_pomo_minutes blk.content) in
    if
      (not has_inline_pomo)
      && (blk.pomo_done > 0 || State.is_block_pomo_active st blk.id)
    then (
      append content_span (text " ");
      append content_span
        (render_pomo_widget st dispatch blk st.doc.settings.default_pomo_minutes)));
  append wrap content_span;
  wrap)

(* Populate a contenteditable WYSIWYG span with rich inline formatted nodes
   annotated with [data-md] so [serialize_editable_node] round-trips losslessly. *)
let rec render_wysiwyg_tokens ?(depth = 0) (st : State.t) tokens container =
  List.iter
    (function
      | Syntax.Text s -> append container (text s)
      | Syntax.Bold s ->
          let el = Dom_html.createStrong doc in
          set_attr el "data-md" "bold";
          if depth < 2 then
            render_wysiwyg_tokens ~depth:(depth + 1) st
              (clean_display_tokens (Syntax.parse_inline s))
              el
          else el##.textContent := Js.some (Js.string s);
          append container el
      | Syntax.Italic s ->
          let el = Dom_html.createEm doc in
          set_attr el "data-md" "italic";
          if depth < 2 then
            render_wysiwyg_tokens ~depth:(depth + 1) st
              (clean_display_tokens (Syntax.parse_inline s))
              el
          else el##.textContent := Js.some (Js.string s);
          append container el
      | Syntax.Highlight s ->
          let el = Dom_html.document##createElement (Js.string "mark") in
          set_classes el "inline-hl";
          set_attr el "data-md" "hl";
          if depth < 2 then
            render_wysiwyg_tokens ~depth:(depth + 1) st
              (clean_display_tokens (Syntax.parse_inline s))
              el
          else el##.textContent := Js.some (Js.string s);
          append container el
      | Syntax.Code s ->
          let el = Dom_html.createCode doc in
          set_classes el "inline-code";
          set_attr el "data-md" "code";
          el##.textContent := Js.some (Js.string s);
          append container el
      | Syntax.Strike s ->
          let el = span ~cls:"inline-strike" ~txt:s () in
          set_attr el "data-md" "strike";
          append container el
      | Syntax.Page_link title ->
          let el = span ~cls:"wiki-link" ~txt:title () in
          set_attr el "data-md" "link";
          append container el
      | Syntax.Tag tag ->
          if String.lowercase_ascii tag <> "today" then (
            let el = span ~cls:"inline-tag" ~txt:("#" ^ tag) () in
            set_attr el "data-md" "tag";
            if String.contains tag ' ' then set_attr el "data-multi" "1";
            append container el)
      | Syntax.Pomo _ -> () (* Rendered as live interactive pill alongside editable span *)
      | Syntax.Ext_link { label; url } ->
          let a = Dom_html.createA doc in
          set_classes a "ext-link";
          set_attr a "data-md" "ext";
          set_attr a "data-url" url;
          a##.textContent := Js.some (Js.string label);
          append container a
      | Syntax.Image { alt; url } ->
          append container (make_wysiwyg_image_node ~url ~alt)
      | Syntax.Block_ref target_id ->
          let label =
            match Doc.get_block st.doc target_id with
            | Some b -> Syntax.plain_label b.content
            | None -> Printf.sprintf "((%s))" target_id
          in
          let el = span ~cls:"block-ref-inline" ~txt:label () in
          set_attr el "data-md" "ref";
          set_attr el "data-ref" target_id;
          set_attr el "contenteditable" "false";
          append container el)
    tokens

let replace_nbsp s =
  (* Replace UTF-8 NBSP (\xC2\xA0) with regular ASCII space — fast-path when
     no 0xC2 byte is present so plain ASCII typing allocates zero Buffers. *)
  if not (String.contains s '\xc2') then s
  else
    let len = String.length s in
    let buf = Buffer.create len in
    let rec loop i =
      if i >= len then ()
      else if i + 1 < len && Char.code s.[i] = 0xC2 && Char.code s.[i + 1] = 0xA0
      then (
        Buffer.add_char buf ' ';
        loop (i + 2))
      else (
        Buffer.add_char buf s.[i];
        loop (i + 1))
    in
    loop 0;
    Buffer.contents buf

(* Losslessly serialize a WYSIWYG contenteditable DOM subtree (or Range fragment)
   back into canonical Markdown/Roam syntax. *)
let serialize_editable_node (root : #Dom.node Js.t) : string =
  let child_els_any = Js.Unsafe.get root (Js.string "childElementCount") in
  if Js.Optdef.test child_els_any && (Obj.magic child_els_any : int) = 0 then
    let tc : Js.js_string Js.t Js.Opt.t =
      Js.Unsafe.get root (Js.string "textContent")
    in
    let s = Js.Opt.case tc (fun () -> "") Js.to_string in
    replace_nbsp s
  else
  let buf = Buffer.create 64 in
  let rec emit_children (parent : Dom.node Js.t) =
    let nodes = parent##.childNodes in
    let n = nodes##.length in
    for i = 0 to n - 1 do
      match Js.Opt.to_option (nodes##item i) with
      | None -> ()
      | Some child ->
          let is_last = i = n - 1 in
          emit_node ~is_last child
    done
  and emit_node ~is_last (node : Dom.node Js.t) =
    let ntype = node##.nodeType in
    if ntype = Dom.TEXT then (
      let s = Js.Opt.case node##.nodeValue (fun () -> "") Js.to_string in
      Buffer.add_string buf (replace_nbsp s))
    else if ntype = Dom.ELEMENT then
      match Js.Opt.to_option (Dom_html.CoerceTo.element node) with
      | None -> emit_children node
      | Some el -> (
          let tag = String.uppercase_ascii (Js.to_string el##.tagName) in
          let md =
            Js.Opt.case
              (el##getAttribute (Js.string "data-md"))
              (fun () -> "")
              Js.to_string
          in
          let inner_text () =
            let s = Js.Opt.case el##.textContent (fun () -> "") Js.to_string in
            replace_nbsp s
          in
          let wrap_children_with prefix suffix =
            let start_pos = Buffer.length buf in
            Buffer.add_string buf prefix;
            let body_start = Buffer.length buf in
            emit_children node;
            if Buffer.length buf > body_start then Buffer.add_string buf suffix
            else Buffer.truncate buf start_pos
          in
          match md with
          | "bold" -> wrap_children_with "**" "**"
          | "italic" -> wrap_children_with "*" "*"
          | "hl" -> wrap_children_with "^^" "^^"
          | "code" ->
              let t = inner_text () in
              if t <> "" then (
                Buffer.add_char buf '`';
                Buffer.add_string buf t;
                Buffer.add_char buf '`')
          | "strike" ->
              let t = inner_text () in
              if t <> "" then (
                Buffer.add_string buf "~~";
                Buffer.add_string buf t;
                Buffer.add_string buf "~~")
          | "link" ->
              let t = String.trim (inner_text ()) in
              if t <> "" then (
                Buffer.add_string buf "[[";
                Buffer.add_string buf t;
                Buffer.add_string buf "]]")
          | "tag" ->
              let t = String.trim (inner_text ()) in
              if t <> "" then Buffer.add_string buf t
          | "ext" ->
              let label = inner_text () in
              let url =
                Js.Opt.case
                  (el##getAttribute (Js.string "data-url"))
                  (fun () -> label)
                  Js.to_string
              in
              if label <> "" then
                if label = url then Buffer.add_string buf url
                else Buffer.add_string buf (Printf.sprintf "[%s](%s)" label url)
          | "img" ->
              let url =
                Js.Opt.case
                  (el##getAttribute (Js.string "data-url"))
                  (fun () -> "")
                  Js.to_string
              in
              let alt =
                Js.Opt.case
                  (el##getAttribute (Js.string "data-alt"))
                  (fun () -> "image")
                  Js.to_string
              in
              if url <> "" then
                Buffer.add_string buf (Printf.sprintf "![%s](%s)" alt url)
          | "ref" ->
              let ref_id =
                Js.Opt.case
                  (el##getAttribute (Js.string "data-ref"))
                  (fun () -> "")
                  Js.to_string
              in
              if ref_id <> "" then
                Buffer.add_string buf (Printf.sprintf "((%s))" ref_id)
          | _ -> (
              match tag with
              | "BR" -> if not is_last then Buffer.add_char buf '\n'
              | "B" | "STRONG" -> wrap_children_with "**" "**"
              | "I" | "EM" -> wrap_children_with "*" "*"
              | "MARK" -> wrap_children_with "^^" "^^"
              | "CODE" ->
                  let t = inner_text () in
                  if t <> "" then (
                    Buffer.add_char buf '`';
                    Buffer.add_string buf t;
                    Buffer.add_char buf '`')
              | "DIV" | "P" ->
                  if Buffer.length buf > 0 then Buffer.add_char buf '\n';
                  emit_children node
              | _ -> emit_children node))
    else emit_children node
  in
  emit_children (root :> Dom.node Js.t);
  Buffer.contents buf
