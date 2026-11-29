(* Ergonomic DOM & browser helpers for js_of_ocaml. *)

open Js_of_ocaml
open Cocyrus_core

let doc = Dom_html.document
let win = Dom_html.window

let now_ms () : float =
  let d = new%js Js.date_now in
  Js.to_float d##getTime

let today_date () : Date.t =
  let d = new%js Js.date_now in
  let year = d##getFullYear in
  let month = d##getMonth + 1 in
  let day = d##getDate in
  Date.make ~year ~month ~day

let now_hhmm () : string =
  let d = new%js Js.date_now in
  Printf.sprintf "%02d:%02d" d##getHours d##getMinutes

let clear_children (node : #Dom.node Js.t) =
  let rec loop () =
    match Js.Opt.to_option node##.firstChild with
    | None -> ()
    | Some child ->
        ignore (node##removeChild child);
        loop ()
  in
  loop ()

let set_classes (el : #Dom_html.element Js.t) cls =
  el##.className := Js.string cls

let set_attr (el : #Dom_html.element Js.t) k v =
  el##setAttribute (Js.string k) (Js.string v)

let text s = doc##createTextNode (Js.string s)

let append (parent : #Dom.node Js.t) (child : #Dom.node Js.t) =
  Dom.appendChild parent child

let append_all parent children = List.iter (append parent) children

let div ?(cls = "") ?(children = []) () =
  let el = Dom_html.createDiv doc in
  if cls <> "" then set_classes el cls;
  append_all el children;
  el

let span ?(cls = "") ?(txt = "") () =
  let el = Dom_html.createSpan doc in
  if cls <> "" then set_classes el cls;
  if txt <> "" then el##.textContent := Js.some (Js.string txt);
  el

let btn ?(cls = "") ?(title = "") ?(txt = "") ?on_click () =
  let el = Dom_html.createButton ~_type:(Js.string "button") doc in
  if cls <> "" then set_classes el cls;
  if title <> "" then el##.title := Js.string title;
  if txt <> "" then el##.textContent := Js.some (Js.string txt);
  (match on_click with
  | Some f ->
      el##.onclick :=
        Dom_html.handler (fun ev ->
            f ev;
            Js._false)
  | None -> ());
  el

let svg_icon ?(cls = "icon") svg_markup =
  let el = Dom_html.createSpan doc in
  set_classes el cls;
  el##.innerHTML := Js.string svg_markup;
  el

(* Crisp 16x16 / 24x24 Lucide-style inline SVGs *)
module Icons = struct
  let mk body =
    Printf.sprintf
      {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round">%s</svg>|}
      body

  let calendar =
    mk
      {|<rect x="3" y="4" width="18" height="18" rx="2"/><line x1="16" y1="2" x2="16" y2="6"/><line x1="8" y1="2" x2="8" y2="6"/><line x1="3" y1="10" x2="21" y2="10"/>|}

  let layers =
    mk
      {|<polygon points="12 2 2 7 12 12 22 7 12 2"/><polyline points="2 17 12 22 22 17"/><polyline points="2 12 12 17 22 12"/>|}

  let sparkles =
    mk
      {|<path d="M12 3l1.9 5.8L20 11l-6.1 2.2L12 19l-1.9-5.8L4 11l6.1-2.2z"/>|}

  let search =
    mk {|<circle cx="11" cy="11" r="7"/><line x1="21" y1="21" x2="16.65" y2="16.65"/>|}

  let play =
    mk {|<polygon points="6 4 20 12 6 20 6 4" fill="currentColor" stroke="none"/>|}

  let pause =
    mk
      {|<rect x="6" y="4" width="4" height="16" rx="1" fill="currentColor" stroke="none"/><rect x="14" y="4" width="4" height="16" rx="1" fill="currentColor" stroke="none"/>|}

  let reset =
    mk {|<path d="M3 12a9 9 0 1 0 3-6.7L3 8"/><path d="M3 3v5h5"/>|}

  let check = mk {|<polyline points="20 6 9 17 4 12"/>|}

  let timer =
    mk
      {|<circle cx="12" cy="13" r="8"/><path d="M12 9v4l2.5 1.5"/><path d="M9 2h6"/><path d="M12 2v3"/>|}

  let chevron_right = mk {|<polyline points="9 18 15 12 9 6"/>|}
  let chevron_down = mk {|<polyline points="6 9 12 15 18 9"/>|}
  let chevron_left = mk {|<polyline points="15 18 9 12 15 6"/>|}

  let arrow_right =
    mk {|<line x1="5" y1="12" x2="19" y2="12"/><polyline points="12 5 19 12 12 19"/>|}

  let arrow_left =
    mk {|<line x1="19" y1="12" x2="5" y2="12"/><polyline points="12 19 5 12 12 5"/>|}

  let sidebar_right =
    mk {|<rect x="3" y="3" width="18" height="18" rx="2"/><line x1="15" y1="3" x2="15" y2="21"/>|}

  let sidebar_left =
    mk {|<rect x="3" y="3" width="18" height="18" rx="2"/><line x1="9" y1="3" x2="9" y2="21"/>|}

  let pin =
    mk
      {|<path d="M12 17v5"/><path d="M9 10.76a2 2 0 0 1-1.11 1.79l-1.78.9A2 2 0 0 0 5 15.24V16h14v-.76a2 2 0 0 0-1.11-1.79l-1.78-.9A2 2 0 0 1 15 10.76V6a1 1 0 0 1 1-1h1V3H7v2h1a1 1 0 0 1 1 1z"/>|}

  let sun =
    mk
      {|<circle cx="12" cy="12" r="4"/><path d="M12 2v2M12 20v2M4.93 4.93l1.41 1.41M17.66 17.66l1.41 1.41M2 12h2M20 12h2M6.34 17.66l-1.41 1.41M19.07 4.93l-1.41 1.41"/>|}

  let moon =
    mk {|<path d="M21 12.79A9 9 0 1 1 11.21 3 7 7 0 0 0 21 12.79z"/>|}

  let volume_on =
    mk
      {|<polygon points="11 5 6 9 2 9 2 15 6 15 11 19 11 5"/><path d="M15.54 8.46a5 5 0 0 1 0 7.07"/><path d="M19.07 4.93a10 10 0 0 1 0 14.14"/>|}

  let volume_off =
    mk
      {|<polygon points="11 5 6 9 2 9 2 15 6 15 11 19 11 5"/><line x1="23" y1="9" x2="17" y2="15"/><line x1="17" y1="9" x2="23" y2="15"/>|}

  let plus =
    mk {|<line x1="12" y1="5" x2="12" y2="19"/><line x1="5" y1="12" x2="19" y2="12"/>|}

  let x_mark =
    mk {|<line x1="18" y1="6" x2="6" y2="18"/><line x1="6" y1="6" x2="18" y2="18"/>|}

  let download =
    mk
      {|<path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/><polyline points="7 10 12 15 17 10"/><line x1="12" y1="15" x2="12" y2="3"/>|}

  let upload =
    mk
      {|<path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/><polyline points="17 8 12 3 7 8"/><line x1="12" y1="3" x2="12" y2="15"/>|}

  let keyboard =
    mk
      {|<rect x="2" y="5" width="20" height="14" rx="2"/><line x1="6" y1="9" x2="6.01" y2="9"/><line x1="10" y1="9" x2="10.01" y2="9"/><line x1="14" y1="9" x2="14.01" y2="9"/><line x1="18" y1="9" x2="18.01" y2="9"/><line x1="8" y1="15" x2="16" y2="15"/>|}

  let external_link =
    mk
      {|<path d="M18 13v6a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V8a2 2 0 0 1 2-2h6"/><polyline points="15 3 21 3 21 9"/><line x1="10" y1="14" x2="21" y2="3"/>|}

  let list_checks =
    mk
      {|<path d="M10 6h11M10 12h11M10 18h11"/><polyline points="3 6 4.5 7.5 7 5"/><polyline points="3 12 4.5 13.5 7 11"/><polyline points="3 18 4.5 19.5 7 17"/>|}

  let file_text =
    mk
      {|<path d="M14 2H6a2 2 0 0 0-2 2v16a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V8z"/><polyline points="14 2 14 8 20 8"/><line x1="16" y1="13" x2="8" y2="13"/><line x1="16" y1="17" x2="8" y2="17"/>|}

  let undo =
    mk {|<path d="M3 7v6h6"/><path d="M21 17a9 9 0 0 0-9-9 9 9 0 0 0-6 2.3L3 13"/>|}

  let inbox_out =
    mk
      {|<polyline points="22 12 16 12 14 15 10 15 8 12 2 12"/><path d="M5.45 5.11L2 12v6a2 2 0 0 0 2 2h16a2 2 0 0 0 2-2v-6l-3.45-6.89A2 2 0 0 0 16.76 4H7.24a2 2 0 0 0-1.79 1.11z"/>|}
end

let auto_resize_textarea (ta : Dom_html.textAreaElement Js.t) =
  ta##.style##.height := Js.string "auto";
  let h = ta##.scrollHeight in
  let target = max 24 h in
  ta##.style##.height := Js.string (Printf.sprintf "%dpx" target)

let get_caret (ta : Dom_html.textAreaElement Js.t) : int * int =
  let s : int = Js.Unsafe.get ta (Js.string "selectionStart") in
  let e : int = Js.Unsafe.get ta (Js.string "selectionEnd") in
  (s, e)

let set_caret (ta : Dom_html.textAreaElement Js.t) pos =
  let len = ta##.value##.length in
  let p = max 0 (min len pos) in
  ignore
    (Js.Unsafe.meth_call ta "setSelectionRange"
       [| Js.Unsafe.inject p; Js.Unsafe.inject p |])

let event_key (ev : Dom_html.keyboardEvent Js.t) : string =
  Js.Optdef.case ev##.key (fun () -> "") Js.to_string

let download_text_file ~filename ~mime content =
  let blob_ctor = Js.Unsafe.global##._Blob in
  let parts = Js.array [| Js.string content |] in
  let opts = Js.Unsafe.obj [| ("type", Js.Unsafe.inject (Js.string mime)) |] in
  let blob = Js.Unsafe.new_obj blob_ctor [| Js.Unsafe.inject parts; Js.Unsafe.inject opts |] in
  let url_obj = Js.Unsafe.global##._URL in
  let obj_url : Js.js_string Js.t =
    Js.Unsafe.meth_call url_obj "createObjectURL" [| Js.Unsafe.inject blob |]
  in
  let a = Dom_html.createA doc in
  a##.href := obj_url;
  set_attr a "download" filename;
  a##.style##.display := Js.string "none";
  append doc##.body a;
  ignore (Js.Unsafe.meth_call a "click" [||]);
  Dom.removeChild doc##.body a;
  ignore (Js.Unsafe.meth_call url_obj "revokeObjectURL" [| Js.Unsafe.inject obj_url |])

let trigger_file_upload ~accept ~on_load =
  let input = Dom_html.createInput ~_type:(Js.string "file") doc in
  set_attr input "accept" accept;
  input##.style##.display := Js.string "none";
  input##.onchange :=
    Dom_html.handler (fun _ ->
        let files_opt = Js.Opt.to_option input##.files in
        (match files_opt with
        | Some files when files##.length > 0 -> (
            match Js.Opt.to_option (files##item 0) with
            | Some file ->
                let reader = new%js File.fileReader in
                reader##.onloadend :=
                  Dom.handler (fun _ ->
                      (match Js.Opt.to_option (File.CoerceTo.string reader##.result) with
                      | Some s -> on_load (Js.to_string s)
                      | None -> ());
                      Js._true);
                reader##readAsText file
            | None -> ())
        | _ -> ());
        Dom.removeChild doc##.body input;
        Js._true);
  append doc##.body input;
  ignore (Js.Unsafe.meth_call input "click" [||])

let format_mm_ss total_secs =
  let s = max 0 total_secs in
  Printf.sprintf "%02d:%02d" (s / 60) (s mod 60)

let get_rect (el : #Dom_html.element Js.t) =
  let r = el##getBoundingClientRect in
  (Js.to_float r##.left, Js.to_float r##.top, Js.to_float r##.bottom)

let viewport_size () =
  let w = float_of_int win##.innerWidth in
  let h = float_of_int win##.innerHeight in
  (w, h)

let clear_browser_selection () =
  try
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    if Js.Opt.test sel then
      ignore (Js.Unsafe.meth_call sel "removeAllRanges" [||])
  with _ -> ()

let browser_selection_non_empty () =
  try
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    if Js.Opt.test sel then
      let s : Js.js_string Js.t = Js.Unsafe.meth_call sel "toString" [||] in
      String.length (Js.to_string s) > 0
    else false
  with _ -> false

let copy_to_clipboard (txt : string) =
  let fallback () =
    try
      let ta = Dom_html.createTextarea doc in
      ta##.value := Js.string txt;
      ta##.style##.position := Js.string "fixed";
      ta##.style##.opacity := Js.string "0";
      append doc##.body ta;
      ta##select;
      ignore
        (Js.Unsafe.meth_call doc "execCommand"
           [| Js.Unsafe.inject (Js.string "copy") |]);
      Dom.removeChild doc##.body ta
    with _ -> ()
  in
  try
    let nav = Js.Unsafe.get win (Js.string "navigator") in
    let clip = Js.Unsafe.get nav (Js.string "clipboard") in
    if Js.Optdef.test clip then
      ignore
        (Js.Unsafe.meth_call clip "writeText"
           [| Js.Unsafe.inject (Js.string txt) |])
    else fallback ()
  with _ -> fallback ()

(* ContentEditable caret & range utilities for WYSIWYG editing *)
let place_caret_in_editable (el : #Dom_html.element Js.t) (target_offset : int) =
  try
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    let range = Js.Unsafe.meth_call doc "createRange" [||] in
    let rem = ref (max 0 target_offset) in
    let placed = ref false in
    let rec walk (node : Dom.node Js.t) =
      if not !placed then
        let ntype = node##.nodeType in
        if ntype = Dom.TEXT then (
          let txt =
            Js.Opt.case node##.nodeValue (fun () -> "") Js.to_string
          in
          let len = String.length txt in
          if !rem <= len then (
            ignore
              (Js.Unsafe.meth_call range "setStart"
                 [| Js.Unsafe.inject node; Js.Unsafe.inject !rem |]);
            ignore
              (Js.Unsafe.meth_call range "collapse" [| Js.Unsafe.inject Js._true |]);
            placed := true)
          else rem := !rem - len)
        else
          let children = node##.childNodes in
          for i = 0 to children##.length - 1 do
            if not !placed then
              match Js.Opt.to_option (children##item i) with
              | Some c -> walk c
              | None -> ()
          done
    in
    walk (el :> Dom.node Js.t);
    if not !placed then (
      ignore (Js.Unsafe.meth_call range "selectNodeContents" [| Js.Unsafe.inject el |]);
      ignore (Js.Unsafe.meth_call range "collapse" [| Js.Unsafe.inject Js._false |]));
    ignore (Js.Unsafe.meth_call sel "removeAllRanges" [||]);
    ignore (Js.Unsafe.meth_call sel "addRange" [| range |])
  with _ -> ()

let place_caret_end_editable (el : #Dom_html.element Js.t) =
  try
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    let range = Js.Unsafe.meth_call doc "createRange" [||] in
    ignore (Js.Unsafe.meth_call range "selectNodeContents" [| Js.Unsafe.inject el |]);
    ignore (Js.Unsafe.meth_call range "collapse" [| Js.Unsafe.inject Js._false |]);
    ignore (Js.Unsafe.meth_call sel "removeAllRanges" [||]);
    ignore (Js.Unsafe.meth_call sel "addRange" [| range |])
  with _ -> ()

let focus_no_scroll (el : #Dom_html.element Js.t) =
  try
    let opts =
      Js.Unsafe.obj [| ("preventScroll", Js.Unsafe.inject Js._true) |]
    in
    ignore (Js.Unsafe.meth_call el "focus" [| Js.Unsafe.inject opts |])
  with _ -> el##focus

let place_caret_at_point_editable (el : #Dom_html.element Js.t) (x : float)
    (y : float) =
  let ok =
    try
      let crfp = Js.Unsafe.get doc (Js.string "caretRangeFromPoint") in
      if Js.Optdef.test crfp then
        let r =
          Js.Unsafe.meth_call doc "caretRangeFromPoint"
            [| Js.Unsafe.inject x; Js.Unsafe.inject y |]
        in
        if Js.Opt.test r then (
          let sc : Dom.node Js.t = Js.Unsafe.get r (Js.string "startContainer") in
          let inside : bool =
            Js.to_bool
              (Js.Unsafe.meth_call el "contains" [| Js.Unsafe.inject sc |])
          in
          if inside then (
            let sel = Js.Unsafe.meth_call win "getSelection" [||] in
            ignore (Js.Unsafe.meth_call sel "removeAllRanges" [||]);
            ignore (Js.Unsafe.meth_call sel "addRange" [| r |]);
            true)
          else false)
        else false
      else
        let cpfp = Js.Unsafe.get doc (Js.string "caretPositionFromPoint") in
        if Js.Optdef.test cpfp then
          let pos =
            Js.Unsafe.meth_call doc "caretPositionFromPoint"
              [| Js.Unsafe.inject x; Js.Unsafe.inject y |]
          in
          if Js.Opt.test pos then (
            let offset_node : Dom.node Js.t =
              Js.Unsafe.get pos (Js.string "offsetNode")
            in
            let offset : int = Js.Unsafe.get pos (Js.string "offset") in
            let inside : bool =
              Js.to_bool
                (Js.Unsafe.meth_call el "contains"
                   [| Js.Unsafe.inject offset_node |])
            in
            if inside then (
              let r = Js.Unsafe.meth_call doc "createRange" [||] in
              ignore
                (Js.Unsafe.meth_call r "setStart"
                   [| Js.Unsafe.inject offset_node; Js.Unsafe.inject offset |]);
              ignore
                (Js.Unsafe.meth_call r "collapse" [| Js.Unsafe.inject Js._true |]);
              let sel = Js.Unsafe.meth_call win "getSelection" [||] in
              ignore (Js.Unsafe.meth_call sel "removeAllRanges" [||]);
              ignore (Js.Unsafe.meth_call sel "addRange" [| r |]);
              true)
            else false)
          else false
        else false
    with _ -> false
  in
  if not ok then
    let rect = el##getBoundingClientRect in
    if x <= Js.to_float rect##.left +. 2.0 then place_caret_in_editable el 0
    else place_caret_end_editable el

(* Returns (caret_offset, sel_len, total_len, at_first_line, at_last_line) *)
let get_editable_caret_info (el : #Dom_html.element Js.t) =
  try
    let total_str =
      Js.Opt.case el##.textContent (fun () -> "") Js.to_string
    in
    let total_len = String.length total_str in
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    let range_count : int = Js.Unsafe.get sel (Js.string "rangeCount") in
    if range_count <= 0 then (total_len, 0, total_len, true, true)
    else
      let r = Js.Unsafe.meth_call sel "getRangeAt" [| Js.Unsafe.inject 0 |] in
      let sel_str : Js.js_string Js.t = Js.Unsafe.meth_call r "toString" [||] in
      let sel_len = String.length (Js.to_string sel_str) in
      let pre = Js.Unsafe.meth_call doc "createRange" [||] in
      ignore (Js.Unsafe.meth_call pre "selectNodeContents" [| Js.Unsafe.inject el |]);
      let sc = Js.Unsafe.get r (Js.string "startContainer") in
      let so = Js.Unsafe.get r (Js.string "startOffset") in
      ignore (Js.Unsafe.meth_call pre "setEnd" [| sc; so |]);
      let pre_str : Js.js_string Js.t = Js.Unsafe.meth_call pre "toString" [||] in
      let caret_offset = String.length (Js.to_string pre_str) in
      let el_rect = el##getBoundingClientRect in
      let el_top = Js.to_float el_rect##.top in
      let el_bot = Js.to_float el_rect##.bottom in
      let r_rect : Dom_html.clientRect Js.t =
        Js.Unsafe.meth_call r "getBoundingClientRect" [||]
      in
      let r_h = Js.to_float r_rect##.bottom -. Js.to_float r_rect##.top in
      let at_first, at_last =
        if r_h <= 0.5 then
          (caret_offset = 0 || el_bot -. el_top < 26.0,
           caret_offset + sel_len >= total_len || el_bot -. el_top < 26.0)
        else
          (Js.to_float r_rect##.top <= el_top +. 8.0,
           Js.to_float r_rect##.bottom >= el_bot -. 8.0)
      in
      (caret_offset, sel_len, total_len, at_first, at_last)
  with _ -> (0, 0, 0, true, true)

(* Clone editable element contents before & after the current caret into two DocumentFragments *)
let clone_editable_split (el : #Dom_html.element Js.t) =
  try
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    let range_count : int = Js.Unsafe.get sel (Js.string "rangeCount") in
    if range_count <= 0 then None
    else
      let r = Js.Unsafe.meth_call sel "getRangeAt" [| Js.Unsafe.inject 0 |] in
      let sc = Js.Unsafe.get r (Js.string "startContainer") in
      let so = Js.Unsafe.get r (Js.string "startOffset") in
      let ec = Js.Unsafe.get r (Js.string "endContainer") in
      let eo = Js.Unsafe.get r (Js.string "endOffset") in
      let before_r = Js.Unsafe.meth_call doc "createRange" [||] in
      ignore (Js.Unsafe.meth_call before_r "selectNodeContents" [| Js.Unsafe.inject el |]);
      ignore (Js.Unsafe.meth_call before_r "setEnd" [| sc; so |]);
      let after_r = Js.Unsafe.meth_call doc "createRange" [||] in
      ignore (Js.Unsafe.meth_call after_r "selectNodeContents" [| Js.Unsafe.inject el |]);
      ignore (Js.Unsafe.meth_call after_r "setStart" [| ec; eo |]);
      let b_frag : Dom.node Js.t = Js.Unsafe.meth_call before_r "cloneContents" [||] in
      let a_frag : Dom.node Js.t = Js.Unsafe.meth_call after_r "cloneContents" [||] in
      Some (b_frag, a_frag)
  with _ -> None

let text_before_editable_caret (el : #Dom_html.element Js.t) =
  try
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    let range_count : int = Js.Unsafe.get sel (Js.string "rangeCount") in
    if range_count <= 0 then ""
    else
      let r = Js.Unsafe.meth_call sel "getRangeAt" [| Js.Unsafe.inject 0 |] in
      let pre = Js.Unsafe.meth_call doc "createRange" [||] in
      ignore (Js.Unsafe.meth_call pre "selectNodeContents" [| Js.Unsafe.inject el |]);
      let sc = Js.Unsafe.get r (Js.string "startContainer") in
      let so = Js.Unsafe.get r (Js.string "startOffset") in
      ignore (Js.Unsafe.meth_call pre "setEnd" [| sc; so |]);
      let s : Js.js_string Js.t = Js.Unsafe.meth_call pre "toString" [||] in
      Js.to_string s
  with _ -> ""
