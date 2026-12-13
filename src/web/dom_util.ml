(* cocyrus DOM & browser helpers. Generic element builders, events, clipboard,
   file download/upload etc. come from cycommon (vendor/cycommon/src/web/html.ml). *)

open Js_of_ocaml
open Cocyrus_core
include Cycommon_web.Html

let today_date () : Date.t =
  let d = new%js Js.date_now in
  let year = d##getFullYear in
  let month = d##getMonth + 1 in
  let day = d##getDate in
  Date.make ~year ~month ~day

let now_hhmm () : string =
  let d = new%js Js.date_now in
  Printf.sprintf "%02d:%02d" d##getHours d##getMinutes

let local_epoch_ms ~(date : Date.t) ~hour ~minute : float =
  let d =
    new%js Js.date_min date.Date.year (date.Date.month - 1) date.Date.day hour
      minute
  in
  Js.to_float d##getTime

let format_time_12h ~hour ~minute =
  let suffix = if hour >= 12 then "PM" else "AM" in
  let h12 =
    let m = hour mod 12 in
    if m = 0 then 12 else m
  in
  if minute = 0 then Printf.sprintf "%d:00 %s" h12 suffix
  else Printf.sprintf "%d:%02d %s" h12 minute suffix

let format_snooze_until (ts_ms : float) : string =
  let d = new%js Js.date_fromTimeValue (Js.number_of_float ts_ms) in
  let target =
    Date.make ~year:d##getFullYear ~month:(d##getMonth + 1) ~day:d##getDate
  in
  let today = today_date () in
  let tomorrow = Date.next_day today in
  let time_s = format_time_12h ~hour:d##getHours ~minute:d##getMinutes in
  if Date.equal target today then "Today, " ^ time_s
  else if Date.equal target tomorrow then "Tomorrow, " ^ time_s
  else
    let diff =
      let rec count cur n =
        if n > 6 then 7
        else if Date.equal cur target then n
        else count (Date.next_day cur) (n + 1)
      in
      if Date.compare target today > 0 then count today 0 else 7
    in
    if diff <= 6 then
      Printf.sprintf "%s, %s"
        (Date.weekday_short (Date.day_of_week target))
        time_s
    else
      Printf.sprintf "%s %d, %s"
        (Date.month_short target.Date.month)
        target.Date.day time_s

let format_short_date (ts_ms : float) : string =
  let d = new%js Js.date_fromTimeValue (Js.number_of_float ts_ms) in
  let y = d##getFullYear in
  let m = d##getMonth + 1 in
  let day = d##getDate in
  let today = today_date () in
  if y = today.Date.year then Printf.sprintf "%s %d" (Date.month_short m) day
  else Printf.sprintf "%s %d, %d" (Date.month_short m) day y

let format_full_date_time (ts_ms : float) : string =
  let d = new%js Js.date_fromTimeValue (Js.number_of_float ts_ms) in
  let y = d##getFullYear in
  let m = d##getMonth + 1 in
  let day = d##getDate in
  let time_s = format_time_12h ~hour:d##getHours ~minute:d##getMinutes in
  Printf.sprintf "%s %d, %d, %s" (Date.month_short m) day y time_s

let iso_date_and_hhmm_of_ms (ts_ms : float) : string * string =
  let d = new%js Js.date_fromTimeValue (Js.number_of_float ts_ms) in
  let date_s =
    Printf.sprintf "%04d-%02d-%02d" d##getFullYear (d##getMonth + 1) d##getDate
  in
  let time_s = Printf.sprintf "%02d:%02d" d##getHours d##getMinutes in
  (date_s, time_s)

let parse_custom_snooze ~date_iso ~time_hhmm : float option =
  match Date.of_iso (String.trim date_iso) with
  | None -> None
  | Some date -> (
      match String.split_on_char ':' (String.trim time_hhmm) with
      | [ h_s; m_s ] -> (
          try
            let hour = max 0 (min 23 (int_of_string h_s)) in
            let minute = max 0 (min 59 (int_of_string m_s)) in
            Some (local_epoch_ms ~date ~hour ~minute)
          with _ -> None)
      | _ -> None)

(* Gmail-style snooze presets; index 0 ("Next morning") is always the default. *)
let next_recurrence_ms ~(morning_hour : int) (r : Syntax.recurrence) : float =
  let now_d = new%js Js.date_now in
  let cur_h = now_d##getHours in
  let today = today_date () in
  let date =
    Syntax.next_recurrence_date ~today ~include_today:(cur_h < morning_hour) r
  in
  local_epoch_ms ~date ~hour:morning_hour ~minute:0

let shared_recurrence_of_blocks (doc : Doc.t) (block_ids : Doc.block_id list) :
    Syntax.recurrence option =
  match block_ids with
  | [] -> None
  | first :: rest -> (
      let rec_of bid =
        match Doc.get_block doc bid with
        | None -> None
        | Some b ->
            let t = Option.value (Doc.resolved_ref_block doc b) ~default:b in
            Syntax.parse_recurrence t.content
      in
      match rec_of first with
      | None -> None
      | Some r ->
          if
            List.for_all
              (fun bid ->
                match rec_of bid with
                | Some r2 -> r2.Syntax.kind = r.Syntax.kind
                | None -> false)
              rest
          then Some r
          else None)

let snooze_presets ?(recurrence : Syntax.recurrence option = None)
    ~(morning_hour : int) () : (string * string * float) list =
  let now_d = new%js Js.date_now in
  let cur_h = now_d##getHours in
  let today = today_date () in
  let next_morning_date =
    if cur_h < morning_hour then today else Date.next_day today
  in
  let next_morning_ms =
    local_epoch_ms ~date:next_morning_date ~hour:morning_hour ~minute:0
  in
  let next_morning_label =
    if cur_h < morning_hour then "This morning" else "Tomorrow morning"
  in
  let later_opt =
    if cur_h < 21 then
      let h = min 22 (max (cur_h + 3) (morning_hour + 4)) in
      let h = if h <= cur_h then min 23 (cur_h + 1) else h in
      if h > cur_h then
        let ms = local_epoch_ms ~date:today ~hour:h ~minute:0 in
        Some ("Later today", format_snooze_until ms, ms)
      else None
    else None
  in
  let rec add_days d n =
    if n <= 0 then d else add_days (Date.next_day d) (n - 1)
  in
  let dow = Date.day_of_week today in
  let sat_offset =
    let raw = (6 - dow + 7) mod 7 in
    if raw = 0 then 7 else raw
  in
  let weekend_ms =
    local_epoch_ms ~date:(add_days today sat_offset) ~hour:morning_hour ~minute:0
  in
  let mon_offset =
    let raw = (1 - dow + 7) mod 7 in
    if raw = 0 then 7 else raw
  in
  let next_week_ms =
    local_epoch_ms ~date:(add_days today mon_offset) ~hour:morning_hour ~minute:0
  in
  let base =
    [ (next_morning_label, format_snooze_until next_morning_ms, next_morning_ms) ]
  in
  let base =
    match later_opt with Some x -> base @ [ x ] | None -> base
  in
  let std =
    base
    @ [
        ("This weekend", format_snooze_until weekend_ms, weekend_ms);
        ("Next week", format_snooze_until next_week_ms, next_week_ms);
      ]
  in
  match recurrence with
  | None -> std
  | Some r ->
      let rec_ms = next_recurrence_ms ~morning_hour r in
      let rec_preset =
        ("Next " ^ r.Syntax.raw_label, format_snooze_until rec_ms, rec_ms)
      in
      let deduped = List.filter (fun (_, _, ts) -> ts <> rec_ms) std in
      rec_preset :: deduped

(* Crisp 16x16 / 24x24 Lucide-style inline SVGs *)
module Icons = struct
  let mk body =
    Printf.sprintf
      {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round">%s</svg>|}
      body

  let calendar =
    mk
      {|<rect x="3" y="4" width="18" height="18" rx="2"/><line x1="16" y1="2" x2="16" y2="6"/><line x1="8" y1="2" x2="8" y2="6"/><line x1="3" y1="10" x2="21" y2="10"/>|}

  let mail =
    mk
      {|<rect x="2" y="4" width="20" height="16" rx="2"/><path d="M22 7l-10 6L2 7"/>|}

  let mail_open =
    mk
      {|<path d="M21.2 8.4c.5.38.8.97.8 1.6v10a2 2 0 0 1-2 2H4a2 2 0 0 1-2-2V10a2 2 0 0 1 .8-1.6l8-6a2 2 0 0 1 2.4 0l8 6Z"/><path d="m22 10-8.97 5.7a1.94 1.94 0 0 1-2.06 0L2 10"/>|}

  let code_html =
    mk
      {|<polyline points="16 18 22 12 16 6"/><polyline points="8 6 2 12 8 18"/>|}

  let reply =
    mk
      {|<polyline points="9 17 4 12 9 7"/><path d="M20 18v-2a4 4 0 0 0-4-4H4"/>|}

  let send =
    mk
      {|<line x1="22" y1="2" x2="11" y2="13"/><polygon points="22 2 15 22 11 13 2 9 22 2"/>|}

  let paperclip =
    mk
      {|<path d="M21.44 11.05l-9.19 9.19a6 6 0 0 1-8.49-8.49l9.19-9.19a4 4 0 0 1 5.66 5.66l-9.2 9.19a2 2 0 0 1-2.83-2.83l8.49-8.48"/>|}

  let external_link =
    mk
      {|<path d="M18 13v6a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V8a2 2 0 0 1 2-2h6"/><polyline points="15 3 21 3 21 9"/><line x1="10" y1="14" x2="21" y2="3"/>|}

  let edit_compose =
    mk
      {|<path d="M11 4H4a2 2 0 0 0-2 2v14a2 2 0 0 0 2 2h14a2 2 0 0 0 2-2v-7"/><path d="M18.5 2.5a2.121 2.121 0 0 1 3 3L12 15l-4 1 1-4 9.5-9.5z"/>|}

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

  let check_square =
    mk
      {|<rect x="3" y="3" width="18" height="18" rx="3"/><polyline points="8 12.5 11 15.5 16.5 9"/>|}

  let archive =
    mk
      {|<rect x="2" y="4" width="20" height="5" rx="1"/><path d="M4 9v9a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V9"/><line x1="10" y1="13" x2="14" y2="13"/>|}

  let archive_restore =
    mk
      {|<rect x="2" y="4" width="20" height="5" rx="1"/><path d="M4 9v9a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V9"/><polyline points="9 15 12 12 15 15"/><line x1="12" y1="12" x2="12" y2="18"/>|}

  let snooze =
    mk
      {|<circle cx="12" cy="12" r="9"/><polyline points="12 7 12 12 15.5 14"/>|}

  let repeat =
    mk
      {|<polyline points="17 1 21 5 17 9"/><path d="M3 11V9a4 4 0 0 1 4-4h14"/><polyline points="7 23 3 19 7 15"/><path d="M21 13v2a4 4 0 0 1-4 4H3"/>|}

  let flame =
    mk
      {|<path d="M8.5 14.5A2.5 2.5 0 0 0 11 12c0-1.38-.5-2-1-3-1.072-2.143-.224-4.054 2-6 .5 2.5 2 4.9 4 6.5 2 1.6 3 3.5 3 5.5a7 7 0 1 1-14 0c0-1.153.433-2.294 1-3a2.5 2.5 0 0 0 2.5 2.5z"/>|}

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

let select_all_in_editable (el : #Dom_html.element Js.t) =
  try
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    let range = Js.Unsafe.meth_call doc "createRange" [||] in
    ignore (Js.Unsafe.meth_call range "selectNodeContents" [| Js.Unsafe.inject el |]);
    ignore (Js.Unsafe.meth_call sel "removeAllRanges" [||]);
    ignore (Js.Unsafe.meth_call sel "addRange" [| range |])
  with _ -> ()

let select_range_in_editable (el : #Dom_html.element Js.t) (start_off : int)
    (end_off : int) =
  try
    let lo = max 0 (min start_off end_off) in
    let hi = max 0 (max start_off end_off) in
    let resolve target =
      let rem = ref target in
      let found = ref None in
      let rec walk (node : Dom.node Js.t) =
        if Option.is_none !found then
          if node##.nodeType = Dom.TEXT then (
            let jstr =
              Js.Opt.case node##.nodeValue (fun () -> Js.string "") Fun.id
            in
            let len = jstr##.length in
            if !rem <= len then found := Some (node, !rem)
            else rem := !rem - len)
          else
            let children = node##.childNodes in
            for i = 0 to children##.length - 1 do
              if Option.is_none !found then
                match Js.Opt.to_option (children##item i) with
                | Some c -> walk c
                | None -> ()
            done
      in
      walk (el :> Dom.node Js.t);
      match !found with
      | Some p -> p
      | None -> ((el :> Dom.node Js.t), el##.childNodes##.length)
    in
    let sn, so = resolve lo in
    let en, eo = resolve hi in
    let range = Js.Unsafe.meth_call doc "createRange" [||] in
    ignore
      (Js.Unsafe.meth_call range "setStart"
         [| Js.Unsafe.inject sn; Js.Unsafe.inject so |]);
    ignore
      (Js.Unsafe.meth_call range "setEnd"
         [| Js.Unsafe.inject en; Js.Unsafe.inject eo |]);
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    ignore (Js.Unsafe.meth_call sel "removeAllRanges" [||]);
    ignore (Js.Unsafe.meth_call sel "addRange" [| range |])
  with _ -> ()

(* Measure the active browser selection as UTF-16 character offsets inside
   [container], skipping non-text UI widgets like .inline-pomo pills. *)
let get_selection_offsets_in (container : #Dom_html.element Js.t) :
    (int * int) option =
  try
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    let rc : int = Js.Unsafe.get sel (Js.string "rangeCount") in
    if rc <= 0 then None
    else
      let r = Js.Unsafe.meth_call sel "getRangeAt" [| Js.Unsafe.inject 0 |] in
      let sc : Dom.node Js.t = Js.Unsafe.get r (Js.string "startContainer") in
      let so : int = Js.Unsafe.get r (Js.string "startOffset") in
      let ec : Dom.node Js.t = Js.Unsafe.get r (Js.string "endContainer") in
      let eo : int = Js.Unsafe.get r (Js.string "endOffset") in
      let in_s : bool =
        Js.to_bool (Js.Unsafe.meth_call container "contains" [| Js.Unsafe.inject sc |])
      in
      let in_e : bool =
        Js.to_bool (Js.Unsafe.meth_call container "contains" [| Js.Unsafe.inject ec |])
      in
      if not (in_s || in_e) then None
      else
        let acc = ref 0 in
        let start_res = ref None in
        let end_res = ref None in
        let is_skipped_el (node : Dom.node Js.t) =
          match Js.Opt.to_option (Dom_html.CoerceTo.element node) with
          | None -> false
          | Some el ->
              let tag = String.uppercase_ascii (Js.to_string el##.tagName) in
              tag = "BUTTON"
              || Js.to_bool (el##.classList##contains (Js.string "inline-pomo"))
              || Js.to_bool (el##.classList##contains (Js.string "inline-img-wrap"))
        in
        let rec walk (node : Dom.node Js.t) =
          if node##.nodeType = Dom.TEXT then (
            let jstr =
              Js.Opt.case node##.nodeValue (fun () -> Js.string "") Fun.id
            in
            let len = jstr##.length in
            if node == sc && Option.is_none !start_res then
              start_res := Some (!acc + min len (max 0 so));
            if node == ec && Option.is_none !end_res then
              end_res := Some (!acc + min len (max 0 eo));
            acc := !acc + len)
          else if is_skipped_el node then (
            (* If selection endpoint landed inside/on a skipped pill, clamp to current offset *)
            let sc_in : bool =
              Js.to_bool (Js.Unsafe.meth_call node "contains" [| Js.Unsafe.inject sc |])
            in
            let ec_in : bool =
              Js.to_bool (Js.Unsafe.meth_call node "contains" [| Js.Unsafe.inject ec |])
            in
            if sc_in && Option.is_none !start_res then start_res := Some !acc;
            if ec_in && Option.is_none !end_res then end_res := Some !acc)
          else
            let children = node##.childNodes in
            let n = children##.length in
            for i = 0 to n - 1 do
              if node == sc && so = i && Option.is_none !start_res then
                start_res := Some !acc;
              if node == ec && eo = i && Option.is_none !end_res then
                end_res := Some !acc;
              match Js.Opt.to_option (children##item i) with
              | Some c -> walk c
              | None -> ()
            done;
            if node == sc && so >= n && Option.is_none !start_res then
              start_res := Some !acc;
            if node == ec && eo >= n && Option.is_none !end_res then
              end_res := Some !acc
        in
        walk (container :> Dom.node Js.t);
        let s = match !start_res with Some v -> v | None -> 0 in
        let e = match !end_res with Some v -> v | None -> !acc in
        if e > s then Some (s, e) else None
  with _ -> None

(* Find visual line rect of [el] closest vertically to [cy], and map (cx, cy)
   onto a DOM (node, offset) inside [el] for smooth right-margin click-drag! *)
let caret_point_in_editable (el : #Dom_html.element Js.t) (cx : float)
    (cy : float) : (Dom.node Js.t * int) option =
  try
    let rects = Js.Unsafe.meth_call el "getClientRects" [||] in
    let n : int = Js.Unsafe.get rects (Js.string "length") in
    let best_rect =
      if n <= 0 then Some el##getBoundingClientRect
      else
        let best = ref None in
        let best_dist = ref Float.infinity in
        for i = 0 to n - 1 do
          let r : Dom_html.clientRect Js.t =
            Js.Unsafe.meth_call rects "item" [| Js.Unsafe.inject i |]
          in
          let t = Js.to_float r##.top in
          let b = Js.to_float r##.bottom in
          let w = Js.to_float r##.right -. Js.to_float r##.left in
          if w > 0.0 || n = 1 then
            let dist =
              if cy >= t && cy <= b then 0.0
              else min (Float.abs (cy -. t)) (Float.abs (cy -. b))
            in
            if dist < !best_dist then (
              best_dist := dist;
              best := Some r)
        done;
        !best
    in
    match best_rect with
    | None -> None
    | Some lr ->
        let l = Js.to_float lr##.left in
        let r = Js.to_float lr##.right in
        let t = Js.to_float lr##.top in
        let b = Js.to_float lr##.bottom in
        let el_rect = el##getBoundingClientRect in
        let el_top = Js.to_float el_rect##.top in
        let el_bot = Js.to_float el_rect##.bottom in
        if cy < el_top -. 2.0 || (cx <= l +. 1.0 && cy <= t +. (b -. t) *. 1.5 && t <= el_top +. 4.0)
        then Some ((el :> Dom.node Js.t), 0)
        else if cy > el_bot +. 2.0 || (cx >= r -. 1.0 && b >= el_bot -. 4.0) then
          Some ((el :> Dom.node Js.t), el##.childNodes##.length)
        else
          let px = max (l +. 0.5) (min cx (r -. 0.5)) in
          let py = (t +. b) *. 0.5 in
          let crfp = Js.Unsafe.get doc (Js.string "caretRangeFromPoint") in
          if Js.Optdef.test crfp then
            let rng =
              Js.Unsafe.meth_call doc "caretRangeFromPoint"
                [| Js.Unsafe.inject px; Js.Unsafe.inject py |]
            in
            if Js.Opt.test rng then (
              let sc : Dom.node Js.t =
                Js.Unsafe.get rng (Js.string "startContainer")
              in
              let so : int = Js.Unsafe.get rng (Js.string "startOffset") in
              let inside : bool =
                Js.to_bool
                  (Js.Unsafe.meth_call el "contains" [| Js.Unsafe.inject sc |])
              in
              if inside then Some (sc, so) else None)
            else None
          else
            let cpfp = Js.Unsafe.get doc (Js.string "caretPositionFromPoint") in
            if Js.Optdef.test cpfp then
              let pos =
                Js.Unsafe.meth_call doc "caretPositionFromPoint"
                  [| Js.Unsafe.inject px; Js.Unsafe.inject py |]
              in
              if Js.Opt.test pos then (
                let onode : Dom.node Js.t =
                  Js.Unsafe.get pos (Js.string "offsetNode")
                in
                let ooff : int = Js.Unsafe.get pos (Js.string "offset") in
                let inside : bool =
                  Js.to_bool
                    (Js.Unsafe.meth_call el "contains"
                       [| Js.Unsafe.inject onode |])
                in
                if inside then Some (onode, ooff) else None)
              else None
            else None
  with _ -> None

let place_caret_near_point_editable (el : #Dom_html.element Js.t) (cx : float)
    (cy : float) =
  match caret_point_in_editable el cx cy with
  | Some (node, offset) -> (
      try
        let range = Js.Unsafe.meth_call doc "createRange" [||] in
        ignore
          (Js.Unsafe.meth_call range "setStart"
             [| Js.Unsafe.inject node; Js.Unsafe.inject offset |]);
        ignore
          (Js.Unsafe.meth_call range "collapse" [| Js.Unsafe.inject Js._true |]);
        let sel = Js.Unsafe.meth_call win "getSelection" [||] in
        ignore (Js.Unsafe.meth_call sel "removeAllRanges" [||]);
        ignore (Js.Unsafe.meth_call sel "addRange" [| range |])
      with _ -> place_caret_end_editable el)
  | None -> place_caret_end_editable el

let extend_selection_to_point (el : #Dom_html.element Js.t) (cx : float)
    (cy : float) =
  match caret_point_in_editable el cx cy with
  | Some (node, offset) -> (
      try
        let sel = Js.Unsafe.meth_call win "getSelection" [||] in
        let ext = Js.Unsafe.get sel (Js.string "extend") in
        if Js.Optdef.test ext then
          ignore
            (Js.Unsafe.meth_call sel "extend"
               [| Js.Unsafe.inject node; Js.Unsafe.inject offset |])
      with _ -> ())
  | None -> ()

(* True if clientX is to the right of the visual text content inside [container] *)
let is_point_past_text_end (container : #Dom_html.element Js.t) (cx : float)
    (cy : float) : bool =
  try
    let max_right = ref Float.neg_infinity in
    let rec walk (node : Dom.node Js.t) =
      if node##.nodeType = Dom.TEXT then (
        let jstr =
          Js.Opt.case node##.nodeValue (fun () -> Js.string "") Fun.id
        in
        if jstr##.length > 0 then (
          let r = Js.Unsafe.meth_call doc "createRange" [||] in
          ignore (Js.Unsafe.meth_call r "selectNodeContents" [| Js.Unsafe.inject node |]);
          let rects = Js.Unsafe.meth_call r "getClientRects" [||] in
          let n : int = Js.Unsafe.get rects (Js.string "length") in
          for i = 0 to n - 1 do
            let lr : Dom_html.clientRect Js.t =
              Js.Unsafe.meth_call rects "item" [| Js.Unsafe.inject i |]
            in
            let t = Js.to_float lr##.top in
            let b = Js.to_float lr##.bottom in
            let right = Js.to_float lr##.right in
            if (cy >= t -. 4.0 && cy <= b +. 4.0) || n = 1 then
              if right > !max_right then max_right := right
          done))
      else
        match Js.Opt.to_option (Dom_html.CoerceTo.element node) with
        | Some el
          when Js.to_bool (el##.classList##contains (Js.string "inline-pomo"))
               || Js.to_bool (el##.classList##contains (Js.string "inline-img-wrap")) ->
            ()
        | _ ->
            let children = node##.childNodes in
            for i = 0 to children##.length - 1 do
              match Js.Opt.to_option (children##item i) with
              | Some c -> walk c
              | None -> ()
            done
    in
    walk (container :> Dom.node Js.t);
    !max_right > Float.neg_infinity && cx >= !max_right -. 2.0
  with _ -> false

(* Returns (caret_offset, sel_len, total_len, at_first_line, at_last_line).
   Fast path: skips getBoundingClientRect() forced layout reflow whenever the
   caret is already at boundary (0 or end) or inside a short single-line block! *)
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
      let collapsed : bool =
        Js.to_bool (Js.Unsafe.get r (Js.string "collapsed"))
      in
      let sel_len =
        if collapsed then 0
        else
          let sel_str : Js.js_string Js.t =
            Js.Unsafe.meth_call r "toString" [||]
          in
          String.length (Js.to_string sel_str)
      in
      let pre = Js.Unsafe.meth_call doc "createRange" [||] in
      ignore (Js.Unsafe.meth_call pre "selectNodeContents" [| Js.Unsafe.inject el |]);
      let sc = Js.Unsafe.get r (Js.string "startContainer") in
      let so = Js.Unsafe.get r (Js.string "startOffset") in
      ignore (Js.Unsafe.meth_call pre "setEnd" [| sc; so |]);
      let pre_str : Js.js_string Js.t = Js.Unsafe.meth_call pre "toString" [||] in
      let caret_offset = String.length (Js.to_string pre_str) in
      (* Fast-path short single-line text without calling getBoundingClientRect()! *)
      let definitely_single_line =
        total_len <= 42 && not (String.contains total_str '\n')
      in
      let at_first, at_last =
        if definitely_single_line then (true, true)
        else if caret_offset = 0 && caret_offset + sel_len >= total_len then
          (true, true)
        else
          let el_rect = el##getBoundingClientRect in
          let el_top = Js.to_float el_rect##.top in
          let el_bot = Js.to_float el_rect##.bottom in
          if el_bot -. el_top < 26.0 then (true, true)
          else
            let r_rect : Dom_html.clientRect Js.t =
              Js.Unsafe.meth_call r "getBoundingClientRect" [||]
            in
            let r_h = Js.to_float r_rect##.bottom -. Js.to_float r_rect##.top in
            if r_h <= 0.5 then
              (caret_offset = 0, caret_offset + sel_len >= total_len)
            else
              (Js.to_float r_rect##.top <= el_top +. 8.0,
               Js.to_float r_rect##.bottom >= el_bot -. 8.0)
      in
      (caret_offset, sel_len, total_len, at_first, at_last)
  with _ -> (0, 0, 0, true, true)

(* Move or extend selection to start/end of visual line inside a contenteditable
   block without letting macOS browsers scroll the outer scroll container. *)
let move_editable_home_end (el : #Dom_html.element Js.t) ~(to_end : bool)
    ~(extend : bool) =
  try
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    let has_modify =
      Js.Optdef.test (Js.Unsafe.get sel (Js.string "modify"))
    in
    if has_modify then (
      let alter = if extend then "extend" else "move" in
      let dir = if to_end then "forward" else "backward" in
      ignore
        (Js.Unsafe.meth_call sel "modify"
           [|
             Js.Unsafe.inject (Js.string alter);
             Js.Unsafe.inject (Js.string dir);
             Js.Unsafe.inject (Js.string "lineboundary");
           |]);
      (* Safety guard: ensure focusNode stayed inside [el] *)
      let fn = Js.Unsafe.get sel (Js.string "focusNode") in
      let inside =
        Js.Opt.test fn
        && Js.to_bool
             (Js.Unsafe.meth_call el "contains" [| Js.Unsafe.inject fn |])
      in
      if not inside then
        if to_end then place_caret_end_editable el
        else place_caret_in_editable el 0)
    else if to_end then place_caret_end_editable el
    else place_caret_in_editable el 0
  with _ ->
    if to_end then place_caret_end_editable el
    else place_caret_in_editable el 0

(* Move or extend selection to start/end of logical line inside a <textarea>
   without letting macOS scroll the outer container. *)
let move_textarea_home_end (ta : Dom_html.textAreaElement Js.t) ~(to_end : bool)
    ~(extend : bool) =
  try
    let s = Js.to_string ta##.value in
    let len = String.length s in
    let sel_start : int = Js.Unsafe.get ta (Js.string "selectionStart") in
    let sel_end : int = Js.Unsafe.get ta (Js.string "selectionEnd") in
    let dir_str =
      try Js.to_string (Js.Unsafe.get ta (Js.string "selectionDirection"))
      with _ -> "forward"
    in
    let anchor, focus =
      if dir_str = "backward" then (sel_end, sel_start) else (sel_start, sel_end)
    in
    let line_start pos =
      let rec find i =
        if i <= 0 then 0
        else if s.[i - 1] = '\n' then i
        else find (i - 1)
      in
      find (min pos len)
    in
    let line_end pos =
      let rec find i =
        if i >= len then len
        else if s.[i] = '\n' then i
        else find (i + 1)
      in
      find (min pos len)
    in
    let target = if to_end then line_end focus else line_start focus in
    if extend then
      let lo, hi, next_dir =
        if target < anchor then (target, anchor, "backward")
        else (anchor, target, "forward")
      in
      ignore
        (Js.Unsafe.meth_call ta "setSelectionRange"
           [|
             Js.Unsafe.inject lo;
             Js.Unsafe.inject hi;
             Js.Unsafe.inject (Js.string next_dir);
           |])
    else set_caret ta target
  with _ -> ()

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

(* Toggle Roam-style <mark class="inline-hl" data-md="hl"> on current WYSIWYG selection *)
let toggle_selection_highlight (el : #Dom_html.element Js.t) : bool =
  try
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    let range_count : int = Js.Unsafe.get sel (Js.string "rangeCount") in
    if range_count <= 0 then false
    else
      let r = Js.Unsafe.meth_call sel "getRangeAt" [| Js.Unsafe.inject 0 |] in
      let sc : Dom.node Js.t = Js.Unsafe.get r (Js.string "startContainer") in
      let inside : bool =
        Js.to_bool (Js.Unsafe.meth_call el "contains" [| Js.Unsafe.inject sc |])
      in
      if not inside then false
      else
        (* Walk up from startContainer to see if already inside a <mark> within [el] *)
        let rec find_mark (n : Dom.node Js.t) =
          if n == (el :> Dom.node Js.t) then None
          else
            match Js.Opt.to_option (Dom_html.CoerceTo.element n) with
            | Some e
              when String.uppercase_ascii (Js.to_string e##.tagName) = "MARK" ->
                Some e
            | _ -> (
                match Js.Opt.to_option n##.parentNode with
                | Some p -> find_mark p
                | None -> None)
        in
        match find_mark sc with
        | Some mark_el -> (
            (* Unwrap existing <mark> *)
            match Js.Opt.to_option mark_el##.parentNode with
            | None -> false
            | Some parent ->
                let first_moved = ref None in
                let last_moved = ref None in
                while Js.Opt.test mark_el##.firstChild do
                  match Js.Opt.to_option mark_el##.firstChild with
                  | Some ch ->
                      if Option.is_none !first_moved then first_moved := Some ch;
                      last_moved := Some ch;
                      ignore (parent##insertBefore ch (Js.some (mark_el :> Dom.node Js.t)))
                  | None -> ()
                done;
                ignore (parent##removeChild (mark_el :> Dom.node Js.t));
                (match (!first_moved, !last_moved) with
                | Some f, Some l ->
                    let nr = Js.Unsafe.meth_call doc "createRange" [||] in
                    ignore (Js.Unsafe.meth_call nr "setStartBefore" [| Js.Unsafe.inject f |]);
                    ignore (Js.Unsafe.meth_call nr "setEndAfter" [| Js.Unsafe.inject l |]);
                    ignore (Js.Unsafe.meth_call sel "removeAllRanges" [||]);
                    ignore (Js.Unsafe.meth_call sel "addRange" [| nr |])
                | _ -> ());
                true)
        | None ->
            let collapsed : bool =
              Js.to_bool (Js.Unsafe.get r (Js.string "collapsed"))
            in
            if collapsed then false
            else (
              let frag : Dom.node Js.t =
                Js.Unsafe.meth_call r "extractContents" [||]
              in
              let mark_el = doc##createElement (Js.string "mark") in
              set_classes mark_el "inline-hl";
              set_attr mark_el "data-md" "hl";
              ignore (mark_el##appendChild frag);
              ignore
                (Js.Unsafe.meth_call r "insertNode" [| Js.Unsafe.inject mark_el |]);
              let nr = Js.Unsafe.meth_call doc "createRange" [||] in
              ignore
                (Js.Unsafe.meth_call nr "selectNodeContents"
                   [| Js.Unsafe.inject mark_el |]);
              ignore (Js.Unsafe.meth_call sel "removeAllRanges" [||]);
              ignore (Js.Unsafe.meth_call sel "addRange" [| nr |]);
              true)
  with _ -> false

(* Clean up broken inline spans in WYSIWYG contenteditable (e.g. backspacing over
   a #tag, deleting its '#', typing space after a tag, or Blink's synthetic
   <span style="..."> / <font> elements left behind after deleting styled text). *)
let normalize_wysiwyg_inline_spans (ed : #Dom_html.element Js.t) =
  try
    let child_els : int = Js.Unsafe.get ed (Js.string "childElementCount") in
    if child_els = 0 then ()
    else
    let ed_node = (ed :> Dom.node Js.t) in
    let unwrap_el (el : Dom_html.element Js.t) =
      match Js.Opt.to_option el##.parentNode with
      | None -> ()
      | Some parent ->
          while Js.Opt.test el##.firstChild do
            match Js.Opt.to_option el##.firstChild with
            | Some ch ->
                ignore (parent##insertBefore ch (Js.some (el :> Dom.node Js.t)))
            | None -> ()
          done;
          ignore (parent##removeChild (el :> Dom.node Js.t))
    in
    let find_space_pos (s : string) =
      let len = String.length s in
      let rec loop i =
        if i >= len then None
        else
          let c = s.[i] in
          if c = ' ' || c = '\t' then Some i
          else if
            i + 1 < len
            && Char.code c = 0xC2
            && Char.code s.[i + 1] = 0xA0
          then Some i
          else loop (i + 1)
      in
      loop 0
    in
    let actions : (unit -> unit) list ref = ref [] in
    let rec scan (parent : Dom.node Js.t) =
      let children = parent##.childNodes in
      let n = children##.length in
      for i = 0 to n - 1 do
        match Js.Opt.to_option (children##item i) with
        | None -> ()
        | Some ch ->
            if ch##.nodeType = Dom.ELEMENT then
              match Js.Opt.to_option (Dom_html.CoerceTo.element ch) with
              | None -> ()
              | Some el -> (
                  let tag = String.uppercase_ascii (Js.to_string el##.tagName) in
                  let md =
                    Js.Opt.case
                      (el##getAttribute (Js.string "data-md"))
                      (fun () -> "")
                      Js.to_string
                  in
                  let txt =
                    Js.Opt.case el##.textContent (fun () -> "") Js.to_string
                  in
                  if md = "tag" then (
                    let is_multi =
                      Js.Opt.test (el##getAttribute (Js.string "data-multi"))
                    in
                    let len = String.length txt in
                    if len = 0 || txt = "#" || txt.[0] <> '#' then
                      actions := (fun () -> unwrap_el el) :: !actions
                    else if not is_multi then
                      match find_space_pos txt with
                      | Some sp when sp >= 2 ->
                          actions :=
                            (fun () ->
                              let tag_part = String.sub txt 0 sp in
                              let rest_part =
                                String.sub txt sp (len - sp)
                              in
                              el##.textContent := Js.some (Js.string tag_part);
                              match Js.Opt.to_option el##.parentNode with
                              | Some p ->
                                  let tn =
                                    doc##createTextNode (Js.string rest_part)
                                  in
                                  ignore
                                    (p##insertBefore (tn :> Dom.node Js.t)
                                       el##.nextSibling)
                              | None -> ())
                            :: !actions
                      | Some _ ->
                          actions := (fun () -> unwrap_el el) :: !actions
                      | None -> ())
                  else if md <> "" && md <> "ref" && md <> "img" then (
                    if txt = "" then
                      actions := (fun () -> unwrap_el el) :: !actions
                    else scan ch)
                  else if (tag = "SPAN" || tag = "FONT") && md = "" then (
                    (* Unwrap Blink synthetic <span style="..."> / <font> clones *)
                    actions := (fun () -> unwrap_el el) :: !actions;
                    scan ch)
                  else scan ch)
      done
    in
    scan ed_node;
    if !actions <> [] then (
      let caret_off, sel_len, _, _, _ = get_editable_caret_info ed in
      List.iter (fun f -> f ()) !actions;
      ignore (Js.Unsafe.meth_call ed_node "normalize" [||]);
      if sel_len = 0 then place_caret_in_editable ed caret_off)
  with _ -> ()

type pasted_part =
  | Paste_text of string
  | Paste_link of { label : string; url : string }

let is_http_or_mailto_url (s : string) =
  let t = String.trim s in
  let len = String.length t in
  if len < 7 then false
  else
    let low = String.lowercase_ascii t in
    let ok_scheme =
      (len > 8 && String.sub low 0 8 = "https://")
      || (len > 7 && String.sub low 0 7 = "http://")
      || (len > 7 && String.sub low 0 7 = "mailto:")
    in
    ok_scheme
    && not
         (String.exists
            (fun c -> c = ' ' || c = '\t' || c = '\n' || c = '\r')
            t)

let sanitize_url_for_md (s : string) =
  let t = String.trim s in
  let buf = Buffer.create (String.length t) in
  String.iter
    (function
      | '(' -> Buffer.add_string buf "%28"
      | ')' -> Buffer.add_string buf "%29"
      | ' ' -> Buffer.add_string buf "%20"
      | c -> Buffer.add_char buf c)
    t;
  Buffer.contents buf

let collapse_html_ws (s : string) =
  let len = String.length s in
  let buf = Buffer.create len in
  let prev_ws = ref false in
  let rec loop i =
    if i >= len then ()
    else
      let c = s.[i] in
      let is_nbsp =
        i + 1 < len && Char.code c = 0xC2 && Char.code s.[i + 1] = 0xA0
      in
      if is_nbsp || c = ' ' || c = '\t' || c = '\n' || c = '\r' then (
        if not !prev_ws then Buffer.add_char buf ' ';
        prev_ws := true;
        loop (if is_nbsp then i + 2 else i + 1))
      else (
        Buffer.add_char buf c;
        prev_ws := false;
        loop (i + 1))
  in
  loop 0;
  Buffer.contents buf

let sanitize_label_for_md (s : string) =
  let collapsed = String.trim (collapse_html_ws s) in
  let len = String.length collapsed in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len then ()
    else if i + 1 < len && collapsed.[i] = ']' && collapsed.[i + 1] = '(' then (
      Buffer.add_string buf "] (";
      loop (i + 2))
    else (
      Buffer.add_char buf collapsed.[i];
      loop (i + 1))
  in
  loop 0;
  Buffer.contents buf

let html_has_anchor_tag (html : string) =
  let len = String.length html in
  let rec loop i =
    if i + 2 >= len then false
    else if
      html.[i] = '<'
      && (html.[i + 1] = 'a' || html.[i + 1] = 'A')
      && (html.[i + 2] = ' ' || html.[i + 2] = '\t' || html.[i + 2] = '\n'
         || html.[i + 2] = '\r' || html.[i + 2] = '>')
    then true
    else loop (i + 1)
  in
  loop 0

let split_outer_spaces (s : string) =
  let len = String.length s in
  let i = ref 0 in
  while !i < len && (s.[!i] = ' ' || s.[!i] = '\t') do
    incr i
  done;
  let j = ref len in
  while !j > !i && (s.[!j - 1] = ' ' || s.[!j - 1] = '\t') do
    decr j
  done;
  (String.sub s 0 !i, String.sub s !i (!j - !i), String.sub s !j (len - !j))

(* Extract rich link parts from clipboardData:
   1. Pasting a bare URL onto selected text turns selection into [selected](url).
   2. Pasting browser HTML containing <a href="http(s)://...">Title</a> preserves
      both link text and URL (including multi-link fragments & Chrome omnibox links).
   Returns None when clipboard has no rich links (caller falls back to plain text). *)
let extract_pasted_parts (cd : Js.Unsafe.any) ~(selected_text : string) :
    pasted_part list option =
  try
    let get_mime m =
      try
        let v : Js.js_string Js.t =
          Js.Unsafe.meth_call cd "getData" [| Js.Unsafe.inject (Js.string m) |]
        in
        Js.to_string v
      with _ -> ""
    in
    let plain = get_mime "text/plain" in
    let plain_t = String.trim plain in
    let lead_sp, sel_core, trail_sp = split_outer_spaces selected_text in
    if
      sel_core <> "" && is_http_or_mailto_url plain_t
      && not (is_http_or_mailto_url sel_core)
    then
      let lbl = sanitize_label_for_md sel_core in
      if lbl = "" then None
      else
        let parts =
          (if lead_sp <> "" then [ Paste_text lead_sp ] else [])
          @ [ Paste_link { label = lbl; url = sanitize_url_for_md plain_t } ]
          @ if trail_sp <> "" then [ Paste_text trail_sp ] else []
        in
        Some parts
    else
      let html = get_mime "text/html" in
      if html = "" || not (html_has_anchor_tag html) then None
      else
        let parser_ctor = Js.Unsafe.get Js.Unsafe.global (Js.string "DOMParser") in
        if not (Js.Optdef.test parser_ctor) then None
        else
          let parser = Js.Unsafe.new_obj parser_ctor [||] in
          let parsed_doc =
            Js.Unsafe.meth_call parser "parseFromString"
              [|
                Js.Unsafe.inject (Js.string html);
                Js.Unsafe.inject (Js.string "text/html");
              |]
          in
          let body_opt : Dom.node Js.t option =
            Js.Opt.to_option (Js.Unsafe.get parsed_doc (Js.string "body"))
          in
          match body_opt with
          | None -> None
          | Some body ->
              let acc : pasted_part list ref = ref [] in
              let found_link = ref false in
              let push_text s =
                if s <> "" then
                  match !acc with
                  | Paste_text prev :: rest -> acc := Paste_text (prev ^ s) :: rest
                  | _ -> acc := Paste_text s :: !acc
              in
              let ends_with_newline () =
                match !acc with
                | Paste_text s :: _ when String.length s > 0 ->
                    s.[String.length s - 1] = '\n'
                | _ -> false
              in
              let rec walk (node : Dom.node Js.t) =
                let ntype = node##.nodeType in
                if ntype = Dom.TEXT then
                  let raw =
                    Js.Opt.case node##.nodeValue (fun () -> "") Js.to_string
                  in
                  let collapsed = collapse_html_ws raw in
                  if collapsed = " " then (
                    (* Avoid duplicating spaces or adding space right after newline *)
                    match !acc with
                    | [] -> ()
                    | Paste_text s :: _
                      when String.length s > 0
                           && (s.[String.length s - 1] = ' '
                              || s.[String.length s - 1] = '\n') ->
                        ()
                    | _ -> push_text " ")
                  else push_text collapsed
                else if ntype = Dom.ELEMENT then
                  match Js.Opt.to_option (Dom_html.CoerceTo.element node) with
                  | None -> walk_children node
                  | Some el -> (
                      let tag =
                        String.uppercase_ascii (Js.to_string el##.tagName)
                      in
                      match tag with
                      | "SCRIPT" | "STYLE" | "META" | "LINK" | "TITLE" | "HEAD"
                      | "NOSCRIPT" | "TEMPLATE" ->
                          ()
                      | "BR" -> push_text "\n"
                      | "A" ->
                          let href =
                            let h =
                              Js.Opt.case
                                (el##getAttribute (Js.string "href"))
                                (fun () -> "")
                                Js.to_string
                            in
                            if h <> "" then h
                            else
                              Js.Opt.case
                                (el##getAttribute (Js.string "data-url"))
                                (fun () -> "")
                                Js.to_string
                          in
                          let raw_lbl =
                            Js.Opt.case el##.textContent (fun () -> "") Js.to_string
                          in
                          let lbl = sanitize_label_for_md raw_lbl in
                          if is_http_or_mailto_url href && lbl <> "" then (
                            found_link := true;
                            acc :=
                              Paste_link
                                { label = lbl; url = sanitize_url_for_md href }
                              :: !acc)
                          else walk_children node
                      | "P" | "DIV" | "LI" | "H1" | "H2" | "H3" | "H4" | "H5"
                      | "H6" | "TR" | "BLOCKQUOTE" ->
                          if !acc <> [] && not (ends_with_newline ()) then
                            push_text "\n";
                          walk_children node
                      | _ -> walk_children node)
              and walk_children (parent : Dom.node Js.t) =
                let children = parent##.childNodes in
                for i = 0 to children##.length - 1 do
                  match Js.Opt.to_option (children##item i) with
                  | Some ch -> walk ch
                  | None -> ()
                done
              in
              walk_children body;
              if not !found_link then None
              else
                let rec trim_leading = function
                  | Paste_text s :: rest ->
                      let len = String.length s in
                      let i = ref 0 in
                      while
                        !i < len
                        && (s.[!i] = ' ' || s.[!i] = '\n' || s.[!i] = '\t')
                      do
                        incr i
                      done;
                      if !i >= len then trim_leading rest
                      else Paste_text (String.sub s !i (len - !i)) :: rest
                  | xs -> xs
                in
                let rec trim_trailing_rev = function
                  | Paste_text s :: rest ->
                      let len = String.length s in
                      let j = ref len in
                      while
                        !j > 0
                        && (s.[!j - 1] = ' ' || s.[!j - 1] = '\n'
                           || s.[!j - 1] = '\t')
                      do
                        decr j
                      done;
                      if !j <= 0 then trim_trailing_rev rest
                      else Paste_text (String.sub s 0 !j) :: rest
                  | xs -> xs
                in
                let cleaned =
                  !acc |> trim_trailing_rev |> List.rev |> trim_leading
                in
                if cleaned = [] then None else Some cleaned
  with _ -> None

let pasted_parts_to_markdown (parts : pasted_part list) : string =
  let buf = Buffer.create 64 in
  List.iter
    (function
      | Paste_text s -> Buffer.add_string buf s
      | Paste_link { label; url } ->
          if label = url then Buffer.add_string buf url
          else Buffer.add_string buf (Printf.sprintf "[%s](%s)" label url))
    parts;
  Buffer.contents buf

let insert_pasted_parts_in_editable (ed : #Dom_html.element Js.t)
    (parts : pasted_part list) : bool =
  try
    let sel = Js.Unsafe.meth_call win "getSelection" [||] in
    let range_count : int = Js.Unsafe.get sel (Js.string "rangeCount") in
    let r =
      if range_count > 0 then
        Js.Unsafe.meth_call sel "getRangeAt" [| Js.Unsafe.inject 0 |]
      else (
        let nr = Js.Unsafe.meth_call doc "createRange" [||] in
        ignore (Js.Unsafe.meth_call nr "selectNodeContents" [| Js.Unsafe.inject ed |]);
        ignore (Js.Unsafe.meth_call nr "collapse" [| Js.Unsafe.inject Js._false |]);
        nr)
    in
    let sc : Dom.node Js.t = Js.Unsafe.get r (Js.string "startContainer") in
    let inside =
      Js.to_bool (Js.Unsafe.meth_call ed "contains" [| Js.Unsafe.inject sc |])
    in
    if not inside then false
    else (
      ignore (Js.Unsafe.meth_call r "deleteContents" [||]);
      (* Avoid nesting <a> inside an existing <a data-md="ext"> *)
      let rec find_ext_anchor (n : Dom.node Js.t) =
        if n == (ed :> Dom.node Js.t) then None
        else
          match Js.Opt.to_option (Dom_html.CoerceTo.element n) with
          | Some el
            when Js.Opt.case
                   (el##getAttribute (Js.string "data-md"))
                   (fun () -> "")
                   Js.to_string
                 = "ext" ->
              Some el
          | _ -> (
              match Js.Opt.to_option n##.parentNode with
              | Some p -> find_ext_anchor p
              | None -> None)
      in
      let sc_after : Dom.node Js.t =
        Js.Unsafe.get r (Js.string "startContainer")
      in
      (match find_ext_anchor sc_after with
      | Some existing_a ->
          ignore
            (Js.Unsafe.meth_call r "setStartAfter"
               [| Js.Unsafe.inject existing_a |]);
          ignore (Js.Unsafe.meth_call r "collapse" [| Js.Unsafe.inject Js._true |])
      | None -> ());
      let frag = Js.Unsafe.meth_call doc "createDocumentFragment" [||] in
      let last_node : Dom.node Js.t option ref = ref None in
      List.iter
        (function
          | Paste_text s ->
              let tn = (doc##createTextNode (Js.string s) :> Dom.node Js.t) in
              ignore (Js.Unsafe.meth_call frag "appendChild" [| Js.Unsafe.inject tn |]);
              last_node := Some tn
          | Paste_link { label; url } ->
              let a = Dom_html.createA doc in
              set_classes a "ext-link";
              set_attr a "data-md" "ext";
              set_attr a "data-url" url;
              a##.textContent := Js.some (Js.string label);
              let an = (a :> Dom.node Js.t) in
              ignore (Js.Unsafe.meth_call frag "appendChild" [| Js.Unsafe.inject an |]);
              last_node := Some an)
        parts;
      ignore (Js.Unsafe.meth_call r "insertNode" [| frag |]);
      (match !last_node with
      | Some ln ->
          let nr = Js.Unsafe.meth_call doc "createRange" [||] in
          ignore (Js.Unsafe.meth_call nr "setStartAfter" [| Js.Unsafe.inject ln |]);
          ignore (Js.Unsafe.meth_call nr "collapse" [| Js.Unsafe.inject Js._true |]);
          ignore (Js.Unsafe.meth_call sel "removeAllRanges" [||]);
          ignore (Js.Unsafe.meth_call sel "addRange" [| nr |])
      | None -> ());
      true)
  with _ -> false

(* Check whether a clipboard paste event carries an image file (screenshot,
   "Copy Image", Finder image copy, or mobile image paste) rather than a
   rich-text/spreadsheet copy that happens to attach a preview bitmap. *)
let extract_clipboard_image (cd : Js.Unsafe.any) : (Js.Unsafe.any * string) option =
  try
    let plain =
      try
        let v : Js.js_string Js.t =
          Js.Unsafe.meth_call cd "getData"
            [| Js.Unsafe.inject (Js.string "text/plain") |]
        in
        String.trim (Js.to_string v)
      with _ -> ""
    in
    let looks_like_image_filename s =
      if s = "" then true
      else if String.contains s '\n' then false
      else
        let low = String.lowercase_ascii s in
        let ends suf =
          let l = String.length low in
          let sl = String.length suf in
          l > sl && String.sub low (l - sl) sl = suf
        in
        ends ".png" || ends ".jpg" || ends ".jpeg" || ends ".webp"
        || ends ".gif" || ends ".avif" || ends ".heic" || ends ".bmp"
    in
    if not (looks_like_image_filename plain) then None
    else
      let is_image_mime m =
        let low = String.lowercase_ascii (String.trim m) in
        String.length low >= 6 && String.sub low 0 6 = "image/"
        && low <> "image/svg+xml"
      in
      let alt_of_file file =
        let name =
          try Js.to_string (Js.Unsafe.get file (Js.string "name")) with _ -> ""
        in
        let base =
          if name <> "" && String.lowercase_ascii name <> "image.png" then name
          else if plain <> "" then plain
          else "image"
        in
        let clean = sanitize_label_for_md base in
        if clean = "" then "image" else clean
      in
      let found = ref None in
      let items = Js.Unsafe.get cd (Js.string "items") in
      if Js.Optdef.test items && Js.Opt.test items then (
        let n : int = Js.Unsafe.get items (Js.string "length") in
        for i = 0 to n - 1 do
          if Option.is_none !found then
            let it = Js.Unsafe.get items i in
            let kind =
              try Js.to_string (Js.Unsafe.get it (Js.string "kind")) with _ -> ""
            in
            let mime =
              try Js.to_string (Js.Unsafe.get it (Js.string "type")) with _ -> ""
            in
            if kind = "file" && is_image_mime mime then
              let f = Js.Unsafe.meth_call it "getAsFile" [||] in
              if Js.Opt.test f && Js.Optdef.test f then
                found := Some (f, alt_of_file f)
        done);
      (if Option.is_none !found then
         let files = Js.Unsafe.get cd (Js.string "files") in
         if Js.Optdef.test files && Js.Opt.test files then
           let n : int = Js.Unsafe.get files (Js.string "length") in
           for i = 0 to n - 1 do
             if Option.is_none !found then
               let f = Js.Unsafe.get files i in
               let mime =
                 try Js.to_string (Js.Unsafe.get f (Js.string "type")) with _ -> ""
               in
               if is_image_mime mime then found := Some (f, alt_of_file f)
           done);
      !found
  with _ -> None

let make_wysiwyg_image_node ~url ~alt : Dom_html.element Js.t =
  let wrap = span ~cls:"inline-img-wrap is-editing-img" () in
  set_attr wrap "data-md" "img";
  set_attr wrap "data-url" url;
  set_attr wrap "data-alt" alt;
  set_attr wrap "contenteditable" "false";
  let img = Dom_html.createImg doc in
  set_classes img "inline-img";
  img##.src := Js.string url;
  img##.alt := Js.string alt;
  let rm =
    btn ~cls:"inline-img-remove" ~title:"Remove image" ~txt:"×" ()
  in
  rm##.onmousedown :=
    Dom_html.handler (fun ev ->
        Dom.preventDefault ev;
        Dom_html.stopPropagation ev;
        Js._false);
  rm##.onclick :=
    Dom_html.handler (fun ev ->
        Dom.preventDefault ev;
        Dom_html.stopPropagation ev;
        (match Js.Opt.to_option wrap##.parentNode with
        | Some parent ->
            ignore (parent##removeChild (wrap :> Dom.node Js.t));
            (try
               let ev_ctor = Js.Unsafe.get Js.Unsafe.global (Js.string "Event") in
               let inp_ev =
                 Js.Unsafe.new_obj ev_ctor
                   [|
                     Js.Unsafe.inject (Js.string "input");
                     Js.Unsafe.inject
                       (Js.Unsafe.obj [| ("bubbles", Js.Unsafe.inject Js._true) |]);
                   |]
               in
               ignore (Js.Unsafe.meth_call parent "dispatchEvent" [| inp_ev |])
             with _ -> ())
        | None -> ());
        Js._false);
  append wrap img;
  append wrap rm;
  (wrap :> Dom_html.element Js.t)

let insert_image_in_editable (ed : #Dom_html.element Js.t) ~url ~alt : bool =
  try
    if not (Js.to_bool (Js.Unsafe.get ed (Js.string "isConnected"))) then false
    else
      let sel = Js.Unsafe.meth_call win "getSelection" [||] in
      let range_count : int = Js.Unsafe.get sel (Js.string "rangeCount") in
      let r =
        if range_count > 0 then (
          let cur = Js.Unsafe.meth_call sel "getRangeAt" [| Js.Unsafe.inject 0 |] in
          let sc : Dom.node Js.t = Js.Unsafe.get cur (Js.string "startContainer") in
          if Js.to_bool (Js.Unsafe.meth_call ed "contains" [| Js.Unsafe.inject sc |])
          then cur
          else (
            let nr = Js.Unsafe.meth_call doc "createRange" [||] in
            ignore (Js.Unsafe.meth_call nr "selectNodeContents" [| Js.Unsafe.inject ed |]);
            ignore (Js.Unsafe.meth_call nr "collapse" [| Js.Unsafe.inject Js._false |]);
            nr))
        else (
          let nr = Js.Unsafe.meth_call doc "createRange" [||] in
          ignore (Js.Unsafe.meth_call nr "selectNodeContents" [| Js.Unsafe.inject ed |]);
          ignore (Js.Unsafe.meth_call nr "collapse" [| Js.Unsafe.inject Js._false |]);
          nr)
      in
      ignore (Js.Unsafe.meth_call r "deleteContents" [||]);
      let rec find_ext_anchor (n : Dom.node Js.t) =
        if n == (ed :> Dom.node Js.t) then None
        else
          match Js.Opt.to_option (Dom_html.CoerceTo.element n) with
          | Some el
            when Js.Opt.case
                   (el##getAttribute (Js.string "data-md"))
                   (fun () -> "")
                   Js.to_string
                 = "ext" ->
              Some el
          | _ -> (
              match Js.Opt.to_option n##.parentNode with
              | Some p -> find_ext_anchor p
              | None -> None)
      in
      let sc_after : Dom.node Js.t = Js.Unsafe.get r (Js.string "startContainer") in
      (match find_ext_anchor sc_after with
      | Some existing_a ->
          ignore
            (Js.Unsafe.meth_call r "setStartAfter" [| Js.Unsafe.inject existing_a |]);
          ignore (Js.Unsafe.meth_call r "collapse" [| Js.Unsafe.inject Js._true |])
      | None -> ());
      let node = (make_wysiwyg_image_node ~url ~alt :> Dom.node Js.t) in
      ignore (Js.Unsafe.meth_call r "insertNode" [| Js.Unsafe.inject node |]);
      let nr = Js.Unsafe.meth_call doc "createRange" [||] in
      ignore (Js.Unsafe.meth_call nr "setStartAfter" [| Js.Unsafe.inject node |]);
      ignore (Js.Unsafe.meth_call nr "collapse" [| Js.Unsafe.inject Js._true |]);
      ignore (Js.Unsafe.meth_call sel "removeAllRanges" [||]);
      ignore (Js.Unsafe.meth_call sel "addRange" [| nr |]);
      true
  with _ -> false
