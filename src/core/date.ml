(* Calendar date utilities (pure OCaml, zero external dependencies). *)

type t = {
  year : int;
  month : int; (* 1..12 *)
  day : int;   (* 1..31 *)
}

let is_leap_year y =
  (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0

let days_in_month ~year ~month =
  match month with
  | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
  | 4 | 6 | 9 | 11 -> 30
  | 2 -> if is_leap_year year then 29 else 28
  | _ -> 30

let make ~year ~month ~day =
  let month = max 1 (min 12 month) in
  let max_d = days_in_month ~year ~month in
  let day = max 1 (min max_d day) in
  { year; month; day }

let to_iso { year; month; day } =
  Printf.sprintf "%04d-%02d-%02d" year month day

let of_iso s =
  if String.length s <> 10 || s.[4] <> '-' || s.[7] <> '-' then None
  else
    try
      let year = int_of_string (String.sub s 0 4) in
      let month = int_of_string (String.sub s 5 2) in
      let day = int_of_string (String.sub s 8 2) in
      if month >= 1 && month <= 12 && day >= 1 && day <= days_in_month ~year ~month
      then Some { year; month; day }
      else None
    with Failure _ -> None

let compare a b =
  match Int.compare a.year b.year with
  | 0 -> (
      match Int.compare a.month b.month with
      | 0 -> Int.compare a.day b.day
      | c -> c)
  | c -> c

let equal a b = compare a b = 0

(* Sakamoto's algorithm: 0 = Sunday, 1 = Monday, ..., 6 = Saturday *)
let day_of_week { year; month; day } =
  let t = [| 0; 3; 2; 5; 0; 3; 5; 1; 4; 6; 2; 4 |] in
  let y = if month < 3 then year - 1 else year in
  (y + (y / 4) - (y / 100) + (y / 400) + t.(month - 1) + day) mod 7

let weekday_name dow =
  match dow with
  | 0 -> "Sunday"
  | 1 -> "Monday"
  | 2 -> "Tuesday"
  | 3 -> "Wednesday"
  | 4 -> "Thursday"
  | 5 -> "Friday"
  | _ -> "Saturday"

let weekday_short dow =
  match dow with
  | 0 -> "Sun"
  | 1 -> "Mon"
  | 2 -> "Tue"
  | 3 -> "Wed"
  | 4 -> "Thu"
  | 5 -> "Fri"
  | _ -> "Sat"

let month_name m =
  match m with
  | 1 -> "January"
  | 2 -> "February"
  | 3 -> "March"
  | 4 -> "April"
  | 5 -> "May"
  | 6 -> "June"
  | 7 -> "July"
  | 8 -> "August"
  | 9 -> "September"
  | 10 -> "October"
  | 11 -> "November"
  | 12 -> "December"
  | _ -> "Unknown"

let month_short m =
  match m with
  | 1 -> "Jan"
  | 2 -> "Feb"
  | 3 -> "Mar"
  | 4 -> "Apr"
  | 5 -> "May"
  | 6 -> "Jun"
  | 7 -> "Jul"
  | 8 -> "Aug"
  | 9 -> "Sep"
  | 10 -> "Oct"
  | 11 -> "Nov"
  | 12 -> "Dec"
  | _ -> "???"

let month_of_name s =
  match String.lowercase_ascii (String.trim s) with
  | "january" -> Some 1
  | "february" -> Some 2
  | "march" -> Some 3
  | "april" -> Some 4
  | "may" -> Some 5
  | "june" -> Some 6
  | "july" -> Some 7
  | "august" -> Some 8
  | "september" -> Some 9
  | "october" -> Some 10
  | "november" -> Some 11
  | "december" -> Some 12
  | _ -> None

(* Parse Roam daily note title like "May 1st, 2026" or "November 29th, 2026". *)
let of_roam_title raw =
  let s = String.trim raw in
  match String.index_opt s ' ' with
  | None -> None
  | Some sp1 -> (
      let mon_str = String.sub s 0 sp1 in
      match month_of_name mon_str with
      | None -> None
      | Some month -> (
          let rest = String.trim (String.sub s (sp1 + 1) (String.length s - sp1 - 1)) in
          match String.index_opt rest ',' with
          | None -> None
          | Some comma ->
              let day_part = String.trim (String.sub rest 0 comma) in
              let year_part =
                String.trim
                  (String.sub rest (comma + 1) (String.length rest - comma - 1))
              in
              let dlen = String.length day_part in
              let day_digits =
                if dlen >= 3 then
                  let suf = String.lowercase_ascii (String.sub day_part (dlen - 2) 2) in
                  if suf = "st" || suf = "nd" || suf = "rd" || suf = "th" then
                    String.sub day_part 0 (dlen - 2)
                  else day_part
                else day_part
              in
              match (int_of_string_opt day_digits, int_of_string_opt year_part) with
              | Some day, Some year
                when year >= 1900 && year <= 2200
                     && day >= 1
                     && day <= days_in_month ~year ~month ->
                  Some { year; month; day }
              | _ -> None))

let format_long d =
  Printf.sprintf "%s, %s %d, %d"
    (weekday_name (day_of_week d))
    (month_name d.month) d.day d.year

let format_short d =
  Printf.sprintf "%s %d, %d" (month_short d.month) d.day d.year

let format_month_year ~year ~month =
  Printf.sprintf "%s %d" (month_name month) year

let rec add_days d n =
  if n = 0 then d
  else if n > 0 then
    let dim = days_in_month ~year:d.year ~month:d.month in
    if d.day + n <= dim then { d with day = d.day + n }
    else
      let rem = n - (dim - d.day + 1) in
      let next_month =
        if d.month = 12 then { year = d.year + 1; month = 1; day = 1 }
        else { year = d.year; month = d.month + 1; day = 1 }
      in
      add_days next_month rem
  else
    let k = -n in
    if d.day > k then { d with day = d.day - k }
    else
      let rem = k - d.day in
      let prev_y, prev_m =
        if d.month = 1 then (d.year - 1, 12) else (d.year, d.month - 1)
      in
      let prev_dim = days_in_month ~year:prev_y ~month:prev_m in
      add_days { year = prev_y; month = prev_m; day = prev_dim } (-rem)

let next_day d = add_days d 1
let prev_day d = add_days d (-1)

let prev_month ~year ~month =
  if month = 1 then (year - 1, 12) else (year, month - 1)

let next_month ~year ~month =
  if month = 12 then (year + 1, 1) else (year, month + 1)

(* Calendar grid: list of 42 slots (6 weeks x 7 days, starting Sunday) *)
let month_calendar_grid ~year ~month =
  let first = { year; month; day = 1 } in
  let start_dow = day_of_week first in
  let grid_start = add_days first (-start_dow) in
  List.init 42 (fun i ->
      let d = add_days grid_start i in
      (d, d.month = month))
