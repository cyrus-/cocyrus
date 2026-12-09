(* Roam / Logseq inline syntax parser & text transformers.
   Supports:
   - Todos: "TODO ", "DOING ", "DONE ", "{{[[TODO]]}} ", "{{[[DONE]]}} ", "[ ] ", "[x] "
   - Headings: "# ", "## ", "### "
   - Pomodoros: "{{pomo}}", "{{pomo:25}}", "{{[[POMO]]}}", "{{[[POMO]]:25}}"
   - Page links: "[[Page Title]]"
   - Tags: "#tag", "#[[Multi Word Tag]]"
   - Block refs: "((block_id))"
   - Inline formatting: **bold**, *italic*, `code`, ~~strike~~, [label](url), https://...
*)

type todo_state =
  | Todo
  | Doing
  | Done

type todo_style =
  | Logseq_style   (* TODO / DOING / DONE *)
  | Roam_style     (* {{[[TODO]]}} / {{[[DONE]]}} *)
  | Markdown_style (* [ ] / [x] *)

type block_meta = {
  heading : int; (* 0 = normal, 1..3 = H1..H3 *)
  todo : (todo_state * todo_style) option;
  body : string;
}

type token =
  | Text of string
  | Page_link of string
  | Tag of string
  | Block_ref of string
  | Pomo of int (* minutes *)
  | Bold of string
  | Italic of string
  | Highlight of string
  | Code of string
  | Strike of string
  | Ext_link of { label : string; url : string }
  | Image of { alt : string; url : string }

let starts_with ~prefix s =
  let plen = String.length prefix in
  String.length s >= plen && String.sub s 0 plen = prefix

let drop_prefix n s =
  let len = String.length s in
  if n >= len then "" else String.sub s n (len - n)

let is_horizontal_rule raw =
  let t = String.trim raw in
  let len = String.length t in
  len >= 3 && String.for_all (fun c -> c = '-') t

let parse_block_meta raw =
  (* First check headings: "# ", "## ", "### " *)
  let heading, rest =
    if starts_with ~prefix:"### " raw then (3, drop_prefix 4 raw)
    else if starts_with ~prefix:"## " raw then (2, drop_prefix 3 raw)
    else if starts_with ~prefix:"# " raw then (1, drop_prefix 2 raw)
    else (0, raw)
  in
  (* Then check todo prefixes *)
  let todo, body =
    if starts_with ~prefix:"{{[[TODO]]}} " rest then
      (Some (Todo, Roam_style), drop_prefix 13 rest)
    else if rest = "{{[[TODO]]}}" then
      (Some (Todo, Roam_style), "")
    else if starts_with ~prefix:"{{[[DONE]]}} " rest then
      (Some (Done, Roam_style), drop_prefix 13 rest)
    else if rest = "{{[[DONE]]}}" then
      (Some (Done, Roam_style), "")
    else if starts_with ~prefix:"TODO " rest then
      (Some (Todo, Logseq_style), drop_prefix 5 rest)
    else if rest = "TODO" then
      (Some (Todo, Logseq_style), "")
    else if starts_with ~prefix:"DOING " rest then
      (Some (Doing, Logseq_style), drop_prefix 6 rest)
    else if rest = "DOING" then
      (Some (Doing, Logseq_style), "")
    else if starts_with ~prefix:"DONE " rest then
      (Some (Done, Logseq_style), drop_prefix 5 rest)
    else if rest = "DONE" then
      (Some (Done, Logseq_style), "")
    else if starts_with ~prefix:"[ ] " rest then
      (Some (Todo, Markdown_style), drop_prefix 4 rest)
    else if starts_with ~prefix:"[x] " rest || starts_with ~prefix:"[X] " rest then
      (Some (Done, Markdown_style), drop_prefix 4 rest)
    else (None, rest)
  in
  { heading; todo; body }

let heading_prefix = function
  | 1 -> "# "
  | 2 -> "## "
  | 3 -> "### "
  | _ -> ""

let format_todo_prefix state style =
  match (state, style) with
  | Todo, Roam_style -> "{{[[TODO]]}} "
  | Doing, Roam_style -> "DOING "
  | Done, Roam_style -> "{{[[DONE]]}} "
  | Todo, Logseq_style -> "TODO "
  | Doing, Logseq_style -> "DOING "
  | Done, Logseq_style -> "DONE "
  | Todo, Markdown_style -> "[ ] "
  | Doing, Markdown_style -> "DOING "
  | Done, Markdown_style -> "[x] "

let toggle_todo raw =
  let meta = parse_block_meta raw in
  let h = heading_prefix meta.heading in
  match meta.todo with
  | None -> h ^ "TODO " ^ meta.body
  | Some (Todo, style) | Some (Doing, style) ->
      h ^ format_todo_prefix Done style ^ meta.body
  | Some (Done, style) ->
      h ^ format_todo_prefix Todo style ^ meta.body

let cycle_todo raw =
  let meta = parse_block_meta raw in
  let h = heading_prefix meta.heading in
  match meta.todo with
  | None -> h ^ "TODO " ^ meta.body
  | Some (Todo, style) -> h ^ format_todo_prefix Done style ^ meta.body
  | Some (Doing, style) -> h ^ format_todo_prefix Done style ^ meta.body
  | Some (Done, _) -> h ^ meta.body

let set_todo_state raw target =
  let meta = parse_block_meta raw in
  let h = heading_prefix meta.heading in
  let style =
    match meta.todo with Some (_, st) -> st | None -> Logseq_style
  in
  h ^ format_todo_prefix target style ^ meta.body

let find_substring ~needle s start =
  let slen = String.length s in
  let nlen = String.length needle in
  if nlen = 0 then Some start
  else
    let rec loop i =
      if i + nlen > slen then None
      else if String.sub s i nlen = needle then Some i
      else loop (i + 1)
    in
    loop start

let is_tag_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || c = '-' || c = '_' || c = '/'

let is_url_char c =
  c > ' ' && c <> ')' && c <> ']' && c <> '<' && c <> '>' && c <> '"'

let parse_pomo_inner inner =
  let s = String.trim inner in
  let sl = String.lowercase_ascii s in
  if sl = "pomo" || sl = "[[pomo]]" then Some 25
  else if starts_with ~prefix:"pomo:" sl then
    let num = String.trim (drop_prefix 5 sl) in
    match int_of_string_opt num with
    | Some m when m >= 1 && m <= 180 -> Some m
    | _ -> Some 25
  else if starts_with ~prefix:"[[pomo]]:" sl then
    let num = String.trim (drop_prefix 9 sl) in
    match int_of_string_opt num with
    | Some m when m >= 1 && m <= 180 -> Some m
    | _ -> Some 25
  else None

let parse_inline s =
  let len = String.length s in
  let text_buf = Buffer.create 32 in
  let acc = ref [] in
  let flush_text () =
    if Buffer.length text_buf > 0 then (
      acc := Text (Buffer.contents text_buf) :: !acc;
      Buffer.clear text_buf)
  in
  let push tok =
    flush_text ();
    acc := tok :: !acc
  in
  let rec loop i =
    if i >= len then flush_text ()
    else
      let c = s.[i] in
      (* 1. Pomodoro: {{...}} *)
      if c = '{' && i + 1 < len && s.[i + 1] = '{' then
        match find_substring ~needle:"}}" s (i + 2) with
        | Some close -> (
            let inner = String.sub s (i + 2) (close - (i + 2)) in
            match parse_pomo_inner inner with
            | Some mins ->
                push (Pomo mins);
                loop (close + 2)
            | None ->
                Buffer.add_string text_buf "{{";
                loop (i + 2))
        | None ->
            Buffer.add_char text_buf c;
            loop (i + 1)
      (* 2. Wiki page link: [[...]] *)
      else if c = '[' && i + 1 < len && s.[i + 1] = '[' then
        match find_substring ~needle:"]]" s (i + 2) with
        | Some close when close > i + 2 ->
            let target = String.trim (String.sub s (i + 2) (close - (i + 2))) in
            if target <> "" then push (Page_link target)
            else Buffer.add_string text_buf (String.sub s i (close + 2 - i));
            loop (close + 2)
        | _ ->
            Buffer.add_char text_buf c;
            loop (i + 1)
      (* 3. Block reference: ((...)) *)
      else if c = '(' && i + 1 < len && s.[i + 1] = '(' then
        match find_substring ~needle:"))" s (i + 2) with
        | Some close when close > i + 2 ->
            let target = String.trim (String.sub s (i + 2) (close - (i + 2))) in
            if target <> "" then push (Block_ref target)
            else Buffer.add_string text_buf (String.sub s i (close + 2 - i));
            loop (close + 2)
        | _ ->
            Buffer.add_char text_buf c;
            loop (i + 1)
      (* 3b. Markdown image: ![alt](url) *)
      else if c = '!' && i + 1 < len && s.[i + 1] = '[' then
        match find_substring ~needle:"](" s (i + 2) with
        | Some mid -> (
            match find_substring ~needle:")" s (mid + 2) with
            | Some close ->
                let alt = String.sub s (i + 2) (mid - (i + 2)) in
                let url = String.trim (String.sub s (mid + 2) (close - (mid + 2))) in
                if
                  url <> ""
                  && (not (String.contains alt '\n'))
                  && not (String.contains url '\n')
                then (
                  push (Image { alt; url });
                  loop (close + 1))
                else (
                  Buffer.add_char text_buf c;
                  loop (i + 1))
            | None ->
                Buffer.add_char text_buf c;
                loop (i + 1))
        | None ->
            Buffer.add_char text_buf c;
            loop (i + 1)
      (* 4. Markdown external link: [label](url) *)
      else if c = '[' then
        match find_substring ~needle:"](" s (i + 1) with
        | Some mid -> (
            match find_substring ~needle:")" s (mid + 2) with
            | Some close ->
                let label = String.sub s (i + 1) (mid - (i + 1)) in
                let url = String.sub s (mid + 2) (close - (mid + 2)) in
                if label <> "" && url <> "" then (
                  push (Ext_link { label; url });
                  loop (close + 1))
                else (
                  Buffer.add_char text_buf c;
                  loop (i + 1))
            | None ->
                Buffer.add_char text_buf c;
                loop (i + 1))
        | None ->
            Buffer.add_char text_buf c;
            loop (i + 1)
      (* 5. Tag: #[[Multi Word]] or #word (only at start or preceded by whitespace) *)
      else if
        c = '#'
        && (i = 0 || s.[i - 1] = ' ' || s.[i - 1] = '\t' || s.[i - 1] = '(')
      then
        if i + 2 < len && s.[i + 1] = '[' && s.[i + 2] = '[' then
          match find_substring ~needle:"]]" s (i + 3) with
          | Some close when close > i + 3 ->
              let tag = String.trim (String.sub s (i + 3) (close - (i + 3))) in
              if tag <> "" then push (Tag tag)
              else Buffer.add_char text_buf c;
              loop (close + 2)
          | _ ->
              Buffer.add_char text_buf c;
              loop (i + 1)
        else
          let j = ref (i + 1) in
          while !j < len && is_tag_char s.[!j] do
            incr j
          done;
          if !j > i + 1 then (
            let tag = String.sub s (i + 1) (!j - (i + 1)) in
            push (Tag tag);
            loop !j)
          else (
            Buffer.add_char text_buf c;
            loop (i + 1))
      (* 6. Highlight: ^^...^^ (Roam style) *)
      else if c = '^' && i + 1 < len && s.[i + 1] = '^' then
        match find_substring ~needle:"^^" s (i + 2) with
        | Some close when close > i + 2 ->
            push (Highlight (String.sub s (i + 2) (close - (i + 2))));
            loop (close + 2)
        | _ ->
            Buffer.add_char text_buf c;
            loop (i + 1)
      (* 7. Bold: **...** *)
      else if c = '*' && i + 1 < len && s.[i + 1] = '*' then
        match find_substring ~needle:"**" s (i + 2) with
        | Some close when close > i + 2 ->
            push (Bold (String.sub s (i + 2) (close - (i + 2))));
            loop (close + 2)
        | _ ->
            Buffer.add_char text_buf c;
            loop (i + 1)
      (* 7b. Roam Italic: __...__ *)
      else if c = '_' && i + 1 < len && s.[i + 1] = '_' then
        match find_substring ~needle:"__" s (i + 2) with
        | Some close when close > i + 2 ->
            push (Italic (String.sub s (i + 2) (close - (i + 2))));
            loop (close + 2)
        | _ ->
            Buffer.add_char text_buf c;
            loop (i + 1)
      (* 8. Strike: ~~...~~ *)
      else if c = '~' && i + 1 < len && s.[i + 1] = '~' then
        match find_substring ~needle:"~~" s (i + 2) with
        | Some close when close > i + 2 ->
            push (Strike (String.sub s (i + 2) (close - (i + 2))));
            loop (close + 2)
        | _ ->
            Buffer.add_char text_buf c;
            loop (i + 1)
      (* 8. Inline code: `...` *)
      else if c = '`' then
        match find_substring ~needle:"`" s (i + 1) with
        | Some close when close > i + 1 ->
            push (Code (String.sub s (i + 1) (close - (i + 1))));
            loop (close + 1)
        | _ ->
            Buffer.add_char text_buf c;
            loop (i + 1)
      (* 9. Italic: *...* *)
      else if c = '*' && i + 1 < len && s.[i + 1] <> ' ' then
        match find_substring ~needle:"*" s (i + 1) with
        | Some close when close > i + 1 && s.[close - 1] <> ' ' ->
            push (Italic (String.sub s (i + 1) (close - (i + 1))));
            loop (close + 1)
        | _ ->
            Buffer.add_char text_buf c;
            loop (i + 1)
      (* 10. Bare https:// or http:// URL *)
      else if
        (starts_with ~prefix:"https://" (String.sub s i (len - i))
        || starts_with ~prefix:"http://" (String.sub s i (len - i)))
        && (i = 0 || s.[i - 1] = ' ' || s.[i - 1] = '\t' || s.[i - 1] = '(')
      then (
        let j = ref i in
        while !j < len && is_url_char s.[!j] do
          incr j
        done;
        let url = String.sub s i (!j - i) in
        push (Ext_link { label = url; url });
        loop !j)
      else (
        Buffer.add_char text_buf c;
        loop (i + 1))
  in
  loop 0;
  List.rev !acc

let extract_pomo_minutes raw =
  let meta = parse_block_meta raw in
  let tokens = parse_inline meta.body in
  List.find_map (function Pomo m -> Some m | _ -> None) tokens

let ensure_pomo ~minutes raw =
  match extract_pomo_minutes raw with
  | Some _ -> raw
  | None ->
      let trimmed = String.trim raw in
      if trimmed = "" then Printf.sprintf "{{pomo:%d}} " minutes
      else Printf.sprintf "%s {{pomo:%d}}" trimmed minutes

let extract_page_links raw =
  let meta = parse_block_meta raw in
  let seen = Hashtbl.create 8 in
  let out = ref [] in
  let rec visit depth toks =
    if depth <= 3 then
      List.iter
        (function
          | Page_link p | Tag p ->
              let key = String.lowercase_ascii p in
              if not (Hashtbl.mem seen key) then (
                Hashtbl.add seen key ();
                out := p :: !out)
          | Bold s | Highlight s | Italic s -> visit (depth + 1) (parse_inline s)
          | _ -> ())
        toks
  in
  visit 0 (parse_inline meta.body);
  List.rev !out

let extract_tags raw =
  let meta = parse_block_meta raw in
  let seen = Hashtbl.create 8 in
  let out = ref [] in
  let rec visit depth toks =
    if depth <= 3 then
      List.iter
        (function
          | Tag t ->
              let key = String.lowercase_ascii t in
              if not (Hashtbl.mem seen key) then (
                Hashtbl.add seen key ();
                out := t :: !out)
          | Bold s | Highlight s | Italic s -> visit (depth + 1) (parse_inline s)
          | _ -> ())
        toks
  in
  visit 0 (parse_inline meta.body);
  List.rev !out

let has_tag ~tag raw =
  let needle = String.lowercase_ascii (String.trim tag) in
  List.exists
    (fun t -> String.lowercase_ascii t = needle)
    (extract_tags raw)

let collapse_spaces s =
  let buf = Buffer.create (String.length s) in
  let prev_sp = ref false in
  String.iter
    (fun c ->
      if c = ' ' || c = '\t' then (
        if not !prev_sp then Buffer.add_char buf ' ';
        prev_sp := true)
      else (
        Buffer.add_char buf c;
        prev_sp := false))
    s;
  String.trim (Buffer.contents buf)

let remove_tag ~tag raw =
  let needle = String.lowercase_ascii (String.trim tag) in
  let len = String.length raw in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len then ()
    else if
      raw.[i] = '#'
      && (i = 0 || raw.[i - 1] = ' ' || raw.[i - 1] = '\t' || raw.[i - 1] = '(')
    then
      if i + 2 < len && raw.[i + 1] = '[' && raw.[i + 2] = '[' then
        match find_substring ~needle:"]]" raw (i + 3) with
        | Some close when close > i + 3 ->
            let t = String.trim (String.sub raw (i + 3) (close - (i + 3))) in
            if String.lowercase_ascii t = needle then loop (close + 2)
            else (
              Buffer.add_string buf (String.sub raw i (close + 2 - i));
              loop (close + 2))
        | _ ->
            Buffer.add_char buf raw.[i];
            loop (i + 1)
      else
        let j = ref (i + 1) in
        while !j < len && is_tag_char raw.[!j] do
          incr j
        done;
        if !j > i + 1 then
          let t = String.sub raw (i + 1) (!j - (i + 1)) in
          if String.lowercase_ascii t = needle then loop !j
          else (
            Buffer.add_string buf (String.sub raw i (!j - i));
            loop !j)
        else (
          Buffer.add_char buf raw.[i];
          loop (i + 1))
    else (
      Buffer.add_char buf raw.[i];
      loop (i + 1))
  in
  loop 0;
  collapse_spaces (Buffer.contents buf)

let add_tag ~tag raw =
  if has_tag ~tag raw then raw
  else
    let tag_str =
      if String.contains tag ' ' then Printf.sprintf "#[[%s]]" tag
      else "#" ^ tag
    in
    let trimmed = String.trim raw in
    if trimmed = "" then tag_str else trimmed ^ " " ^ tag_str

let toggle_tag ~tag raw =
  if has_tag ~tag raw then remove_tag ~tag raw else add_tag ~tag raw

(* Strip {{pomo...}} tokens from text while returning the first duration found *)
let strip_pomo_tokens s =
  let len = String.length s in
  let buf = Buffer.create len in
  let found = ref None in
  let rec loop i =
    if i >= len then ()
    else if s.[i] = '{' && i + 1 < len && s.[i + 1] = '{' then
      match find_substring ~needle:"}}" s (i + 2) with
      | Some close -> (
          let inner = String.sub s (i + 2) (close - (i + 2)) in
          match parse_pomo_inner inner with
          | Some mins ->
              if Option.is_none !found then found := Some mins;
              loop (close + 2)
          | None ->
              Buffer.add_string buf "{{";
              loop (i + 2))
      | None ->
          Buffer.add_char buf s.[i];
          loop (i + 1)
    else (
      Buffer.add_char buf s.[i];
      loop (i + 1))
  in
  loop 0;
  (collapse_spaces (Buffer.contents buf), !found)

type wysiwyg_parts = {
  heading : int;
  todo : (todo_state * todo_style) option;
  has_today : bool;
  pomo : int option;
  body : string;
}

let decompose_wysiwyg raw =
  let meta = parse_block_meta raw in
  let has_today = has_tag ~tag:"today" meta.body in
  let without_today =
    if has_today then remove_tag ~tag:"today" meta.body else meta.body
  in
  let body, pomo = strip_pomo_tokens without_today in
  { heading = meta.heading; todo = meta.todo; has_today; pomo; body }

(* When typing a block prefix ("# ", "## ", "### ", "TODO ", "DOING ", "DONE ")
   at offset 0 in WYSIWYG mode on a bold/highlighted/italic/strikethrough item,
   browsers place the caret inside the leading inline formatting span, producing
   e.g. "**## Foo**" or "^^**TODO Bar**^^". Hoist that leading block prefix out
   in front of the inline wrapper(s) while preserving the formatting. *)
let hoist_leading_block_prefix (s : string) : string =
  let delims = [ "**"; "^^"; "__"; "~~"; "*" ] in
  let rec peel acc rest =
    let found =
      List.find_opt
        (fun d ->
          starts_with ~prefix:d rest
          &&
          let dlen = String.length d in
          if d = "*" then
            String.length rest > 1 && rest.[1] <> '*' && rest.[1] <> ' '
          else String.length rest > dlen)
        delims
    in
    match found with
    | Some d -> peel (d :: acc) (drop_prefix (String.length d) rest)
    | None -> (List.rev acc, rest)
  in
  let openers, inner = peel [] s in
  if openers = [] then s
  else
    let meta = parse_block_meta inner in
    if meta.heading = 0 && Option.is_none meta.todo then s
    else
      let h_pref = heading_prefix meta.heading in
      let t_pref =
        match meta.todo with
        | Some (st, style) -> format_todo_prefix st style
        | None -> ""
      in
      let rec rebuild ops body =
        match ops with
        | [] -> body
        | d :: tl ->
            let rest_body = rebuild tl body in
            if starts_with ~prefix:d rest_body then
              drop_prefix (String.length d) rest_body
            else d ^ rest_body
      in
      h_pref ^ t_pref ^ rebuild openers meta.body

let recompose_wysiwyg (parts : wysiwyg_parts) =
  (* Allow typing "## ", "TODO ", "#today", or "{{pomo:N}}" directly inside WYSIWYG,
     including when the caret starts inside a leading bold/highlight span. *)
  let hoisted_body = hoist_leading_block_prefix parts.body in
  let typed_meta = parse_block_meta hoisted_body in
  let heading =
    if typed_meta.heading > 0 then typed_meta.heading else parts.heading
  in
  let todo =
    match typed_meta.todo with Some _ as t -> t | None -> parts.todo
  in
  let typed_today = has_tag ~tag:"today" typed_meta.body in
  let has_today = parts.has_today || typed_today in
  let body_no_today =
    if typed_today then remove_tag ~tag:"today" typed_meta.body
    else typed_meta.body
  in
  let clean_body, typed_pomo = strip_pomo_tokens body_no_today in
  let pomo = match typed_pomo with Some _ as p -> p | None -> parts.pomo in
  let h_pref = heading_prefix heading in
  let t_pref =
    match todo with
    | Some (st, style) -> format_todo_prefix st style
    | None -> ""
  in
  let base = h_pref ^ t_pref ^ clean_body in
  let with_today =
    if has_today then
      if String.trim base = "" then "#today"
      else if String.length base > 0 && base.[String.length base - 1] = ' ' then
        base ^ "#today"
      else base ^ " #today"
    else base
  in
  match pomo with
  | None -> with_today
  | Some mins ->
      if String.trim with_today = "" then Printf.sprintf "{{pomo:%d}}" mins
      else if
        String.length with_today > 0
        && with_today.[String.length with_today - 1] = ' '
      then Printf.sprintf "%s{{pomo:%d}}" with_today mins
      else Printf.sprintf "%s {{pomo:%d}}" with_today mins

let extract_block_refs raw =
  let meta = parse_block_meta raw in
  let tokens = parse_inline meta.body in
  List.filter_map (function Block_ref id -> Some id | _ -> None) tokens

let plain_label raw =
  let meta = parse_block_meta raw in
  let buf = Buffer.create 32 in
  let rec emit depth toks =
    if depth <= 3 then
      List.iter
        (function
          | Text s | Code s | Strike s -> Buffer.add_string buf s
          | Bold s | Italic s | Highlight s -> emit (depth + 1) (parse_inline s)
          | Page_link p -> Buffer.add_string buf p
          | Tag t ->
              if String.lowercase_ascii t <> "today" then (
                Buffer.add_char buf '#';
                Buffer.add_string buf t)
          | Block_ref _ -> ()
          | Pomo _ -> ()
          | Ext_link { label; _ } -> Buffer.add_string buf label
          | Image { alt; _ } ->
              let a = String.trim alt in
              if a <> "" && String.lowercase_ascii a <> "image" then
                Buffer.add_string buf a
              else if Buffer.length buf = 0 then Buffer.add_string buf "[image]")
        toks
  in
  emit 0 (parse_inline meta.body);
  (* Collapse multiple spaces *)
  let s = String.trim (Buffer.contents buf) in
  let out = Buffer.create (String.length s) in
  let prev_sp = ref false in
  String.iter
    (fun c ->
      if c = ' ' || c = '\n' || c = '\t' then (
        if not !prev_sp then Buffer.add_char out ' ';
        prev_sp := true)
      else (
        Buffer.add_char out c;
        prev_sp := false))
    s;
  let result = String.trim (Buffer.contents out) in
  if result = "" then "Untitled task" else result

(* Recurrence annotations in task text, e.g.:
   - [daily]
   - [F], [Tu], [M, W, F]
   - [F/3], [Tu / 1, 3], [M/2, 4], [W/2,4], [Su/4], [Sa/1, 3] *)
type recurrence_kind =
  | Daily
  | Weekly of int list
  | Monthly_nth of { weekdays : int list; ordinals : int list }

type recurrence = {
  raw_label : string;
  kind : recurrence_kind;
}

let weekday_of_token s =
  match String.lowercase_ascii (String.trim s) with
  | "su" | "sun" | "sunday" -> Some 0
  | "m" | "mo" | "mon" | "monday" -> Some 1
  | "tu" | "tue" | "tues" | "tuesday" -> Some 2
  | "w" | "we" | "wed" | "wednesday" -> Some 3
  | "th" | "thu" | "thur" | "thurs" | "thursday" -> Some 4
  | "f" | "fr" | "fri" | "friday" -> Some 5
  | "sa" | "sat" | "saturday" -> Some 6
  | _ -> None

let ordinal_of_token s =
  let t = String.lowercase_ascii (String.trim s) in
  let len = String.length t in
  let stripped =
    if len >= 3 then
      let suf = String.sub t (len - 2) 2 in
      if suf = "st" || suf = "nd" || suf = "rd" || suf = "th" then
        String.sub t 0 (len - 2)
      else t
    else t
  in
  match int_of_string_opt stripped with
  | Some n when n >= 1 && n <= 5 -> Some n
  | _ -> None

let parse_all_csv f s =
  let parts = String.split_on_char ',' s in
  let rec go acc = function
    | [] ->
        let xs = List.rev acc in
        if xs = [] then None else Some xs
    | p :: rest -> (
        match f p with
        | Some v -> go (v :: acc) rest
        | None -> None)
  in
  go [] parts

let parse_recurrence_inner inner =
  let trimmed = String.trim inner in
  if trimmed = "" then None
  else if String.lowercase_ascii trimmed = "daily" then
    Some { raw_label = "[" ^ trimmed ^ "]"; kind = Daily }
  else
    match String.split_on_char '/' trimmed with
    | [ wd_part ] -> (
        match parse_all_csv weekday_of_token wd_part with
        | Some wds ->
            Some { raw_label = "[" ^ trimmed ^ "]"; kind = Weekly wds }
        | None -> None)
    | [ wd_part; ord_part ] -> (
        match
          (parse_all_csv weekday_of_token wd_part, parse_all_csv ordinal_of_token ord_part)
        with
        | Some weekdays, Some ordinals ->
            Some
              {
                raw_label = "[" ^ trimmed ^ "]";
                kind = Monthly_nth { weekdays; ordinals };
              }
        | _ -> None)
    | _ -> None

let parse_recurrence (raw : string) : recurrence option =
  let len = String.length raw in
  let rec scan i =
    if i >= len then None
    else if raw.[i] = '[' then
      (* Skip [[Wiki Links]] *)
      let prev_bracket = i > 0 && raw.[i - 1] = '[' in
      let next_bracket = i + 1 < len && raw.[i + 1] = '[' in
      if prev_bracket || next_bracket then scan (i + 1)
      else
        match find_substring ~needle:"]" raw (i + 1) with
        | None -> None
        | Some close ->
            let after_is_bracket = close + 1 < len && raw.[close + 1] = ']' in
            let after_is_paren = close + 1 < len && raw.[close + 1] = '(' in
            if after_is_bracket || after_is_paren then scan (close + 1)
            else
              let inner = String.sub raw (i + 1) (close - (i + 1)) in
              if String.contains inner '[' || String.contains inner '\n' then
                scan (i + 1)
              else
                match parse_recurrence_inner inner with
                | Some _ as hit -> hit
                | None -> scan (close + 1)
    else scan (i + 1)
  in
  scan 0

let date_matches_recurrence (d : Date.t) (r : recurrence) =
  match r.kind with
  | Daily -> true
  | Weekly wds -> List.mem (Date.day_of_week d) wds
  | Monthly_nth { weekdays; ordinals } ->
      let dow = Date.day_of_week d in
      let nth = ((d.Date.day - 1) / 7) + 1 in
      List.mem dow weekdays && List.mem nth ordinals

let next_recurrence_date ~(today : Date.t) ~(include_today : bool)
    (r : recurrence) : Date.t =
  let start = if include_today then today else Date.next_day today in
  let rec loop d remaining =
    if remaining <= 0 then start
    else if date_matches_recurrence d r then d
    else loop (Date.next_day d) (remaining - 1)
  in
  loop start 400

(* Pinned page outline block: {{toc}}, {{outline}}, {{toc:2}}, {{toc:3}}, etc.
   Returns [Some max_heading_level] (default 2 = H1 & H2). *)
let parse_toc_block (raw : string) : int option =
  let s = String.trim raw in
  let len = String.length s in
  if len < 7 || String.sub s 0 2 <> "{{" || String.sub s (len - 2) 2 <> "}}"
  then None
  else
    let inner = String.lowercase_ascii (String.trim (String.sub s 2 (len - 4))) in
    if inner = "toc" || inner = "outline" then Some 2
    else
      match String.split_on_char ':' inner with
      | [ cmd; arg ] ->
          let c = String.trim cmd in
          if c = "toc" || c = "outline" then
            match int_of_string_opt (String.trim arg) with
            | Some n when n >= 1 && n <= 3 -> Some n
            | _ -> None
          else None
      | _ -> None

let is_toc_block (raw : string) : bool = Option.is_some (parse_toc_block raw)
