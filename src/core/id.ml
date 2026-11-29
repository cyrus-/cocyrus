(* Unique, compact, CRDT-ready identifier generator.
   In Phase 2 (Automerge), block IDs remain stable across peers and merges. *)

type t = string

let alphabet = "0123456789abcdefghijklmnopqrstuvwxyz"

let counter = ref 0

let rng_state = ref (Random.State.make_self_init ())

let set_deterministic_seed seed =
  counter := 0;
  rng_state := Random.State.make [| seed |]

let random_chars n =
  let buf = Buffer.create n in
  let len = String.length alphabet in
  for _ = 1 to n do
    let idx = Random.State.int !rng_state len in
    Buffer.add_char buf alphabet.[idx]
  done;
  Buffer.contents buf

let encode_base36 n =
  if n = 0 then "0"
  else
    let rec loop acc x =
      if x <= 0 then acc
      else loop (alphabet.[x mod 36] :: acc) (x / 36)
    in
    let chars = loop [] (abs n) in
    String.init (List.length chars) (List.nth chars)

let fresh ?(prefix = "b") () =
  incr counter;
  let c = encode_base36 !counter in
  let r = random_chars 6 in
  Printf.sprintf "%s_%s%s" prefix c r

let page_id_of_title title =
  let s = String.lowercase_ascii (String.trim title) in
  let buf = Buffer.create (String.length s) in
  let prev_dash = ref false in
  String.iter
    (fun ch ->
      if
        (ch >= 'a' && ch <= 'z')
        || (ch >= '0' && ch <= '9')
      then (
        Buffer.add_char buf ch;
        prev_dash := false)
      else if not !prev_dash then (
        Buffer.add_char buf '-';
        prev_dash := true))
    s;
  let slug = Buffer.contents buf in
  let slug =
    let len = String.length slug in
    let start = if len > 0 && slug.[0] = '-' then 1 else 0 in
    let stop = if len > start && slug.[len - 1] = '-' then len - 1 else len in
    String.sub slug start (stop - start)
  in
  if slug = "" then "page-" ^ random_chars 5 else "p:" ^ slug

let daily_page_id date_iso = "d:" ^ date_iso
