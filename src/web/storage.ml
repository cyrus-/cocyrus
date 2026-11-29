(* Local persistence layer (localStorage).
   Phase 2 (Automerge) will replace or augment this module with Automerge
   binary document persistence + WebSocket/IndexedDB sync without touching UI. *)

open Js_of_ocaml
open Cocyrus_core

let doc_key = "cocyrus:doc:v1"
let prefs_key = "cocyrus:prefs:v1"

type ui_prefs = {
  theme : [ `Light | `Dark ];
  right_open : bool;
  right_width : int;
  left_open : bool;
  muted : bool;
}

let default_prefs () =
  let vw = Dom_html.window##.innerWidth in
  let left_open = vw > 960 in
  let right_open = vw > 680 in
  let right_width = if vw < 900 then 260 else 300 in
  {
    theme = `Light;
    right_open;
    right_width;
    left_open;
    muted = false;
  }

let get_storage () = Js.Optdef.to_option Dom_html.window##.localStorage

let save_doc (doc : Doc.t) =
  match get_storage () with
  | None -> ()
  | Some ls -> (
      try
        let payload = Codec.to_string doc in
        ls##setItem (Js.string doc_key) (Js.string payload)
      with _ -> ())

let load_doc () : Doc.t option =
  match get_storage () with
  | None -> None
  | Some ls -> (
      match Js.Opt.to_option (ls##getItem (Js.string doc_key)) with
      | None -> None
      | Some raw -> (
          match Codec.of_string (Js.to_string raw) with
          | Ok doc -> Some doc
          | Error _ -> None))

let save_prefs (p : ui_prefs) =
  match get_storage () with
  | None -> ()
  | Some ls -> (
      try
        let json =
          `Assoc
            [
              ("theme", `String (match p.theme with `Dark -> "dark" | `Light -> "light"));
              ("right_open", `Bool p.right_open);
              ("right_width", `Int p.right_width);
              ("left_open", `Bool p.left_open);
              ("muted", `Bool p.muted);
            ]
        in
        ls##setItem (Js.string prefs_key) (Js.string (Yojson.Safe.to_string json))
      with _ -> ())

let load_prefs () : ui_prefs =
  let defaults = default_prefs () in
  match get_storage () with
  | None -> defaults
  | Some ls -> (
      match Js.Opt.to_option (ls##getItem (Js.string prefs_key)) with
      | None -> defaults
      | Some raw -> (
          try
            match Yojson.Safe.from_string (Js.to_string raw) with
            | `Assoc fields ->
                let theme =
                  match List.assoc_opt "theme" fields with
                  | Some (`String "dark") -> `Dark
                  | _ -> `Light
                in
                let bool_f k d =
                  match List.assoc_opt k fields with Some (`Bool b) -> b | _ -> d
                in
                let int_f k d =
                  match List.assoc_opt k fields with Some (`Int i) -> i | _ -> d
                in
                {
                  theme;
                  right_open = bool_f "right_open" defaults.right_open;
                  right_width = max 210 (min 620 (int_f "right_width" defaults.right_width));
                  left_open = bool_f "left_open" defaults.left_open;
                  muted = bool_f "muted" false;
                }
            | _ -> defaults
          with _ -> defaults))
