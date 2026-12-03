(* Node bindings for the cocyrus daemon: the generic ones come from cycommon
   (vendor/cycommon/src/node/node_ffi.mli; npm modules on
   globalThis.CycommonNodeDeps, set by sync/run_daemon.mjs). *)

open Js_of_ocaml
include Cycommon_node.Node_ffi

let () = log_tag := "cocyrus-daemon"

let today_date () : Cocyrus_core.Date.t =
  let d = new%js Js.date_now in
  Cocyrus_core.Date.make ~year:d##getFullYear ~month:(d##getMonth + 1)
    ~day:d##getDate
