(* Shared js_of_ocaml FFI bindings to @automerge/automerge & @automerge/automerge-repo.
   Used identically in BOTH the browser app (src/web/) and the Node.js daemon (src/daemon/).
   All CRDT diffing logic (character-level updateText, minimal list splices, field-level
   updates, and schema hydration) lives here in typed OCaml. *)

open Js_of_ocaml
open Cocyrus_core

type repo = Js.Unsafe.any
type doc_handle = Js.Unsafe.any

let vendor_opt () : Js.Unsafe.any option =
  let v = Js.Unsafe.get Js.Unsafe.global (Js.string "AutomergeVendor") in
  if Js.Optdef.test v then Some v else None

let vendor_exn () =
  match vendor_opt () with
  | Some v -> v
  | None -> failwith "AutomergeVendor not loaded on globalThis"

let automerge_api () = Js.Unsafe.get (vendor_exn ()) (Js.string "Automerge")

let json_stringify (v : Js.Unsafe.any) : string =
  let json_obj = Js.Unsafe.get Js.Unsafe.global (Js.string "JSON") in
  let s : Js.js_string Js.t =
    Js.Unsafe.meth_call json_obj "stringify" [| v |]
  in
  Js.to_string s

let json_parse (s : string) : Js.Unsafe.any =
  let json_obj = Js.Unsafe.get Js.Unsafe.global (Js.string "JSON") in
  Js.Unsafe.meth_call json_obj "parse" [| Js.Unsafe.inject (Js.string s) |]

let promise_then (p : Js.Unsafe.any) ~(on_ok : Js.Unsafe.any -> unit)
    ~(on_err : string -> unit) =
  let ok_cb = Js.wrap_callback (fun v -> on_ok v) in
  let err_cb =
    Js.wrap_callback (fun e ->
        let msg =
          try
            let m = Js.Unsafe.get e (Js.string "message") in
            if Js.Optdef.test m then Js.to_string (Js.Unsafe.coerce m)
            else Js.to_string (Js.Unsafe.meth_call e "toString" [||])
          with _ -> "Unknown Automerge error"
        in
        on_err msg)
  in
  ignore
    (Js.Unsafe.meth_call p "then"
       [| Js.Unsafe.inject ok_cb; Js.Unsafe.inject err_cb |])

let init_browser_wasm ?(wasm_url = "automerge.wasm") ~on_ready ~on_err () =
  match vendor_opt () with
  | None -> on_err "AutomergeVendor unavailable"
  | Some v ->
      let fn = Js.Unsafe.get v (Js.string "initWasm") in
      if Js.Optdef.test fn then
        let p =
          Js.Unsafe.meth_call v "initWasm"
            [| Js.Unsafe.inject (Js.string wasm_url) |]
        in
        promise_then p ~on_ok:(fun _ -> on_ready ()) ~on_err
      else on_ready ()

let create_repo ~storage ~network : repo =
  let v = vendor_exn () in
  let repo_ctor = Js.Unsafe.get v (Js.string "Repo") in
  let opts =
    Js.Unsafe.obj
      [|
        ("storage", storage);
        ("network", Js.Unsafe.inject (Js.array (Array.of_list network)));
      |]
  in
  Js.Unsafe.new_obj repo_ctor [| Js.Unsafe.inject opts |]

let create_browser_idb_storage () : Js.Unsafe.any =
  let v = vendor_exn () in
  let ctor = Js.Unsafe.get v (Js.string "IndexedDBStorageAdapter") in
  Js.Unsafe.new_obj ctor [| Js.Unsafe.inject (Js.string "cocyrus-automerge") |]

let create_browser_ws_adapter (ws_url : string) : Js.Unsafe.any =
  let v = vendor_exn () in
  let ctor = Js.Unsafe.get v (Js.string "BrowserWebSocketClientAdapter") in
  Js.Unsafe.new_obj ctor [| Js.Unsafe.inject (Js.string ws_url) |]

let repo_create (r : repo) : doc_handle =
  Js.Unsafe.meth_call r "create" [||]

let repo_find (r : repo) (url : string) : doc_handle =
  Js.Unsafe.meth_call r "find" [| Js.Unsafe.inject (Js.string url) |]

let handle_url (h : doc_handle) : string =
  let s : Js.js_string Js.t = Js.Unsafe.get h (Js.string "url") in
  Js.to_string s

let when_ready (h : doc_handle) ~on_ready ~on_err =
  let p = Js.Unsafe.meth_call h "whenReady" [||] in
  promise_then p ~on_ok:(fun _ -> on_ready ()) ~on_err

let on_handle_change (h : doc_handle) (cb : unit -> unit) =
  let f = Js.wrap_callback (fun _ -> cb ()) in
  ignore
    (Js.Unsafe.meth_call h "on"
       [| Js.Unsafe.inject (Js.string "change"); Js.Unsafe.inject f |])

let raw_doc_sync (h : doc_handle) : Js.Unsafe.any option =
  let d = Js.Unsafe.meth_call h "docSync" [||] in
  if Js.Optdef.test d && Js.Opt.test d then Some d else None

let save_binary (h : doc_handle) : Js.Unsafe.any option =
  match raw_doc_sync h with
  | None -> None
  | Some d -> (
      try
        let am = automerge_api () in
        Some (Js.Unsafe.meth_call am "save" [| d |])
      with _ -> None)

(* Deduplicate any block ID that might appear twice in children lists after
   a concurrent cross-parent move across two devices. *)
let canonicalize_doc (doc : Doc.t) : Doc.t =
  let seen = ref Doc.StringSet.empty in
  let filter_ids ids =
    List.filter
      (fun bid ->
        if Doc.StringSet.mem bid !seen || Option.is_none (Doc.get_block doc bid)
        then false
        else (
          seen := Doc.StringSet.add bid !seen;
          true))
      ids
  in
  let pages =
    Doc.StringMap.map
      (fun (p : Doc.page) -> { p with children = filter_ids p.children })
      doc.pages
  in
  let blocks =
    Doc.StringMap.map
      (fun (b : Doc.block) -> { b with children = filter_ids b.children })
      doc.blocks
  in
  { doc with pages; blocks }

let doc_of_handle (h : doc_handle) : Doc.t option =
  match raw_doc_sync h with
  | None -> None
  | Some d -> (
      try
        let pages_prop = Js.Unsafe.get d (Js.string "pages") in
        if not (Js.Optdef.test pages_prop) then None
        else
          let s = json_stringify d in
          match Codec.of_string s with
          | Ok doc -> Some (canonicalize_doc doc)
          | Error _ -> None
      with _ -> None)

(* Minimal common-prefix / common-suffix array splice so concurrent sibling
   insertions merge cleanly as Automerge list ops instead of overwriting! *)
let splice_string_list (arr_js : Js.Unsafe.any) (next_ids : string list) =
  let cur_len : int = Js.Unsafe.get arr_js (Js.string "length") in
  let cur_arr =
    Array.init cur_len (fun i ->
        let v : Js.js_string Js.t = Js.Unsafe.get arr_js i in
        Js.to_string v)
  in
  let next_arr = Array.of_list next_ids in
  let next_len = Array.length next_arr in
  let pref = ref 0 in
  while
    !pref < cur_len && !pref < next_len && cur_arr.(!pref) = next_arr.(!pref)
  do
    incr pref
  done;
  let suff = ref 0 in
  while
    !suff < cur_len - !pref
    && !suff < next_len - !pref
    && cur_arr.(cur_len - 1 - !suff) = next_arr.(next_len - 1 - !suff)
  do
    incr suff
  done;
  let del_count = cur_len - !pref - !suff in
  let ins_count = next_len - !pref - !suff in
  if del_count > 0 || ins_count > 0 then (
    let args = Array.make (2 + ins_count) (Js.Unsafe.inject 0) in
    args.(0) <- Js.Unsafe.inject !pref;
    args.(1) <- Js.Unsafe.inject del_count;
    for i = 0 to ins_count - 1 do
      args.(2 + i) <- Js.Unsafe.inject (Js.string next_arr.(!pref + i))
    done;
    ignore (Js.Unsafe.meth_call arr_js "splice" args))

let update_text_path am d (path : string array) (next_str : string) =
  let js_path = Js.array (Array.map Js.string path) in
  ignore
    (Js.Unsafe.meth_call am "updateText"
       [| d; Js.Unsafe.inject js_path; Js.Unsafe.inject (Js.string next_str) |])

let hydrate_in_change d (doc : Doc.t) =
  let raw = json_parse (Codec.to_string doc) in
  Js.Unsafe.set d (Js.string "schema_version")
    (Js.Unsafe.get raw (Js.string "schema_version"));
  Js.Unsafe.set d (Js.string "settings")
    (Js.Unsafe.get raw (Js.string "settings"));
  Js.Unsafe.set d (Js.string "pomo")
    (Js.Unsafe.get raw (Js.string "pomo"));
  Js.Unsafe.set d (Js.string "pages") (Js.Unsafe.get raw (Js.string "pages"));
  Js.Unsafe.set d (Js.string "blocks") (Js.Unsafe.get raw (Js.string "blocks"))

let hydrate_handle (h : doc_handle) (doc : Doc.t) =
  let cb = Js.wrap_callback (fun d -> hydrate_in_change d doc) in
  ignore (Js.Unsafe.meth_call h "change" [| Js.Unsafe.inject cb |])

(* O(1) fast path for live text editing: updates ONLY the single edited block
   in Automerge without iterating the 20k-block map! *)
let commit_block_content_update ~(block_id : string) ~(content : string)
    ~(updated_at : float) (h : doc_handle) =
  let am = automerge_api () in
  let cb =
    Js.wrap_callback (fun d ->
        let blocks_js = Js.Unsafe.get d (Js.string "blocks") in
        if Js.Optdef.test blocks_js then
          let blk_js = Js.Unsafe.get blocks_js (Js.string block_id) in
          if Js.Optdef.test blk_js then (
            update_text_path am d [| "blocks"; block_id; "content" |] content;
            Js.Unsafe.set blk_js (Js.string "updated_at")
              (Js.Unsafe.inject updated_at)))
  in
  ignore (Js.Unsafe.meth_call h "change" [| Js.Unsafe.inject cb |])

(* O(1) fast path for synced Pomodoro timer state transitions (play/pause/reset/etc.) *)
let commit_pomo_update ~(pomo : Doc.pomo_state) (h : doc_handle) =
  let raw_pomo = json_parse (Yojson.Safe.to_string (Codec.json_of_pomo_state pomo)) in
  let cb =
    Js.wrap_callback (fun d ->
        Js.Unsafe.set d (Js.string "pomo") raw_pomo)
  in
  ignore (Js.Unsafe.meth_call h "change" [| Js.Unsafe.inject cb |])

(* Apply fine-grained CRDT mutations from [prev] -> [next] inside one atomic
   Automerge change transaction. *)
let commit_doc_diff ~(prev : Doc.t) ~(next : Doc.t) (h : doc_handle) =
  if prev == next then ()
  else
    let am = automerge_api () in
    let cb =
      Js.wrap_callback (fun d ->
          let pages_js = Js.Unsafe.get d (Js.string "pages") in
          let blocks_js = Js.Unsafe.get d (Js.string "blocks") in
          if not (Js.Optdef.test pages_js && Js.Optdef.test blocks_js) then
            hydrate_in_change d next
          else (
            (* 1. Schema version, settings & synced Pomodoro timer *)
            if prev.schema_version <> next.schema_version then
              Js.Unsafe.set d (Js.string "schema_version")
                (Js.Unsafe.inject next.schema_version);
            if prev.settings <> next.settings then
              Js.Unsafe.set d (Js.string "settings")
                (json_parse
                   (Yojson.Safe.to_string (Codec.json_of_settings next.settings)));
            if prev.pomo <> next.pomo then
              Js.Unsafe.set d (Js.string "pomo")
                (json_parse
                   (Yojson.Safe.to_string (Codec.json_of_pomo_state next.pomo)));

            (* 2. Pages diff — short-circuit unchanged bindings before touching JS Proxy *)
            if prev.pages != next.pages then (
              Doc.StringMap.iter
                (fun pid _ ->
                  if not (Doc.StringMap.mem pid next.pages) then
                    Js.Unsafe.delete pages_js (Js.string pid))
                prev.pages;
              Doc.StringMap.iter
                (fun pid (np : Doc.page) ->
                  match Doc.StringMap.find_opt pid prev.pages with
                  | Some pp when pp == np -> ()
                  | Some pp ->
                      let existing_js = Js.Unsafe.get pages_js (Js.string pid) in
                      if Js.Optdef.test existing_js then (
                        if pp.title <> np.title then
                          update_text_path am d [| "pages"; pid; "title" |] np.title;
                        if pp.pinned <> np.pinned then
                          Js.Unsafe.set existing_js (Js.string "pinned")
                            (Js.Unsafe.inject (Js.bool np.pinned));
                        if pp.kind <> np.kind then
                          Js.Unsafe.set existing_js (Js.string "kind")
                            (json_parse
                               (Yojson.Safe.to_string (Codec.json_of_page_kind np.kind)));
                        if pp.children <> np.children then
                          let ch_js = Js.Unsafe.get existing_js (Js.string "children") in
                          splice_string_list ch_js np.children)
                      else
                        Js.Unsafe.set pages_js (Js.string pid)
                          (json_parse
                             (Yojson.Safe.to_string (Codec.json_of_page np)))
                  | None ->
                      Js.Unsafe.set pages_js (Js.string pid)
                        (json_parse
                           (Yojson.Safe.to_string (Codec.json_of_page np))))
                next.pages);

            (* 3. Blocks diff — short-circuit unchanged bindings before touching JS Proxy *)
            if prev.blocks != next.blocks then (
              Doc.StringMap.iter
                (fun bid _ ->
                  if not (Doc.StringMap.mem bid next.blocks) then
                    Js.Unsafe.delete blocks_js (Js.string bid))
                prev.blocks;
              Doc.StringMap.iter
                (fun bid (nb : Doc.block) ->
                  match Doc.StringMap.find_opt bid prev.blocks with
                  | Some pb when pb == nb -> ()
                  | Some pb ->
                      let existing_js = Js.Unsafe.get blocks_js (Js.string bid) in
                      if Js.Optdef.test existing_js then (
                        if pb.content <> nb.content then
                          update_text_path am d [| "blocks"; bid; "content" |]
                            nb.content;
                        if pb.children <> nb.children then (
                          let ch_js = Js.Unsafe.get existing_js (Js.string "children") in
                          splice_string_list ch_js nb.children);
                        if pb.collapsed <> nb.collapsed then
                          Js.Unsafe.set existing_js (Js.string "collapsed")
                            (Js.Unsafe.inject (Js.bool nb.collapsed));
                        if pb.archived <> nb.archived then
                          Js.Unsafe.set existing_js (Js.string "archived")
                            (Js.Unsafe.inject (Js.bool nb.archived));
                        if pb.snoozed_until <> nb.snoozed_until then
                          Js.Unsafe.set existing_js (Js.string "snoozed_until")
                            (match nb.snoozed_until with
                            | Some ts -> Js.Unsafe.inject ts
                            | None -> Js.Unsafe.inject Js.null);
                        if pb.pomo_done <> nb.pomo_done then
                          Js.Unsafe.set existing_js (Js.string "pomo_done")
                            (Js.Unsafe.inject nb.pomo_done);
                        if pb.updated_at <> nb.updated_at then
                          Js.Unsafe.set existing_js (Js.string "updated_at")
                            (Js.Unsafe.inject nb.updated_at))
                      else
                        Js.Unsafe.set blocks_js (Js.string bid)
                          (json_parse
                             (Yojson.Safe.to_string (Codec.json_of_block nb)))
                  | None ->
                      Js.Unsafe.set blocks_js (Js.string bid)
                        (json_parse
                           (Yojson.Safe.to_string (Codec.json_of_block nb))))
                next.blocks)))
    in
    ignore (Js.Unsafe.meth_call h "change" [| Js.Unsafe.inject cb |])
