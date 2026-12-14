(* cocyrus-specific Automerge glue: the Doc schema <-> Automerge document mapping
   (hydration, canonicalization, fine-grained diff commits). Used identically in
   the browser app (src/web/) and the Node daemon (src/daemon/). The generic
   Repo / handle / text & list-splice bindings live in cycommon
   (vendor/cycommon/src/automerge). *)

open Js_of_ocaml
open Cocyrus_core
include Cycommon_automerge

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

(* Wrap immutable string values in Automerge.RawString (single scalar CRDT op
   instead of one op per UTF-8 character). JSON.stringify unwraps RawString
   transparently back to plain strings, keeping Codec.of_string 100% compatible
   while cutting Automerge WASM memory by ~5-10x for email bodies & metadata. *)
let raw_string am (s : string) : Js.Unsafe.any =
  let ctor = Js.Unsafe.get am (Js.string "RawString") in
  if Js.Optdef.test ctor then
    Js.Unsafe.new_obj ctor [| Js.Unsafe.inject (Js.string s) |]
  else Js.Unsafe.inject (Js.string s)

let is_raw_string am (v : Js.Unsafe.any) : bool =
  let fn = Js.Unsafe.get am (Js.string "isRawString") in
  if Js.Optdef.test fn then
    Js.to_bool (Js.Unsafe.meth_call am "isRawString" [| v |])
  else false

let rec wrap_strings_as_raw am (v : Js.Unsafe.any) : Js.Unsafe.any =
  let ty = Js.to_string (Js.typeof v) in
  if ty = "string" then
    let ctor = Js.Unsafe.get am (Js.string "RawString") in
    if Js.Optdef.test ctor then Js.Unsafe.new_obj ctor [| v |] else v
  else if ty = "object" && Js.Opt.test (Js.Opt.return v) && v != Js.Unsafe.inject Js.null
  then
    let is_arr =
      Js.to_bool
        (Js.Unsafe.meth_call
           (Js.Unsafe.get Js.Unsafe.global (Js.string "Array"))
           "isArray" [| v |])
    in
    if is_arr then (
      let len : int = Js.Unsafe.get v (Js.string "length") in
      for i = 0 to len - 1 do
        Js.Unsafe.set v i (wrap_strings_as_raw am (Js.Unsafe.get v i))
      done;
      v)
    else (
      let keys =
        Js.Unsafe.meth_call
          (Js.Unsafe.get Js.Unsafe.global (Js.string "Object"))
          "keys" [| v |]
      in
      let len : int = Js.Unsafe.get keys (Js.string "length") in
      for i = 0 to len - 1 do
        let k : Js.js_string Js.t = Js.Unsafe.get keys i in
        Js.Unsafe.set v k (wrap_strings_as_raw am (Js.Unsafe.get v k))
      done;
      v)
  else v

let prepare_page_js am (page_js : Js.Unsafe.any) : Js.Unsafe.any =
  let id_v = Js.Unsafe.get page_js (Js.string "id") in
  if Js.to_string (Js.typeof id_v) = "string" then
    Js.Unsafe.set page_js (Js.string "id") (wrap_strings_as_raw am id_v);
  page_js

let prepare_block_js am (blk_js : Js.Unsafe.any) : Js.Unsafe.any =
  let id_v = Js.Unsafe.get blk_js (Js.string "id") in
  if Js.to_string (Js.typeof id_v) = "string" then
    Js.Unsafe.set blk_js (Js.string "id") (wrap_strings_as_raw am id_v);
  let mail_v = Js.Unsafe.get blk_js (Js.string "mail") in
  if Js.Optdef.test mail_v && mail_v != Js.Unsafe.inject Js.null then (
    let kind_v = Js.Unsafe.get mail_v (Js.string "kind") in
    let is_msg =
      Js.to_string (Js.typeof kind_v) = "string"
      && Js.to_string (Js.Unsafe.coerce kind_v) = "message"
    in
    ignore (wrap_strings_as_raw am mail_v);
    if is_msg then
      let content_v = Js.Unsafe.get blk_js (Js.string "content") in
      if Js.to_string (Js.typeof content_v) = "string" then
        Js.Unsafe.set blk_js (Js.string "content")
          (wrap_strings_as_raw am content_v));
  blk_js

let hydrate_in_change d (doc : Doc.t) =
  let am = automerge_api () in
  let raw = json_parse (Codec.to_string doc) in
  let pages_raw = Js.Unsafe.get raw (Js.string "pages") in
  if Js.Optdef.test pages_raw then (
    let keys =
      Js.Unsafe.meth_call
        (Js.Unsafe.get Js.Unsafe.global (Js.string "Object"))
        "keys" [| pages_raw |]
    in
    let len : int = Js.Unsafe.get keys (Js.string "length") in
    for i = 0 to len - 1 do
      let k : Js.js_string Js.t = Js.Unsafe.get keys i in
      ignore (prepare_page_js am (Js.Unsafe.get pages_raw k))
    done);
  let blocks_raw = Js.Unsafe.get raw (Js.string "blocks") in
  if Js.Optdef.test blocks_raw then (
    let keys =
      Js.Unsafe.meth_call
        (Js.Unsafe.get Js.Unsafe.global (Js.string "Object"))
        "keys" [| blocks_raw |]
    in
    let len : int = Js.Unsafe.get keys (Js.string "length") in
    for i = 0 to len - 1 do
      let k : Js.js_string Js.t = Js.Unsafe.get keys i in
      ignore (prepare_block_js am (Js.Unsafe.get blocks_raw k))
    done);
  Js.Unsafe.set d (Js.string "schema_version")
    (Js.Unsafe.get raw (Js.string "schema_version"));
  Js.Unsafe.set d (Js.string "settings")
    (Js.Unsafe.get raw (Js.string "settings"));
  Js.Unsafe.set d (Js.string "pomo")
    (Js.Unsafe.get raw (Js.string "pomo"));
  Js.Unsafe.set d (Js.string "pages") pages_raw;
  Js.Unsafe.set d (Js.string "blocks") blocks_raw

let hydrate_handle (h : doc_handle) (doc : Doc.t) =
  let cb = Js.wrap_callback (fun d -> hydrate_in_change d doc) in
  ignore (Js.Unsafe.meth_call h "change" [| Js.Unsafe.inject cb |])

(* O(1) fast path for live text editing: updates ONLY the single edited block
   in Automerge without iterating the 20k-block map! *)
let commit_block_content_update ~(block_id : string) ~(content : string)
    ?(completed_at : float option option) ~(updated_at : float) (h : doc_handle)
    =
  let am = automerge_api () in
  let cb =
    Js.wrap_callback (fun d ->
        let blocks_js = Js.Unsafe.get d (Js.string "blocks") in
        if Js.Optdef.test blocks_js then
          let blk_js = Js.Unsafe.get blocks_js (Js.string block_id) in
          if Js.Optdef.test blk_js then (
            let cur_content = Js.Unsafe.get blk_js (Js.string "content") in
            if is_raw_string am cur_content then
              Js.Unsafe.set blk_js (Js.string "content") (raw_string am content)
            else update_text_path am d [| "blocks"; block_id; "content" |] content;
            (match completed_at with
            | Some (Some ts) ->
                Js.Unsafe.set blk_js (Js.string "completed_at")
                  (Js.Unsafe.inject ts)
            | Some None ->
                Js.Unsafe.set blk_js (Js.string "completed_at")
                  (Js.Unsafe.inject Js.null)
            | None -> ());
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

let apply_page_diff am d pages_js pid (pp_opt : Doc.page option)
    (np_opt : Doc.page option) =
  match (pp_opt, np_opt) with
  | Some pp, Some np when pp == np -> ()
  | Some _, None -> Js.Unsafe.delete pages_js (Js.string pid)
  | Some pp, Some np ->
      let existing_js = Js.Unsafe.get pages_js (Js.string pid) in
      if Js.Optdef.test existing_js then (
        if pp.title <> np.title then
          update_text_path am d [| "pages"; pid; "title" |] np.title;
        if pp.pinned <> np.pinned then
          Js.Unsafe.set existing_js (Js.string "pinned")
            (Js.Unsafe.inject (Js.bool np.pinned));
        if pp.kind <> np.kind then
          Js.Unsafe.set existing_js (Js.string "kind")
            (json_parse (Yojson.Safe.to_string (Codec.json_of_page_kind np.kind)));
        if pp.children <> np.children then
          let ch_js = Js.Unsafe.get existing_js (Js.string "children") in
          splice_string_list ch_js np.children)
      else
        Js.Unsafe.set pages_js (Js.string pid)
          (prepare_page_js am
             (json_parse (Yojson.Safe.to_string (Codec.json_of_page np))))
  | None, Some np ->
      Js.Unsafe.set pages_js (Js.string pid)
        (prepare_page_js am
           (json_parse (Yojson.Safe.to_string (Codec.json_of_page np))))
  | None, None -> ()

let apply_block_diff am d blocks_js bid (pb_opt : Doc.block option)
    (nb_opt : Doc.block option) =
  match (pb_opt, nb_opt) with
  | Some pb, Some nb when pb == nb -> ()
  | Some _, None -> Js.Unsafe.delete blocks_js (Js.string bid)
  | Some pb, Some nb ->
      let existing_js = Js.Unsafe.get blocks_js (Js.string bid) in
      if Js.Optdef.test existing_js then (
        if pb.content <> nb.content then (
          let cur_content = Js.Unsafe.get existing_js (Js.string "content") in
          let use_raw =
            is_raw_string am cur_content
            ||
            match nb.mail with
            | Some { kind = Doc.Mail_message; _ } -> true
            | _ -> false
          in
          if use_raw then
            Js.Unsafe.set existing_js (Js.string "content")
              (raw_string am nb.content)
          else update_text_path am d [| "blocks"; bid; "content" |] nb.content);
        if pb.children <> nb.children then (
          let ch_js = Js.Unsafe.get existing_js (Js.string "children") in
          splice_string_list ch_js nb.children);
        if pb.collapsed <> nb.collapsed then
          Js.Unsafe.set existing_js (Js.string "collapsed")
            (Js.Unsafe.inject (Js.bool nb.collapsed));
        if pb.archived <> nb.archived then
          Js.Unsafe.set existing_js (Js.string "archived")
            (Js.Unsafe.inject (Js.bool nb.archived));
        if pb.archived_at <> nb.archived_at then
          Js.Unsafe.set existing_js (Js.string "archived_at")
            (match nb.archived_at with
            | Some ts -> Js.Unsafe.inject ts
            | None -> Js.Unsafe.inject Js.null);
        if pb.completed_at <> nb.completed_at then
          Js.Unsafe.set existing_js (Js.string "completed_at")
            (match nb.completed_at with
            | Some ts -> Js.Unsafe.inject ts
            | None -> Js.Unsafe.inject Js.null);
        if pb.snoozed_until <> nb.snoozed_until then
          Js.Unsafe.set existing_js (Js.string "snoozed_until")
            (match nb.snoozed_until with
            | Some ts -> Js.Unsafe.inject ts
            | None -> Js.Unsafe.inject Js.null);
        if pb.pomo_done <> nb.pomo_done then
          Js.Unsafe.set existing_js (Js.string "pomo_done")
            (Js.Unsafe.inject nb.pomo_done);
        if pb.created_at <> nb.created_at then
          Js.Unsafe.set existing_js (Js.string "created_at")
            (Js.Unsafe.inject nb.created_at);
        if pb.updated_at <> nb.updated_at then
          Js.Unsafe.set existing_js (Js.string "updated_at")
            (Js.Unsafe.inject nb.updated_at);
        if pb.mail <> nb.mail then (
          match nb.mail with
          | Some m ->
              Js.Unsafe.set existing_js (Js.string "mail")
                (wrap_strings_as_raw am
                   (json_parse (Yojson.Safe.to_string (Codec.json_of_mail_meta m))))
          | None -> Js.Unsafe.delete existing_js (Js.string "mail")))
      else
        Js.Unsafe.set blocks_js (Js.string bid)
          (prepare_block_js am
             (json_parse (Yojson.Safe.to_string (Codec.json_of_block nb))))
  | None, Some nb ->
      Js.Unsafe.set blocks_js (Js.string bid)
        (prepare_block_js am
           (json_parse (Yojson.Safe.to_string (Codec.json_of_block nb))))
  | None, None -> ()

(* O(1) targeted CRDT diff for single structural edits (Enter / Split / Toggle /
   Archive): diffs ONLY the 1-3 known touched page/block IDs without scanning
   the 20k-block map! *)
let commit_targeted_diff ~(prev : Doc.t) ~(next : Doc.t)
    ~(page_ids : string list) ~(block_ids : string list) (h : doc_handle) =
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
            let seen_p = Hashtbl.create 4 in
            List.iter
              (fun pid ->
                if not (Hashtbl.mem seen_p pid) then (
                  Hashtbl.replace seen_p pid ();
                  apply_page_diff am d pages_js pid
                    (Doc.StringMap.find_opt pid prev.pages)
                    (Doc.StringMap.find_opt pid next.pages)))
              page_ids;
            let seen_b = Hashtbl.create 8 in
            List.iter
              (fun bid ->
                if not (Hashtbl.mem seen_b bid) then (
                  Hashtbl.replace seen_b bid ();
                  apply_block_diff am d blocks_js bid
                    (Doc.StringMap.find_opt bid prev.blocks)
                    (Doc.StringMap.find_opt bid next.blocks)))
              block_ids))
    in
    ignore (Js.Unsafe.meth_call h "change" [| Js.Unsafe.inject cb |])

(* Apply fine-grained CRDT mutations from [prev] -> [next] inside one atomic
   Automerge change transaction. Uses single-pass StringMap.merge (O(N)) rather
   than nested iter+find_opt (O(N log N)). *)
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

            (* 2. Pages diff — single linear pass, physical-eq short-circuit *)
            if prev.pages != next.pages then
              ignore
                (Doc.StringMap.merge
                   (fun pid pp np ->
                     apply_page_diff am d pages_js pid pp np;
                     None)
                   prev.pages next.pages);

            (* 3. Blocks diff — single linear pass, physical-eq short-circuit *)
            if prev.blocks != next.blocks then
              ignore
                (Doc.StringMap.merge
                   (fun bid pb nb ->
                     apply_block_diff am d blocks_js bid pb nb;
                     None)
                   prev.blocks next.blocks)))
    in
    ignore (Js.Unsafe.meth_call h "change" [| Js.Unsafe.inject cb |])

(* Flush all pending throttled Automerge document saves to storage before exit. *)
let repo_flush (r : repo) ~(on_done : unit -> unit) ~(on_err : string -> unit) :
    unit =
  let fn = Js.Unsafe.get r (Js.string "flush") in
  if Js.Optdef.test fn then
    let p = Js.Unsafe.meth_call r "flush" [||] in
    promise_then p ~on_ok:(fun _ -> on_done ()) ~on_err
  else on_done ()
