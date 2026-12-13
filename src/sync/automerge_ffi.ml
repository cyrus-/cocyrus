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
    ?(completed_at : float option option) ~(updated_at : float) (h : doc_handle)
    =
  let am = automerge_api () in
  let cb =
    Js.wrap_callback (fun d ->
        let blocks_js = Js.Unsafe.get d (Js.string "blocks") in
        if Js.Optdef.test blocks_js then
          let blk_js = Js.Unsafe.get blocks_js (Js.string block_id) in
          if Js.Optdef.test blk_js then (
            update_text_path am d [| "blocks"; block_id; "content" |] content;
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
          (json_parse (Yojson.Safe.to_string (Codec.json_of_page np)))
  | None, Some np ->
      Js.Unsafe.set pages_js (Js.string pid)
        (json_parse (Yojson.Safe.to_string (Codec.json_of_page np)))
  | None, None -> ()

let apply_block_diff am d blocks_js bid (pb_opt : Doc.block option)
    (nb_opt : Doc.block option) =
  match (pb_opt, nb_opt) with
  | Some pb, Some nb when pb == nb -> ()
  | Some _, None -> Js.Unsafe.delete blocks_js (Js.string bid)
  | Some pb, Some nb ->
      let existing_js = Js.Unsafe.get blocks_js (Js.string bid) in
      if Js.Optdef.test existing_js then (
        if pb.content <> nb.content then
          update_text_path am d [| "blocks"; bid; "content" |] nb.content;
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
                (json_parse (Yojson.Safe.to_string (Codec.json_of_mail_meta m)))
          | None -> Js.Unsafe.delete existing_js (Js.string "mail")))
      else
        Js.Unsafe.set blocks_js (Js.string bid)
          (json_parse (Yojson.Safe.to_string (Codec.json_of_block nb)))
  | None, Some nb ->
      Js.Unsafe.set blocks_js (Js.string bid)
        (json_parse (Yojson.Safe.to_string (Codec.json_of_block nb)))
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
