(* Pure document mutations and outliner tree operations.

   Every mutation takes a Doc.t and returns an updated Doc.t (plus optional
   focus instruction for the UI). This separation keeps the tree logic 100%
   testable in native OCaml and isolates the exact boundary that Phase 2
   Automerge CRDT operations will hook into. *)

open Doc

type focus_hint = {
  block_id : block_id;
  caret : [ `Start | `End | `Pos of int ];
}

let list_index_of x xs =
  let rec go i = function
    | [] -> None
    | y :: tl -> if y = x then Some i else go (i + 1) tl
  in
  go 0 xs

let list_insert_at idx x xs =
  let rec go i = function
    | [] -> [ x ]
    | hd :: tl as l -> if i <= 0 then x :: l else hd :: go (i - 1) tl
  in
  go idx xs

let list_remove x xs = List.filter (fun y -> y <> x) xs

let put_block doc (blk : block) =
  Doc.record_dirty_block blk.id;
  let prev_opt = get_block doc blk.id in
  let next_doc = { doc with blocks = StringMap.add blk.id blk doc.blocks } in
  (match prev_opt with
  | Some prev_b when prev_b.children == blk.children ->
      Doc.carry_parent_index ~prev_doc:doc ~next_doc ()
  | _ ->
      let add_links =
        List.map (fun cid -> (cid, Block_parent blk.id)) blk.children
      in
      Doc.carry_parent_index ~prev_doc:doc ~next_doc ~add_links ());
  let old_c = Option.map (fun (b : block) -> b.content) prev_opt in
  Doc.carry_link_index ~prev_doc:doc ~next_doc
    ~updated:[ (blk.id, old_c, Some blk.content) ] ();
  next_doc

let put_page doc (page : page) =
  Doc.record_dirty_page page.id;
  let next_doc = { doc with pages = StringMap.add page.id page doc.pages } in
  (match get_page doc page.id with
  | Some prev_p when prev_p.children == page.children ->
      Doc.carry_parent_index ~prev_doc:doc ~next_doc ()
  | _ ->
      let add_links =
        List.map (fun cid -> (cid, Page_root page.id)) page.children
      in
      Doc.carry_parent_index ~prev_doc:doc ~next_doc ~add_links ());
  Doc.carry_link_index ~prev_doc:doc ~next_doc ();
  next_doc

let remove_blocks doc (ids : block_id list) =
  match ids with
  | [] -> doc
  | _ ->
      List.iter Doc.record_dirty_block ids;
      let updated =
        List.filter_map
          (fun bid ->
            match get_block doc bid with
            | Some b -> Some (bid, Some b.content, None)
            | None -> None)
          ids
      in
      let next_doc =
        List.fold_left
          (fun d bid -> { d with blocks = StringMap.remove bid d.blocks })
          doc ids
      in
      Doc.carry_parent_index ~prev_doc:doc ~next_doc ~remove_ids:ids ();
      Doc.carry_link_index ~prev_doc:doc ~next_doc ~updated ();
      next_doc

let list_replace_children doc parent new_children =
  match parent with
  | Page_root pid -> (
      match get_page doc pid with
      | None -> doc
      | Some p -> put_page doc { p with children = new_children })
  | Block_parent bid -> (
      match get_block doc bid with
      | None -> doc
      | Some b -> put_block doc { b with children = new_children })

let get_children doc = function
  | Page_root pid -> (
      match get_page doc pid with Some p -> p.children | None -> [])
  | Block_parent bid -> (
      match get_block doc bid with Some b -> b.children | None -> [])

let is_done_content s =
  match (Syntax.parse_block_meta s).todo with
  | Some (Syntax.Done, _) -> true
  | _ -> false

let next_completed_at ~now ~old_content ~new_content prev =
  match (is_done_content old_content, is_done_content new_content) with
  | false, true -> Some now
  | true, false -> None
  | true, true -> (match prev with Some _ -> prev | None -> Some now)
  | false, false -> prev

let make_block ~now ?(id = Id.fresh ()) ?(collapsed = false) ?(archived = false)
    ?(archived_at = None) ?completed_at ?(snoozed_until = None) ?(pomo_done = 0)
    ?(children = []) ?(mail = None) content =
  let completed_at =
    match completed_at with
    | Some c -> c
    | None -> if is_done_content content then Some now else None
  in
  let archived_at =
    match archived_at with
    | Some _ as a -> a
    | None -> if archived then Some now else None
  in
  {
    id;
    content;
    children;
    collapsed;
    archived;
    archived_at;
    completed_at;
    snoozed_until;
    pomo_done;
    created_at = now;
    updated_at = now;
    mail;
  }

(* Ensure the special Inbox page (p:inbox) exists without adding a blank placeholder block. *)
let ensure_inbox_page ~now doc =
  match get_page doc inbox_page_id with
  | Some p -> (doc, p)
  | None ->
      let page =
        {
          id = inbox_page_id;
          title = inbox_page_title;
          kind = Normal;
          children = [];
          pinned = false;
          created_at = now;
        }
      in
      (put_page doc page, page)

let set_block_mail ~now doc bid mail_opt =
  match get_block doc bid with
  | None -> doc
  | Some blk ->
      if blk.mail = mail_opt then doc
      else put_block doc { blk with mail = mail_opt; updated_at = now }

let set_mail_unread ~now doc bid unread =
  match get_block doc bid with
  | Some ({ mail = Some m; _ } as blk) when m.unread <> unread ->
      put_block doc { blk with mail = Some { m with unread }; updated_at = now }
  | _ -> doc

(* Ensure a named page exists; create with one empty block if missing *)
let ensure_page ~now ?(kind = Normal) ?(pinned = false) doc title =
  let title = String.trim title in
  match find_page_by_title doc title with
  | Some p -> (doc, p)
  | None ->
      let pid = Id.page_id_of_title title in
      let pid =
        if StringMap.mem pid doc.pages then pid ^ "-" ^ Id.fresh ~prefix:"p" ()
        else pid
      in
      let first_blk = make_block ~now "" in
      let page =
        {
          id = pid;
          title;
          kind;
          children = [ first_blk.id ];
          pinned;
          created_at = now;
        }
      in
      let doc = put_block doc first_blk in
      let doc = put_page doc page in
      (doc, page)

(* Deep clone a list of root block IDs with fresh IDs *)
let clone_blocks ~now doc src_ids =
  let rec clone_one acc_doc bid =
    match get_block acc_doc bid with
    | None -> (acc_doc, None)
    | Some src ->
        let acc_doc, new_children = clone_list acc_doc src.children in
        let fresh_blk =
          make_block ~now ~collapsed:src.collapsed ~pomo_done:0 ~children:new_children
            src.content
        in
        (put_block acc_doc fresh_blk, Some fresh_blk.id)
  and clone_list acc_doc ids =
    let acc_doc, rev_ids =
      List.fold_left
        (fun (d, acc) bid ->
          let d, maybe_id = clone_one d bid in
          match maybe_id with Some id -> (d, id :: acc) | None -> (d, acc))
        (acc_doc, []) ids
    in
    (acc_doc, List.rev rev_ids)
  in
  clone_list doc src_ids

(* Apply a template page to a target page.
   If the target page only has a single empty block, replace it cleanly;
   otherwise append cloned template blocks at the bottom of the target page. *)
let apply_template ~now doc ~template_id ~target_page_id =
  match (get_page doc template_id, get_page doc target_page_id) with
  | Some tmpl, Some target when tmpl.children <> [] ->
      let doc, cloned_ids = clone_blocks ~now doc tmpl.children in
      let is_trivially_empty =
        match target.children with
        | [] -> true
        | [ single_id ] -> (
            match get_block doc single_id with
            | Some b -> String.trim b.content = "" && b.children = []
            | None -> true)
        | _ -> false
      in
      let doc, final_children =
        if is_trivially_empty then
          let doc = remove_blocks doc target.children in
          (doc, cloned_ids)
        else (doc, target.children @ cloned_ids)
      in
      Doc.record_dirty_overflow ();
      let doc = put_page doc { target with children = final_children } in
      (doc, List.nth_opt cloned_ids 0)
  | _ -> (doc, None)

(* Ensure a daily note for [date] exists. By default creates a clean blank page
   so the user starts their day explicitly via the Start Day action. *)
let ensure_daily_page ~now ?(apply_daily_template = false) doc (date : Date.t) =
  let iso = Date.to_iso date in
  let pid = Id.daily_page_id iso in
  match get_page doc pid with
  | Some p -> (doc, p)
  | None ->
      let first_blk = make_block ~now "" in
      let page =
        {
          id = pid;
          title = Date.format_long date;
          kind = Daily iso;
          children = [ first_blk.id ];
          pinned = false;
          created_at = now;
        }
      in
      let doc = put_block doc first_blk in
      let doc = put_page doc page in
      let doc =
        if apply_daily_template then
          let d, _ =
            apply_template ~now doc ~template_id:doc.settings.daily_template_id
              ~target_page_id:pid
          in
          d
        else doc
      in
      let page = Option.get (get_page doc pid) in
      (doc, page)

let update_block_content ~now doc block_id content =
  match get_block doc block_id with
  | None -> doc
  | Some b ->
      if b.content = content then doc
      else
        let completed_at =
          next_completed_at ~now ~old_content:b.content ~new_content:content
            b.completed_at
        in
        put_block doc { b with content; completed_at; updated_at = now }

let toggle_collapse doc block_id =
  match get_block doc block_id with
  | None -> doc
  | Some b ->
      if b.children = [] then doc
      else put_block doc { b with collapsed = not b.collapsed }

let toggle_archive ~now doc block_id =
  match get_block doc block_id with
  | None -> doc
  | Some b ->
      let target =
        match resolved_ref_block doc b with Some t -> t | None -> b
      in
      let next_archived = not target.archived in
      let next_content =
        if next_archived then Syntax.remove_tag ~tag:"today" target.content
        else target.content
      in
      put_block doc
        {
          target with
          content = next_content;
          archived = next_archived;
          archived_at = (if next_archived then Some now else None);
          snoozed_until = (if next_archived then None else target.snoozed_until);
          updated_at = now;
        }

let set_archived ~now ~archived doc block_ids =
  List.fold_left
    (fun acc bid ->
      match get_block acc bid with
      | None -> acc
      | Some b ->
          let target =
            match resolved_ref_block acc b with Some t -> t | None -> b
          in
          if target.archived = archived then acc
          else
            let next_content =
              if archived then Syntax.remove_tag ~tag:"today" target.content
              else target.content
            in
            put_block acc
              {
                target with
                content = next_content;
                archived;
                archived_at = (if archived then Some now else None);
                snoozed_until = (if archived then None else target.snoozed_until);
                updated_at = now;
              })
    doc block_ids

let set_snoozed ~now ~(until : float option) doc block_ids =
  List.fold_left
    (fun acc bid ->
      match get_block acc bid with
      | None -> acc
      | Some b ->
          let target =
            match resolved_ref_block acc b with Some t -> t | None -> b
          in
          if target.snoozed_until = until then acc
          else
            put_block acc
              { target with snoozed_until = until; updated_at = now })
    doc block_ids

let wake_expired_snoozes ~now doc =
  let woke = ref 0 in
  let blocks =
    StringMap.map
      (fun (b : block) ->
        match b.snoozed_until with
        | Some ts when ts <= now ->
            incr woke;
            { b with snoozed_until = None; updated_at = now }
        | _ -> b)
      doc.blocks
  in
  if !woke = 0 then (doc, 0)
  else (
    Doc.record_dirty_overflow ();
    let next_doc = { doc with blocks } in
    Doc.carry_parent_index ~prev_doc:doc ~next_doc ();
    Doc.carry_link_index ~prev_doc:doc ~next_doc ();
    (next_doc, !woke))

let toggle_todo ~now doc block_id =
  match get_block doc block_id with
  | None -> doc
  | Some b ->
      (* If this block is a pure ((block_id)) reference, toggle the referenced block! *)
      let target =
        match resolved_ref_block doc b with Some t -> t | None -> b
      in
      let next_content = Syntax.toggle_todo target.content in
      let completed_at =
        next_completed_at ~now ~old_content:target.content
          ~new_content:next_content target.completed_at
      in
      put_block doc
        { target with content = next_content; completed_at; updated_at = now }

let set_todo_done ~now doc block_id =
  match get_block doc block_id with
  | None -> doc
  | Some b ->
      let target =
        match resolved_ref_block doc b with Some t -> t | None -> b
      in
      let next_content = Syntax.set_todo_state target.content Syntax.Done in
      let completed_at =
        next_completed_at ~now ~old_content:target.content
          ~new_content:next_content target.completed_at
      in
      put_block doc
        { target with content = next_content; completed_at; updated_at = now }

let add_pomo_to_block ~now ~minutes doc block_id =
  match get_block doc block_id with
  | None -> doc
  | Some b ->
      let next_content = Syntax.ensure_pomo ~minutes b.content in
      put_block doc { b with content = next_content; updated_at = now }

let increment_pomo_done ~now doc block_id =
  match get_block doc block_id with
  | None -> doc
  | Some b ->
      put_block doc { b with pomo_done = b.pomo_done + 1; updated_at = now }

let toggle_block_tag ~now ~tag doc block_id =
  match get_block doc block_id with
  | None -> doc
  | Some b ->
      let target =
        match resolved_ref_block doc b with Some t -> t | None -> b
      in
      let next_content = Syntax.toggle_tag ~tag target.content in
      put_block doc { target with content = next_content; updated_at = now }

type drop_placement =
  | Before
  | Inside
  | After

(* Drag-and-drop move: relocates [source_id] (with its entire subtree) before,
   inside (as first child), or after [target_id]. Cycle-safe and works across
   pages; guarantees the source page never ends up with zero blocks. *)
let move_block_to ~now doc ~source_id ~target_id ~placement =
  if source_id = target_id then doc
  else
    let src_subtree = subtree_ids doc [ source_id ] in
    if List.mem target_id src_subtree then doc
    else
      match (find_parent doc source_id, get_block doc source_id, get_block doc target_id) with
      | Some src_parent, Some src_blk, Some tgt_blk -> (
          (* Remove from old parent *)
          let src_siblings = get_children doc src_parent in
          let remaining_src = list_remove source_id src_siblings in
          let doc = list_replace_children doc src_parent remaining_src in
          (* Insert at new location *)
          let doc_opt =
            match placement with
            | Inside ->
                let tgt = Option.get (get_block doc target_id) in
                let updated_tgt =
                  {
                    tgt with
                    collapsed = false;
                    children = source_id :: list_remove source_id tgt.children;
                    updated_at = now;
                  }
                in
                Some (put_block doc updated_tgt)
            | Before | After -> (
                match find_parent doc target_id with
                | None -> None
                | Some tgt_parent -> (
                    let tgt_siblings = get_children doc tgt_parent in
                    match list_index_of target_id tgt_siblings with
                    | None -> None
                    | Some idx ->
                        let ins_idx =
                          match placement with Before -> idx | After -> idx + 1 | Inside -> idx
                        in
                        let new_siblings = list_insert_at ins_idx source_id tgt_siblings in
                        Some (list_replace_children doc tgt_parent new_siblings)))
          in
          match doc_opt with
          | None -> doc
          | Some doc ->
              let doc = put_block doc { src_blk with updated_at = now } in
              ignore tgt_blk;
              (* Ensure source page still has at least one root block if emptied *)
              match src_parent with
              | Page_root pid when get_children doc (Page_root pid) = [] ->
                  let fresh = make_block ~now "" in
                  let doc = put_block doc fresh in
                  list_replace_children doc (Page_root pid) [ fresh.id ]
              | _ -> doc)
      | _ -> doc

let toggle_pin_page doc page_id =
  match get_page doc page_id with
  | None -> doc
  | Some p -> put_page doc { p with pinned = not p.pinned }

let rename_page doc page_id new_title =
  let new_title = String.trim new_title in
  if new_title = "" then doc
  else
    match get_page doc page_id with
    | None -> doc
    | Some p -> put_page doc { p with title = new_title }

let update_settings doc settings =
  Doc.record_dirty_overflow ();
  let next_doc = { doc with settings } in
  Doc.carry_parent_index ~prev_doc:doc ~next_doc ();
  Doc.carry_link_index ~prev_doc:doc ~next_doc ();
  next_doc

(* Delete a block and all its descendants. If deleting leaves a page with 0
   blocks, inserts a fresh empty block so the page stays editable. *)
let delete_block ~now doc block_id =
  match find_parent doc block_id with
  | None -> (doc, None)
  | Some parent ->
      let siblings = get_children doc parent in
      let idx = Option.value (list_index_of block_id siblings) ~default:0 in
      let remaining = list_remove block_id siblings in
      let to_delete = subtree_ids doc [ block_id ] in
      let doc = remove_blocks doc to_delete in
      let doc = list_replace_children doc parent remaining in
      (* Ensure page root always has at least one block *)
      match parent with
      | Page_root pid when remaining = [] ->
          let fresh = make_block ~now "" in
          let doc = put_block doc fresh in
          let doc = list_replace_children doc (Page_root pid) [ fresh.id ] in
          (doc, Some { block_id = fresh.id; caret = `Start })
      | _ ->
          let next_focus =
            if idx > 0 then
              match List.nth_opt remaining (idx - 1) with
              | Some prev_id -> Some { block_id = prev_id; caret = `End }
              | None -> None
            else
              match remaining with
              | hd :: _ -> Some { block_id = hd; caret = `Start }
              | [] -> (
                  match parent with
                  | Block_parent pid -> Some { block_id = pid; caret = `End }
                  | Page_root _ -> None)
          in
          (doc, next_focus)

let first_child_is_todo doc (blk : block) =
  match blk.children with
  | cid :: _ -> (
      match get_block doc cid with
      | Some c -> Option.is_some (Syntax.parse_block_meta c.content).todo
      | None -> false)
  | [] -> false

let seed_sibling_content ~inherit_todo ~(ensure_query : string -> string)
    (raw_after : string) =
  let base =
    if inherit_todo && Option.is_none (Syntax.parse_block_meta raw_after).todo
    then "TODO " ^ raw_after
    else raw_after
  in
  ensure_query base

(* Raw-mode split at [caret_pos]:
   - If caret is at end AND block has visible children: insert first child.
   - If caret is at 0 AND text is non-empty: insert sibling BEFORE this block,
     keeping this block and all of its children intact, focus stays at start.
   - Otherwise: split text at caret_pos, create new sibling AFTER this block
     (inheriting TODO prefix if current block is TODO/DOING/DONE). *)
let split_block ~now ?(ensure_query = fun s -> s) doc ~block_id ~caret_pos =
  match (get_block doc block_id, find_parent doc block_id) with
  | Some blk, Some parent ->
      let len = String.length blk.content in
      let pos = max 0 (min len caret_pos) in
      let before = String.sub blk.content 0 pos in
      let after = String.sub blk.content pos (len - pos) in
      let is_todo = Option.is_some (Syntax.parse_block_meta blk.content).todo in
      if pos = len && blk.children <> [] && not blk.collapsed then
        let child_content = if first_child_is_todo doc blk then "TODO " else "" in
        let fresh = make_block ~now child_content in
        let updated_blk =
          { blk with children = fresh.id :: blk.children; updated_at = now }
        in
        let next_doc = put_block (put_block doc fresh) updated_blk in
        Doc.carry_parent_index ~prev_doc:doc ~next_doc
          ~add_links:[ (fresh.id, Block_parent block_id) ] ();
        let caret = if child_content = "" then `Start else `End in
        (next_doc, Some { block_id = fresh.id; caret })
      else if pos = 0 && len > 0 then
        (* Insert new sibling ABOVE, keeping current block and ALL subitems intact,
           and move focus straight into the new entry so the user can type right away *)
        let siblings = get_children doc parent in
        let idx = Option.value (list_index_of block_id siblings) ~default:0 in
        let above_content =
          seed_sibling_content ~inherit_todo:is_todo ~ensure_query ""
        in
        let caret = if is_todo then `Pos 5 else `Start in
        let fresh = make_block ~now above_content in
        let new_siblings = list_insert_at idx fresh.id siblings in
        let next_doc = put_block doc fresh in
        let next_doc = list_replace_children next_doc parent new_siblings in
        Doc.carry_parent_index ~prev_doc:doc ~next_doc
          ~add_links:[ (fresh.id, parent) ] ();
        (next_doc, Some { block_id = fresh.id; caret })
      else
        let siblings = get_children doc parent in
        let idx = Option.value (list_index_of block_id siblings) ~default:0 in
        let new_content =
          seed_sibling_content ~inherit_todo:is_todo ~ensure_query after
        in
        let caret =
          if is_todo && Option.is_none (Syntax.parse_block_meta after).todo then
            `Pos 5
          else `Start
        in
        let fresh = make_block ~now new_content in
        let updated_blk = { blk with content = before; updated_at = now } in
        let new_siblings = list_insert_at (idx + 1) fresh.id siblings in
        let next_doc = put_block (put_block doc updated_blk) fresh in
        let next_doc = list_replace_children next_doc parent new_siblings in
        Doc.carry_parent_index ~prev_doc:doc ~next_doc
          ~add_links:[ (fresh.id, parent) ] ();
        (next_doc, Some { block_id = fresh.id; caret })
  | _ -> (doc, None)

(* WYSIWYG split using explicit (before_content, after_content) strings so
   splitting preserves hidden metadata on the current block, inherits TODO on
   new siblings, guarantees query filter clauses stay satisfied, and keeps
   subitems attached to the original block when splitting at offset 0. *)
let split_block_explicit ~now ?(ensure_query = fun s -> s) ?(at_start = false)
    doc ~block_id ~before_content ~after_content =
  match (get_block doc block_id, find_parent doc block_id) with
  | Some blk, Some parent ->
      let is_todo = Option.is_some (Syntax.parse_block_meta blk.content).todo in
      if at_start then
        (* Caret at start of non-empty item: insert new sibling ABOVE while
           keeping [blk] and ALL of its subitems completely intact, and move
           focus straight into the newly inserted entry! *)
        let siblings = get_children doc parent in
        let idx = Option.value (list_index_of block_id siblings) ~default:0 in
        let above_content =
          seed_sibling_content ~inherit_todo:is_todo ~ensure_query ""
        in
        let fresh = make_block ~now above_content in
        let new_siblings = list_insert_at idx fresh.id siblings in
        let next_doc = put_block doc fresh in
        let next_doc = list_replace_children next_doc parent new_siblings in
        Doc.carry_parent_index ~prev_doc:doc ~next_doc
          ~add_links:[ (fresh.id, parent) ] ();
        (next_doc, Some { block_id = fresh.id; caret = `Start })
      else if String.trim after_content = "" && blk.children <> [] && not blk.collapsed
      then
        let child_content = if first_child_is_todo doc blk then "TODO " else "" in
        let fresh = make_block ~now child_content in
        let updated_blk =
          {
            blk with
            content = before_content;
            children = fresh.id :: blk.children;
            updated_at = now;
          }
        in
        let next_doc = put_block (put_block doc fresh) updated_blk in
        Doc.carry_parent_index ~prev_doc:doc ~next_doc
          ~add_links:[ (fresh.id, Block_parent block_id) ] ();
        (next_doc, Some { block_id = fresh.id; caret = `Start })
      else
        let siblings = get_children doc parent in
        let idx = Option.value (list_index_of block_id siblings) ~default:0 in
        let new_content =
          seed_sibling_content ~inherit_todo:is_todo ~ensure_query after_content
        in
        let fresh = make_block ~now new_content in
        let updated_blk = { blk with content = before_content; updated_at = now } in
        let new_siblings = list_insert_at (idx + 1) fresh.id siblings in
        let next_doc = put_block (put_block doc updated_blk) fresh in
        let next_doc = list_replace_children next_doc parent new_siblings in
        Doc.carry_parent_index ~prev_doc:doc ~next_doc
          ~add_links:[ (fresh.id, parent) ] ();
        (next_doc, Some { block_id = fresh.id; caret = `Start })
  | _ -> (doc, None)

(* Insert or focus an empty sibling block directly after [block_id] (used to
   place the caret cleanly below a filtered/transcluded query block). *)
let insert_or_focus_after_block ~now doc block_id =
  match find_parent doc block_id with
  | None -> (doc, None)
  | Some parent -> (
      let siblings = get_children doc parent in
      match list_index_of block_id siblings with
      | None -> (doc, None)
      | Some idx -> (
          let existing_empty_next =
            match List.nth_opt siblings (idx + 1) with
            | Some nid -> (
                match get_block doc nid with
                | Some nb when String.trim nb.content = "" -> Some nid
                | _ -> None)
            | None -> None
          in
          match existing_empty_next with
          | Some nid -> (doc, Some nid)
          | None ->
              let fresh = make_block ~now "" in
              let new_siblings = list_insert_at (idx + 1) fresh.id siblings in
              let next_doc = put_block doc fresh in
              let next_doc = list_replace_children next_doc parent new_siblings in
              Doc.carry_parent_index ~prev_doc:doc ~next_doc
                ~add_links:[ (fresh.id, parent) ] ();
              (next_doc, Some fresh.id)))

(* Add a new block at the end of a page or zoom root *)
let append_block_to_page ~now ?(content = "") doc ~page_id ~zoom_block_id =
  let parent =
    match zoom_block_id with
    | Some zid -> Block_parent zid
    | None -> Page_root page_id
  in
  let fresh = make_block ~now content in
  let children = get_children doc parent in
  let doc = put_block doc fresh in
  let doc = list_replace_children doc parent (children @ [ fresh.id ]) in
  (doc, fresh.id)

let append_block_to_parent ~now ~content doc parent =
  let doc =
    match parent with
    | Block_parent pid -> (
        match get_block doc pid with
        | Some b -> put_block doc { b with collapsed = false }
        | None -> doc)
    | Page_root _ -> doc
  in
  let fresh = make_block ~now content in
  let children = get_children doc parent in
  let doc = put_block doc fresh in
  let doc = list_replace_children doc parent (children @ [ fresh.id ]) in
  (doc, fresh.id)

(* Split a block while inside a live query embed in Raw mode. *)
let split_block_in_query ~now ~ensure_query doc ~block_id ~caret_pos =
  split_block ~now ~ensure_query doc ~block_id ~caret_pos

(* Tab: indent block under its immediately preceding visible sibling *)
let indent_block ~now doc block_id =
  match (get_block doc block_id, find_parent doc block_id) with
  | Some cur_blk, Some parent -> (
      let siblings = get_children doc parent in
      match list_index_of block_id siblings with
      | Some idx when idx > 0 -> (
          let rec find_prev i =
            if i < 0 then None
            else
              let sib_id = List.nth siblings i in
              match get_block doc sib_id with
              | Some sb
                when (not (is_block_hidden ~now_ms:now cur_blk))
                     && is_block_hidden ~now_ms:now sb ->
                  find_prev (i - 1)
              | Some sb -> Some sb
              | None -> find_prev (i - 1)
          in
          match find_prev (idx - 1) with
          | None -> doc
          | Some prev_sib ->
              let new_siblings = list_remove block_id siblings in
              let doc = list_replace_children doc parent new_siblings in
              let updated_prev =
                {
                  prev_sib with
                  collapsed = false;
                  children = prev_sib.children @ [ block_id ];
                  updated_at = now;
                }
              in
              put_block doc updated_prev)
      | _ -> doc)
  | _ -> doc

(* Shift+Tab: outdent block one level up (after its parent).
   Does not outdent past [zoom_block_id] if zoomed in. *)
let outdent_block ~now ?zoom_block_id doc block_id =
  match find_parent doc block_id with
  | Some (Block_parent parent_bid) -> (
      if zoom_block_id = Some parent_bid then doc
      else
        match find_parent doc parent_bid with
        | None -> doc
        | Some grandparent -> (
            let parent_children = get_children doc (Block_parent parent_bid) in
            let gp_children = get_children doc grandparent in
            match
              (list_index_of block_id parent_children, list_index_of parent_bid gp_children)
            with
            | Some _, Some p_idx ->
                let new_parent_children = list_remove block_id parent_children in
                let new_gp_children =
                  list_insert_at (p_idx + 1) block_id gp_children
                in
                let doc =
                  list_replace_children doc (Block_parent parent_bid)
                    new_parent_children
                in
                let doc = list_replace_children doc grandparent new_gp_children in
                (* Touch updated_at on moved block *)
                let doc =
                  match get_block doc block_id with
                  | Some b -> put_block doc { b with updated_at = now }
                  | None -> doc
                in
                doc
            | _ -> doc))
  | _ -> doc

(* Reorder block among siblings *)
let move_block_sibling doc block_id ~delta =
  match find_parent doc block_id with
  | None -> doc
  | Some parent -> (
      let siblings = get_children doc parent in
      match list_index_of block_id siblings with
      | None -> doc
      | Some idx ->
          let target = idx + delta in
          if target < 0 || target >= List.length siblings then doc
          else
            let without = list_remove block_id siblings in
            let updated = list_insert_at target block_id without in
            list_replace_children doc parent updated)

(* Backspace at caret position 0:
   - If block is empty and has no children: delete it and focus previous visible block
   - If block is non-empty and previous visible block exists and current block has no
     children (or previous block is its direct previous sibling): merge text into
     previous visible block at join point! *)
let backspace_at_start ~now doc ~page_id ~zoom_block_id ~block_id =
  let visible = visible_block_ids doc ~page_id ~zoom_block_id in
  match (get_block doc block_id, list_index_of block_id visible) with
  | Some blk, Some idx ->
      if blk.content = "" && blk.children = [] then
        (* Don't delete the very last remaining block on the page *)
        if List.length visible <= 1 then (doc, None)
        else
          let prev_id = if idx > 0 then List.nth_opt visible (idx - 1) else None in
          let doc, fallback_focus = delete_block ~now doc block_id in
          let focus =
            match prev_id with
            | Some pid -> Some { block_id = pid; caret = `End }
            | None -> fallback_focus
          in
          (doc, focus)
      else if idx > 0 && blk.children = [] then
        let prev_id = List.nth visible (idx - 1) in
        match get_block doc prev_id with
        | Some prev_blk ->
            let join_pos = String.length prev_blk.content in
            let merged_content = prev_blk.content ^ blk.content in
            let doc =
              put_block doc
                { prev_blk with content = merged_content; updated_at = now }
            in
            let doc, _ = delete_block ~now doc block_id in
            (doc, Some { block_id = prev_id; caret = `Pos join_pos })
        | None -> (doc, None)
      else (doc, None)
  | _ -> (doc, None)

(* Pull a block from Long-Term Todos (or any page) into a Daily Note (or chosen section)
   as a live block reference ((block_id)) with an optional Pomodoro timer!
   Completing the reference in Today automatically completes the source block. *)
let pull_block_to_page ~now ?section_block_id ?(with_pomo_minutes = None) doc
    ~source_block_id ~target_page_id =
  match get_block doc source_block_id with
  | None -> (doc, None)
  | Some _ ->
      let content =
        match with_pomo_minutes with
        | Some m -> Printf.sprintf "((%s)) {{pomo:%d}}" source_block_id m
        | None -> Printf.sprintf "((%s))" source_block_id
      in
      let fresh = make_block ~now content in
      let doc = put_block doc fresh in
      let parent =
        match section_block_id with
        | Some sid when Option.is_some (get_block doc sid) ->
            (* Uncollapse the target section so the pulled task is immediately visible *)
            Block_parent sid
        | _ -> Page_root target_page_id
      in
      let doc =
        match parent with
        | Block_parent sid -> (
            match get_block doc sid with
            | Some s -> put_block doc { s with collapsed = false }
            | None -> doc)
        | Page_root _ -> doc
      in
      let children = get_children doc parent in
      let doc = list_replace_children doc parent (children @ [ fresh.id ]) in
      (doc, Some fresh.id)

(* Filter a block selection down to top-level roots (drops blocks whose ancestor
   is already included in [ids], preserving original order). *)
let top_level_selection doc ids =
  let id_set =
    List.fold_left (fun s id -> StringSet.add id s) StringSet.empty ids
  in
  let seen = Hashtbl.create 16 in
  List.filter
    (fun id ->
      if Hashtbl.mem seen id then false
      else (
        Hashtbl.add seen id ();
        match find_lineage doc id with
        | Some (_, ancs) ->
            not (List.exists (fun aid -> StringSet.mem aid id_set) ancs)
        | None -> true))
    ids

let delete_blocks ~now doc ids =
  let roots = top_level_selection doc ids in
  List.fold_left
    (fun d bid ->
      let d', _ = delete_block ~now d bid in
      d')
    doc roots

let toggle_todo_blocks ~now doc ids =
  let targets =
    List.filter_map
      (fun bid ->
        match get_block doc bid with
        | None -> None
        | Some b -> Some (Option.value (resolved_ref_block doc b) ~default:b))
      ids
  in
  let any_open =
    List.exists
      (fun (b : block) ->
        match (Syntax.parse_block_meta b.content).todo with
        | Some (Syntax.Todo, _) | Some (Syntax.Doing, _) -> true
        | _ -> false)
      targets
  in
  let any_done =
    List.exists
      (fun (b : block) ->
        match (Syntax.parse_block_meta b.content).todo with
        | Some (Syntax.Done, _) -> true
        | _ -> false)
      targets
  in
  let next_state =
    if any_open then Syntax.Done
    else if any_done then Syntax.Todo
    else Syntax.Todo
  in
  List.fold_left
    (fun d (b : block) ->
      match get_block d b.id with
      | None -> d
      | Some cur ->
          let next_content = Syntax.set_todo_state cur.content next_state in
          let completed_at =
            next_completed_at ~now ~old_content:cur.content
              ~new_content:next_content cur.completed_at
          in
          put_block d
            { cur with content = next_content; completed_at; updated_at = now })
    doc targets

let toggle_tag_blocks ~now ~tag doc ids =
  let blocks = List.filter_map (get_block doc) ids in
  let all_have =
    blocks <> []
    && List.for_all (fun (b : block) -> Syntax.has_tag ~tag b.content) blocks
  in
  List.fold_left
    (fun d (b : block) ->
      match get_block d b.id with
      | None -> d
      | Some cur ->
          let next_content =
            if all_have then Syntax.remove_tag ~tag cur.content
            else Syntax.add_tag ~tag cur.content
          in
          put_block d { cur with content = next_content; updated_at = now })
    doc blocks

let indent_blocks ~now doc ids =
  let roots = top_level_selection doc ids in
  List.fold_left (fun d bid -> indent_block ~now d bid) doc roots

let outdent_blocks ~now ?zoom_block_id doc ids =
  let roots = top_level_selection doc ids in
  (* Reverse order preserves relative sibling order when lifting consecutive siblings *)
  List.fold_left
    (fun d bid -> outdent_block ~now ?zoom_block_id d bid)
    doc (List.rev roots)

let move_blocks_to ~now doc ~source_ids ~target_id ~placement =
  let roots = top_level_selection doc source_ids in
  if List.mem target_id roots then doc
  else
    match placement with
    | Before ->
        List.fold_left
          (fun d sid -> move_block_to ~now d ~source_id:sid ~target_id ~placement:Before)
          doc roots
    | Inside ->
        List.fold_left
          (fun d sid -> move_block_to ~now d ~source_id:sid ~target_id ~placement:Inside)
          doc (List.rev roots)
    | After ->
        List.fold_left
          (fun d sid -> move_block_to ~now d ~source_id:sid ~target_id ~placement:After)
          doc (List.rev roots)

let export_blocks_markdown doc ids =
  let roots = top_level_selection doc ids in
  let buf = Buffer.create 256 in
  let rec emit depth visited bs =
    List.iter
      (fun bid ->
        if not (StringSet.mem bid visited) then
          let visited = StringSet.add bid visited in
          match get_block doc bid with
          | None -> ()
          | Some blk ->
              let indent = String.make (depth * 2) ' ' in
              let lines = String.split_on_char '\n' blk.content in
              (match lines with
              | [] ->
                  Buffer.add_string buf indent;
                  Buffer.add_string buf "-\n"
              | first :: rest ->
                  Buffer.add_string buf indent;
                  if first = "" then Buffer.add_string buf "-\n"
                  else (
                    Buffer.add_string buf "- ";
                    Buffer.add_string buf first;
                    Buffer.add_char buf '\n');
                  let cont_indent = indent ^ "  " in
                  List.iter
                    (fun l ->
                      Buffer.add_string buf cont_indent;
                      Buffer.add_string buf l;
                      Buffer.add_char buf '\n')
                    rest);
              emit (depth + 1) visited blk.children)
      bs
  in
  emit 0 StringSet.empty roots;
  let s = Buffer.contents buf in
  if String.length s > 0 && s.[String.length s - 1] = '\n' then
    String.sub s 0 (String.length s - 1)
  else s

let rec create_parsed_node ~now doc (node : Markdown.parsed_node) :
    Doc.t * block_id * block_id =
  let doc, child_ids_rev, last_desc =
    List.fold_left
      (fun (d, cids, _) ch ->
        let d', cid, desc_last = create_parsed_node ~now d ch in
        (d', cid :: cids, Some desc_last))
      (doc, [], None) node.children
  in
  let child_ids = List.rev child_ids_rev in
  let blk = make_block ~now ~children:child_ids node.text in
  let doc = put_block doc blk in
  let deepest = Option.value last_desc ~default:blk.id in
  (doc, blk.id, deepest)

let create_parsed_nodes ~now doc (nodes : Markdown.parsed_node list) :
    Doc.t * block_id list * block_id option =
  let doc, root_ids_rev, last_id =
    List.fold_left
      (fun (d, rids, _) node ->
        let d', rid, deepest = create_parsed_node ~now d node in
        (d', rid :: rids, Some deepest))
      (doc, [], None) nodes
  in
  (doc, List.rev root_ids_rev, last_id)

let insert_siblings_after doc parent ~after_id new_ids =
  if new_ids = [] then doc
  else
    let sibs = get_children doc parent in
    let rec go acc = function
      | [] -> List.rev acc @ new_ids
      | x :: xs when x = after_id -> List.rev (x :: acc) @ new_ids @ xs
      | x :: xs -> go (x :: acc) xs
    in
    list_replace_children doc parent (go [] sibs)

(* Paste a parsed outline tree into [target_block_id] with [prefix] before
   caret/selection and [suffix] after caret/selection.
   - Empty block (or empty TODO/heading shell or full-text selection): replaces target
     in place with the first root node (preserving/prepending its children) and inserts
     remaining roots as siblings immediately after.
   - Non-empty block with bulleted outline pasted at end: inserts all pasted roots as
     siblings right after [target_block_id] so existing text isn't garbled.
   - Otherwise (mid-text paste): merges first root into prefix, attaches its children,
     inserts remaining roots as siblings, and appends suffix to the last root. *)
let paste_outline ~now doc ~target_block_id ~prefix ~suffix ~all_selected
    ~is_bulleted (nodes : Markdown.parsed_node list) :
    Doc.t * focus_hint option =
  match (nodes, get_block doc target_block_id, find_parent doc target_block_id) with
  | [], _, _ | _, None, _ | _, _, None -> (doc, None)
  | first :: rest, Some tgt, Some parent ->
      let cur = tgt.content in
      let body_is_empty =
        String.trim cur = ""
        || String.trim (Syntax.parse_block_meta cur).body = ""
      in
      if body_is_empty || all_selected then
        let doc, first_child_ids, first_last =
          create_parsed_nodes ~now doc first.children
        in
        let updated_tgt =
          {
            tgt with
            content = first.text;
            children = first_child_ids @ tgt.children;
            collapsed = if first_child_ids <> [] then false else tgt.collapsed;
            completed_at =
              next_completed_at ~now ~old_content:tgt.content
                ~new_content:first.text tgt.completed_at;
            updated_at = now;
          }
        in
        let doc = put_block doc updated_tgt in
        let doc, rest_root_ids, rest_last = create_parsed_nodes ~now doc rest in
        let doc =
          insert_siblings_after doc parent ~after_id:target_block_id rest_root_ids
        in
        let focus_id =
          match rest_last with
          | Some id -> id
          | None -> Option.value first_last ~default:target_block_id
        in
        (doc, Some { block_id = focus_id; caret = `End })
      else if is_bulleted && suffix = "" then
        let doc, root_ids, last_id = create_parsed_nodes ~now doc nodes in
        let doc =
          insert_siblings_after doc parent ~after_id:target_block_id root_ids
        in
        let focus_id = Option.value last_id ~default:target_block_id in
        (doc, Some { block_id = focus_id; caret = `End })
      else
        let doc, first_child_ids, first_last =
          create_parsed_nodes ~now doc first.children
        in
        match rest with
        | [] ->
            let merged = prefix ^ first.text ^ suffix in
            let updated_tgt =
              {
                tgt with
                content = merged;
                children = first_child_ids @ tgt.children;
                collapsed =
                  if first_child_ids <> [] then false else tgt.collapsed;
                completed_at =
                  next_completed_at ~now ~old_content:tgt.content
                    ~new_content:merged tgt.completed_at;
                updated_at = now;
              }
            in
            let doc = put_block doc updated_tgt in
            let focus =
              match first_last with
              | Some id -> { block_id = id; caret = `End }
              | None ->
                  {
                    block_id = target_block_id;
                    caret = `Pos (String.length prefix + String.length first.text);
                  }
            in
            (doc, Some focus)
        | _ ->
            let first_merged = prefix ^ first.text in
            let updated_tgt =
              {
                tgt with
                content = first_merged;
                children = first_child_ids @ tgt.children;
                collapsed =
                  if first_child_ids <> [] then false else tgt.collapsed;
                completed_at =
                  next_completed_at ~now ~old_content:tgt.content
                    ~new_content:first_merged tgt.completed_at;
                updated_at = now;
              }
            in
            let doc = put_block doc updated_tgt in
            let rest_with_suffix =
              let rec append_last = function
                | [] -> []
                | [ (last : Markdown.parsed_node) ] ->
                    [ { last with text = last.text ^ suffix } ]
                | x :: xs -> x :: append_last xs
              in
              append_last rest
            in
            let doc, rest_root_ids, rest_last =
              create_parsed_nodes ~now doc rest_with_suffix
            in
            let doc =
              insert_siblings_after doc parent ~after_id:target_block_id
                rest_root_ids
            in
            let focus_id =
              match rest_last with
              | Some id -> id
              | None -> Option.value first_last ~default:target_block_id
            in
            (doc, Some { block_id = focus_id; caret = `End })

(* Replace a multi-block selection with a pasted outline tree *)
let replace_blocks_with_outline ~now doc ~selected_ids
    (nodes : Markdown.parsed_node list) : Doc.t * focus_hint option =
  let roots = top_level_selection doc selected_ids in
  match (nodes, roots) with
  | [], _ | _, [] -> (doc, None)
  | _, first_sel :: rest_sel -> (
      match find_parent doc first_sel with
      | None -> (doc, None)
      | Some parent ->
          let doc, new_root_ids, last_id = create_parsed_nodes ~now doc nodes in
          let doc =
            insert_siblings_after doc parent ~after_id:first_sel new_root_ids
          in
          let doc = delete_blocks ~now doc (first_sel :: rest_sel) in
          let focus_opt =
            Option.map (fun id -> { block_id = id; caret = `End }) last_id
          in
          (doc, focus_opt))
let add_to_backlog ~now doc ?section_block_id text =
  let text = String.trim text in
  if text = "" then (doc, None)
  else
    let content =
      match (Syntax.parse_block_meta text).todo with
      | Some _ -> text
      | None -> "TODO " ^ text
    in
    let fresh = make_block ~now content in
    let doc = put_block doc fresh in
    let backlog_id = doc.settings.backlog_page_id in
    let parent =
      match section_block_id with
      | Some sid when Option.is_some (get_block doc sid) -> Block_parent sid
      | _ -> Page_root backlog_id
    in
    let doc =
      match parent with
      | Block_parent sid -> (
          match get_block doc sid with
          | Some s -> put_block doc { s with collapsed = false }
          | None -> doc)
      | Page_root _ -> doc
    in
    let children = get_children doc parent in
    let doc = list_replace_children doc parent (children @ [ fresh.id ]) in
    (doc, Some fresh.id)

let expand_ancestors (doc : Doc.t) (block_id : Doc.block_id) : Doc.t * bool =
  match Doc.find_lineage doc block_id with
  | None -> (doc, false)
  | Some (_, ancs) ->
      List.fold_left
        (fun (d, changed) aid ->
          match Doc.get_block d aid with
          | Some b when b.collapsed ->
              (put_block d { b with collapsed = false }, true)
          | _ -> (d, changed))
        (doc, false) ancs
