(* Embedded Cocyrus Outliner for the MCP App Outline Edit Proposal widget.
   Reuses Cocyrus's real Outliner_view, Render_inline, and Cocyrus_core.Ops
   against an isolated proposal Doc.t slice, exposing globalThis.CocyrusOutlineApp
   for the MCP App shell (sync/mcp_apps/outline_proposal.mjs). *)

open Js_of_ocaml
open Cocyrus_core
open Dom_util

let ctx_prefix = "__ctx_"
let sib_prefix = "__ctx_sib:"
let parent_ctx_id = "__ctx_parent"
let more_before_id = "__ctx_more_before"
let more_after_id = "__ctx_more_after"

let is_ctx_id (bid : string) : bool =
  String.length bid >= String.length ctx_prefix
  && String.sub bid 0 (String.length ctx_prefix) = ctx_prefix

let real_id_of_sib (bid : string) : string option =
  let plen = String.length sib_prefix in
  if String.length bid > plen && String.sub bid 0 plen = sib_prefix then
    Some (String.sub bid plen (String.length bid - plen))
  else None

let json_str obj k def =
  match obj with
  | `Assoc fs -> ( match List.assoc_opt k fs with Some (`String s) -> s | _ -> def)
  | _ -> def

let json_str_opt obj k =
  match obj with
  | `Assoc fs -> (
      match List.assoc_opt k fs with
      | Some (`String s) when String.trim s <> "" -> Some s
      | _ -> None)
  | _ -> None

let json_int obj k def =
  match obj with
  | `Assoc fs -> (
      match List.assoc_opt k fs with
      | Some (`Int i) -> i
      | Some (`Float f) -> int_of_float f
      | _ -> def)
  | _ -> def

let json_bool obj k def =
  match obj with
  | `Assoc fs -> ( match List.assoc_opt k fs with Some (`Bool b) -> b | _ -> def)
  | _ -> def

let json_list obj k =
  match obj with
  | `Assoc fs -> ( match List.assoc_opt k fs with Some (`List xs) -> xs | _ -> [])
  | _ -> []

type prop_node_input = {
  pn_id : string option;
  pn_content : string;
  pn_children : prop_node_input list;
}

let rec parse_prop_node = function
  | `String s -> Some { pn_id = None; pn_content = s; pn_children = [] }
  | `Assoc _ as obj ->
      let pn_id = json_str_opt obj "block_id" in
      let pn_content = json_str obj "content" "" in
      let pn_children =
        json_list obj "children" |> List.filter_map parse_prop_node
      in
      Some { pn_id; pn_content; pn_children }
  | _ -> None

type sib_input = {
  s_block_id : string;
  s_content : string;
  s_child_count : int;
}

let parse_sib = function
  | `Assoc _ as obj ->
      let s_block_id = json_str obj "block_id" "" in
      if s_block_id = "" then None
      else
        Some
          {
            s_block_id;
            s_content = json_str obj "content" "";
            s_child_count = json_int obj "child_count" 0;
          }
  | _ -> None

type proposal_config = {
  mode : [ `Insert | `Edit ];
  page_id : string;
  page_title : string;
  parent_block_id : string option;
  parent_content : string;
  initial_position : string;
  target_block_id : string;
  original_content : string;
  children_truncated : bool;
  truncated_child_count : int;
  siblings_before : sib_input list;
  siblings_after : sib_input list;
  more_before : int;
  more_after : int;
  proposed_nodes : prop_node_input list;
  page_titles : string list;
}

let parse_proposal_config (j : Yojson.Safe.t) : proposal_config =
  let mode =
    if String.lowercase_ascii (json_str j "mode" "insert") = "edit" then `Edit
    else `Insert
  in
  let page_id =
    let s = json_str j "page_id" "" in
    if s <> "" then s else "p:proposal"
  in
  let page_title =
    let s = json_str j "page_title" "" in
    if s <> "" then s else "Cocyrus"
  in
  let parent_block_id = json_str_opt j "parent_block_id" in
  let parent_content = json_str j "parent_content" "" in
  let initial_position = json_str j "position" "bottom" in
  let target_block_id = json_str j "target_block_id" "" in
  let original_content = json_str j "original_content" "" in
  let children_truncated = json_bool j "children_truncated" false in
  let truncated_child_count = json_int j "truncated_child_count" 0 in
  let siblings_before =
    json_list j "siblings_before" |> List.filter_map parse_sib
  in
  let siblings_after =
    json_list j "siblings_after" |> List.filter_map parse_sib
  in
  let more_before = json_int j "more_before" 0 in
  let more_after = json_int j "more_after" 0 in
  let proposed_nodes =
    match mode with
    | `Insert -> json_list j "proposed_blocks" |> List.filter_map parse_prop_node
    | `Edit -> (
        match j with
        | `Assoc fs -> (
            match List.assoc_opt "proposed_block" fs with
            | Some pb -> (
                match parse_prop_node pb with Some n -> [ n ] | None -> [])
            | None -> [])
        | _ -> [])
  in
  let page_titles =
    json_list j "page_titles"
    |> List.filter_map (function `String s when String.trim s <> "" -> Some s | _ -> None)
  in
  {
    mode;
    page_id;
    page_title;
    parent_block_id;
    parent_content;
    initial_position;
    target_block_id;
    original_content;
    children_truncated;
    truncated_child_count;
    siblings_before;
    siblings_after;
    more_before;
    more_after;
    proposed_nodes;
    page_titles;
  }

let build_doc_from_config (cfg : proposal_config) : Doc.t * string list =
  let now = Dom_util.now_ms () in
  let doc = ref Doc.empty in
  let put_b b = doc := Ops.put_block !doc b in
  let put_p p = doc := Ops.put_page !doc p in

  (* Add stub pages for [[wikilink]] autocomplete & styling *)
  List.iter
    (fun title ->
      if title <> cfg.page_title then (
        let d, _ = Ops.ensure_page ~now !doc title in
        doc := d))
    cfg.page_titles;

  let seq = ref 0 in
  let next_prop_id () =
    incr seq;
    Printf.sprintf "__prop_%d" !seq
  in

  let rec insert_prop_node (n : prop_node_input) : string =
    let child_ids = List.map insert_prop_node n.pn_children in
    let id =
      match n.pn_id with
      | Some existing when existing <> "" && not (is_ctx_id existing) -> existing
      | _ -> next_prop_id ()
    in
    let blk = Ops.make_block ~now ~id ~children:child_ids n.pn_content in
    put_b blk;
    id
  in

  let proposed_root_ids =
    match cfg.proposed_nodes with
    | [] ->
        let id =
          if cfg.mode = `Edit && cfg.target_block_id <> "" then
            cfg.target_block_id
          else next_prop_id ()
        in
        put_b (Ops.make_block ~now ~id "");
        [ id ]
    | nodes -> List.map insert_prop_node nodes
  in

  let make_sib_block (s : sib_input) : string =
    let id = sib_prefix ^ s.s_block_id in
    let label =
      if s.s_child_count > 0 then
        Printf.sprintf "%s  (%d)" s.s_content s.s_child_count
      else s.s_content
    in
    put_b (Ops.make_block ~now ~id ~collapsed:true label);
    id
  in

  let before_ids = List.map make_sib_block cfg.siblings_before in
  let after_ids = List.map make_sib_block cfg.siblings_after in

  let more_before_ids =
    if cfg.more_before > 0 then (
      let txt =
        Printf.sprintf "⋯ %d more %s above" cfg.more_before
          (if cfg.more_before = 1 then "item" else "items")
      in
      put_b (Ops.make_block ~now ~id:more_before_id txt);
      [ more_before_id ])
    else []
  in
  let more_after_ids =
    if cfg.more_after > 0 then (
      let txt =
        Printf.sprintf "⋯ %d more %s below" cfg.more_after
          (if cfg.more_after = 1 then "item" else "items")
      in
      put_b (Ops.make_block ~now ~id:more_after_id txt);
      [ more_after_id ])
    else []
  in

  let container_children =
    more_before_ids @ before_ids @ proposed_root_ids @ after_ids @ more_after_ids
  in

  let page_children =
    match cfg.parent_block_id with
    | Some _ ->
        let parent_blk =
          Ops.make_block ~now ~id:parent_ctx_id ~collapsed:false
            ~children:container_children cfg.parent_content
        in
        put_b parent_blk;
        [ parent_ctx_id ]
    | None -> container_children
  in

  let page : Doc.page =
    {
      id = cfg.page_id;
      title = cfg.page_title;
      kind = Doc.Normal;
      pinned = false;
      children = page_children;
      created_at = now;
    }
  in
  put_p page;
  (!doc, proposed_root_ids)

let short_label (s : string) : string =
  let plain = String.trim (Syntax.plain_label s) in
  let plain = if plain = "" then String.trim s else plain in
  if String.length plain <= 42 then plain
  else String.sub plain 0 41 ^ "…"

type instance = {
  cfg : proposal_config;
  st : State.t;
  tree_el : Dom_html.divElement Js.t;
  popup_el : Dom_html.divElement Js.t;
  on_change : unit -> unit;
  mutable read_only : bool;
  sib_text_by_id : (string, string) Hashtbl.t;
}

let container_parent_ref (inst : instance) : Doc.parent_ref =
  match inst.cfg.parent_block_id with
  | Some _ -> Doc.Block_parent parent_ctx_id
  | None -> Doc.Page_root inst.cfg.page_id

let container_children (inst : instance) : string list =
  Ops.get_children inst.st.doc (container_parent_ref inst)

let proposed_roots_in_order (inst : instance) : string list =
  container_children inst |> List.filter (fun id -> not (is_ctx_id id))

let rec collect_editable_ids (doc : Doc.t) (ids : string list) : string list =
  List.concat_map
    (fun bid ->
      if is_ctx_id bid then []
      else
        match Doc.get_block doc bid with
        | None -> []
        | Some b ->
            if b.collapsed then [ bid ]
            else bid :: collect_editable_ids doc b.children)
    ids

let is_block_editable (inst : instance) (bid : string) : bool =
  (not inst.read_only) && not (is_ctx_id bid)

let compute_placement (inst : instance) :
    string * string * string * string * bool * bool =
  let kids = container_children inst in
  let indexed = List.mapi (fun i id -> (i, id)) kids in
  let prop_indices =
    List.filter_map (fun (i, id) -> if not (is_ctx_id id) then Some i else None) indexed
  in
  let arr = Array.of_list kids in
  let n = Array.length arr in
  let first_idx, last_idx =
    match prop_indices with
    | [] -> (0, -1)
    | hd :: tl -> (hd, List.fold_left max hd tl)
  in
  let prev_sib =
    let rec find i =
      if i < 0 then None
      else
        match real_id_of_sib arr.(i) with
        | Some rid -> Some (i, rid)
        | None -> find (i - 1)
    in
    if first_idx > 0 then find (first_idx - 1) else None
  in
  let next_sib =
    let rec find i =
      if i >= n then None
      else
        match real_id_of_sib arr.(i) with
        | Some rid -> Some (i, rid)
        | None -> find (i + 1)
    in
    if last_idx >= 0 && last_idx + 1 < n then find (last_idx + 1) else None
  in
  let sib_name rid =
    let raw = Option.value (Hashtbl.find_opt inst.sib_text_by_id rid) ~default:rid in
    short_label raw
  in
  let pos, before_id, after_id, label =
    match (prev_sib, next_sib) with
    | Some (_, rid), _ ->
        ("after", "", rid, Printf.sprintf "Below \"%s\"" (sib_name rid))
    | None, Some (_, rid) ->
        ("before", rid, "", Printf.sprintf "Above \"%s\"" (sib_name rid))
    | None, None ->
        let p =
          if inst.cfg.initial_position = "top" then "top" else "bottom"
        in
        let lbl =
          let container_name =
            if inst.cfg.parent_content <> "" then short_label inst.cfg.parent_content
            else inst.cfg.page_title
          in
          if p = "top" then Printf.sprintf "At top of %s" container_name
          else Printf.sprintf "At bottom of %s" container_name
        in
        (p, "", "", lbl)
  in
  (pos, before_id, after_id, label, Option.is_some prev_sib, Option.is_some next_sib)

let rec serialize_block_tree (doc : Doc.t) (bid : string) : Yojson.Safe.t option =
  match Doc.get_block doc bid with
  | None -> None
  | Some blk ->
      let existing_id =
        let is_temp =
          (String.length bid >= 7 && String.sub bid 0 7 = "__prop_")
          || (String.length bid >= 2 && String.sub bid 0 2 = "b_"
              && false)
        in
        ignore is_temp;
        if String.length bid >= 7 && String.sub bid 0 7 = "__prop_" then `Null
        else `String bid
      in
      let children =
        List.filter_map (serialize_block_tree doc) blk.children
      in
      Some
        (`Assoc
          [
            ("block_id", existing_id);
            ("content", `String blk.content);
            ("children", `List children);
          ])

let export_state_json (inst : instance) : Yojson.Safe.t =
  let pos, before_id, after_id, placement_label, can_up, can_down =
    compute_placement inst
  in
  let prop_roots = proposed_roots_in_order inst in
  let serialized_roots =
    List.filter_map (serialize_block_tree inst.st.doc) prop_roots
  in
  let edited_block =
    match inst.cfg.mode with
    | `Edit -> (
        match serialized_roots with
        | hd :: _ -> hd
        | [] ->
            `Assoc
              [
                ("block_id", `String inst.cfg.target_block_id);
                ("content", `String "");
                ("children", `List []);
              ])
    | `Insert -> `Null
  in
  `Assoc
    [
      ("mode", `String (match inst.cfg.mode with `Edit -> "edit" | `Insert -> "insert"));
      ("page_id", `String inst.cfg.page_id);
      ( "parent_block_id",
        match inst.cfg.parent_block_id with Some s -> `String s | None -> `Null );
      ("position", `String pos);
      ("before_block_id", if before_id <> "" then `String before_id else `Null);
      ("after_block_id", if after_id <> "" then `String after_id else `Null);
      ("placement_label", `String placement_label);
      ("can_move_up", `Bool ((not inst.read_only) && can_up));
      ("can_move_down", `Bool ((not inst.read_only) && can_down));
      ("target_block_id", `String inst.cfg.target_block_id);
      ("children_truncated", `Bool inst.cfg.children_truncated);
      ("blocks", `List serialized_roots);
      ("edited_block", edited_block);
    ]

let decorate_rendered_tree (inst : instance) =
  let nodes =
    inst.tree_el##querySelectorAll (Js.string ".block-node[data-block-id]")
  in
  let prop_roots = proposed_roots_in_order inst in
  let n = nodes##.length in
  for i = 0 to n - 1 do
    match Js.Opt.to_option (nodes##item i) with
    | None -> ()
    | Some el ->
        let bid =
          Js.Opt.case
            (el##getAttribute (Js.string "data-block-id"))
            (fun () -> "")
            Js.to_string
        in
        if is_ctx_id bid then (
          el##.classList##add (Js.string "op-ctx-node");
          if bid = parent_ctx_id then
            el##.classList##add (Js.string "op-ctx-parent");
          if bid = more_before_id || bid = more_after_id then
            el##.classList##add (Js.string "op-ctx-more"))
        else if List.mem bid prop_roots then (
          el##.classList##add (Js.string "op-prop-root");
          if inst.cfg.mode = `Edit then
            el##.classList##add (Js.string "op-prop-edit")
          else el##.classList##add (Js.string "op-prop-insert");
          if inst.cfg.mode = `Edit && inst.cfg.original_content <> "" then
            match Doc.get_block inst.st.doc bid with
            | Some blk
              when String.trim blk.content <> String.trim inst.cfg.original_content
              -> (
                match Js.Opt.to_option (el##querySelector (Js.string ":scope > .block-row")) with
                | Some row ->
                    let diff_hint = div ~cls:"op-orig-hint" () in
                    append diff_hint
                      (span ~cls:"op-orig-label" ~txt:"Was: " ());
                    append diff_hint
                      (span ~cls:"op-orig-text"
                         ~txt:(Syntax.plain_label inst.cfg.original_content) ());
                    Js.Opt.iter row##.parentNode (fun pn ->
                        ignore
                          (pn##insertBefore
                             (diff_hint :> Dom.node Js.t)
                             row##.nextSibling))
                | None -> ())
            | _ -> ())
  done

let pane_opts_of (inst : instance) : Outliner_view.pane_opts =
  {
    pane = State.Main_pane;
    page_id = inst.cfg.page_id;
    zoom_block_id = None;
    is_daily_note = false;
    is_template = false;
  }

let active_inst : instance option ref = ref None

let render_floating (inst : instance) dispatch =
  inst.popup_el##.innerHTML := Js.string "";
  append inst.popup_el (Outliner_view.render_floating_popups inst.st dispatch)

let render_instance (inst : instance) dispatch =
  let opts = pane_opts_of inst in
  let root_ids =
    match Doc.get_page inst.st.doc inst.cfg.page_id with
    | Some p -> p.children
    | None -> []
  in
  inst.tree_el##.innerHTML := Js.string "";
  Outliner_view.clear_node_index_for_pane State.Main_pane;
  let tree = Outliner_view.render_tree inst.st dispatch opts root_ids in
  append inst.tree_el tree;
  decorate_rendered_tree inst;
  render_floating inst dispatch;
  if not inst.read_only then Outliner_view.restore_focus inst.st

let nudge_proposed_blocks (inst : instance) ~(delta : int) : bool =
  if inst.read_only then false
  else
    let pref = container_parent_ref inst in
    let kids = Ops.get_children inst.st.doc pref in
    let prop_ids = List.filter (fun id -> not (is_ctx_id id)) kids in
    if prop_ids = [] then false
    else
      let is_prop id = not (is_ctx_id id) in
      let before_group, after_group =
        let rec split_before acc = function
          | [] -> (List.rev acc, [])
          | x :: xs when is_prop x ->
              let rest = List.filter (fun id -> not (is_prop id)) xs in
              (List.rev acc, rest)
          | x :: xs -> split_before (x :: acc) xs
        in
        split_before [] kids
      in
      let next_kids_opt =
        if delta < 0 then
          (* Move above the last __ctx_sib:* in before_group *)
          let rev_b = List.rev before_group in
          match rev_b with
          | last :: rest_rev when Option.is_some (real_id_of_sib last) ->
              Some (List.rev rest_rev @ prop_ids @ (last :: after_group))
          | _ -> None
        else
          (* Move below the first __ctx_sib:* in after_group *)
          match after_group with
          | first :: rest when Option.is_some (real_id_of_sib first) ->
              Some (before_group @ (first :: prop_ids) @ rest)
          | _ -> None
      in
      match next_kids_opt with
      | None -> false
      | Some next_kids ->
          State.push_undo inst.st;
          inst.st.doc <- Ops.list_replace_children inst.st.doc pref next_kids;
          true

let make_dispatch (inst : instance) : State.action -> unit =
  let rec dispatch (act : State.action) =
    let st = inst.st in
    let now = Dom_util.now_ms () in
    let notify_and_render () =
      render_instance inst dispatch;
      inst.on_change ()
    in
    match act with
    | State.Focus_block { pane; embed_host; block_id; mode; caret } ->
        if is_block_editable inst block_id then (
          st.focused <- Some { pane; embed_host; block_id; mode; caret };
          st.selection <- None;
          render_instance inst dispatch)
    | State.Blur_block { block_id; _ } -> (
        match st.focused with
        | Some f when f.block_id = block_id ->
            st.focused <- None;
            st.slash_menu <- None;
            st.link_menu <- None;
            render_instance inst dispatch
        | _ -> ())
    | State.Switch_edit_mode mode -> (
        match st.focused with
        | Some f when is_block_editable inst f.block_id ->
            st.focused <- Some { f with mode; caret = `End };
            render_instance inst dispatch
        | _ -> ())
    | State.Edit_block_live { block_id; content; _ } ->
        if is_block_editable inst block_id then (
          st.doc <- Ops.update_block_content ~now st.doc block_id content;
          inst.on_change ())
    | State.Promote_wysiwyg_block { pane; embed_host; block_id; content; caret } ->
        if is_block_editable inst block_id then (
          State.push_undo st;
          st.doc <- Ops.update_block_content ~now st.doc block_id content;
          st.focused <- Some { pane; embed_host; block_id; mode = State.Wysiwyg; caret };
          notify_and_render ())
    | State.Split_block { pane; embed_host; block_id; caret_pos } ->
        if is_block_editable inst block_id then (
          State.push_undo st;
          let doc', focus_opt =
            if inst.cfg.mode = `Edit && block_id = inst.cfg.target_block_id then
              (* In edit mode on the root target, Enter inserts a child under the target *)
              match Doc.get_block st.doc block_id with
              | Some blk ->
                  let len = String.length blk.content in
                  let pos = max 0 (min len caret_pos) in
                  let before = String.sub blk.content 0 pos in
                  let after = String.sub blk.content pos (len - pos) in
                  let nb = Ops.make_block ~now after in
                  let d1 = Ops.put_block st.doc nb in
                  let d2 =
                    Ops.put_block d1
                      {
                        blk with
                        content = before;
                        collapsed = false;
                        children = nb.id :: blk.children;
                        updated_at = now;
                      }
                  in
                  (d2, Some { Ops.block_id = nb.id; caret = `Start })
              | None -> (st.doc, None)
            else Ops.split_block ~now st.doc ~block_id ~caret_pos
          in
          st.doc <- doc';
          (match focus_opt with
          | Some fh ->
              st.focused <-
                Some
                  {
                    pane;
                    embed_host;
                    block_id = fh.block_id;
                    mode = State.Wysiwyg;
                    caret = (fh.caret :> State.caret_pos);
                  }
          | None -> ());
          notify_and_render ())
    | State.Split_block_explicit
        { pane; embed_host; block_id; at_start; before_content; after_content } ->
        if is_block_editable inst block_id then (
          State.push_undo st;
          let doc', focus_opt =
            if inst.cfg.mode = `Edit && block_id = inst.cfg.target_block_id then
              match Doc.get_block st.doc block_id with
              | Some blk ->
                  let nb = Ops.make_block ~now after_content in
                  let d1 = Ops.put_block st.doc nb in
                  let d2 =
                    Ops.put_block d1
                      {
                        blk with
                        content = before_content;
                        collapsed = false;
                        children = nb.id :: blk.children;
                        updated_at = now;
                      }
                  in
                  let fid = if at_start then block_id else nb.id in
                  (d2, Some { Ops.block_id = fid; caret = `Start })
              | None -> (st.doc, None)
            else
              Ops.split_block_explicit ~now ~at_start st.doc ~block_id
                ~before_content ~after_content
          in
          st.doc <- doc';
          (match focus_opt with
          | Some fh ->
              st.focused <-
                Some
                  {
                    pane;
                    embed_host;
                    block_id = fh.block_id;
                    mode = State.Wysiwyg;
                    caret = (fh.caret :> State.caret_pos);
                  }
          | None -> ());
          notify_and_render ())
    | State.Backspace_start { pane; embed_host; block_id; _ } ->
        if is_block_editable inst block_id then (
          let prop_roots = proposed_roots_in_order inst in
          let is_only_root =
            match prop_roots with [ only ] when only = block_id -> true | _ -> false
          in
          let is_first_root =
            match prop_roots with hd :: _ when hd = block_id -> true | _ -> false
          in
          if is_only_root || is_first_root then ()
          else
            let editable_order = collect_editable_ids st.doc prop_roots in
            let prev_editable =
              let rec find prev = function
                | [] -> None
                | x :: _ when x = block_id -> prev
                | x :: xs -> find (Some x) xs
              in
              find None editable_order
            in
            match prev_editable with
            | None -> ()
            | Some prev_id -> (
                match (Doc.get_block st.doc prev_id, Doc.get_block st.doc block_id) with
                | Some pb, Some cb ->
                    State.push_undo st;
                    let merge_pos = String.length pb.content in
                    let merged = pb.content ^ cb.content in
                    let d1 = Ops.update_block_content ~now st.doc prev_id merged in
                    let d2 =
                      (* Reparent cb's children onto pb if any *)
                      if cb.children = [] then fst (Ops.delete_block ~now d1 block_id)
                      else
                        let pb2 = Option.get (Doc.get_block d1 prev_id) in
                        let d_p =
                          Ops.put_block d1
                            { pb2 with children = pb2.children @ cb.children; collapsed = false }
                        in
                        let d_clear =
                          Ops.put_block d_p { cb with children = [] }
                        in
                        fst (Ops.delete_block ~now d_clear block_id)
                    in
                    st.doc <- d2;
                    st.focused <-
                      Some
                        {
                          pane;
                          embed_host;
                          block_id = prev_id;
                          mode = State.Wysiwyg;
                          caret = `Pos merge_pos;
                        };
                    notify_and_render ()
                | _ -> ()))
    | State.Indent_block { pane; embed_host; block_id; caret_pos } ->
        if is_block_editable inst block_id then (
          (* Never indent into a read-only context sibling *)
          let prev_sib_is_ctx =
            match Doc.find_parent st.doc block_id with
            | None -> true
            | Some p -> (
                let kids = Ops.get_children st.doc p in
                match Ops.list_index_of block_id kids with
                | Some i when i > 0 -> is_ctx_id (List.nth kids (i - 1))
                | _ -> true)
          in
          if not prev_sib_is_ctx then (
            State.push_undo st;
            st.doc <- Ops.indent_block ~now st.doc block_id;
            st.focused <-
              Some
                {
                  pane;
                  embed_host;
                  block_id;
                  mode = State.Wysiwyg;
                  caret = `Pos caret_pos;
                };
            notify_and_render ()))
    | State.Outdent_block { pane; embed_host; block_id; caret_pos; _ } ->
        if is_block_editable inst block_id then (
          (* Never outdent above the proposal container *)
          let already_at_root = List.mem block_id (proposed_roots_in_order inst) in
          if not already_at_root then (
            let zoom_opt =
              match inst.cfg.parent_block_id with
              | Some _ -> Some parent_ctx_id
              | None -> None
            in
            State.push_undo st;
            st.doc <- Ops.outdent_block ~now ?zoom_block_id:zoom_opt st.doc block_id;
            st.focused <-
              Some
                {
                  pane;
                  embed_host;
                  block_id;
                  mode = State.Wysiwyg;
                  caret = `Pos caret_pos;
                };
            notify_and_render ()))
    | State.Move_block { pane; embed_host; block_id; delta; caret_pos } ->
        if is_block_editable inst block_id then (
          let is_root = List.mem block_id (proposed_roots_in_order inst) in
          if is_root && List.length (proposed_roots_in_order inst) = 1 then (
            if nudge_proposed_blocks inst ~delta then (
              st.focused <-
                Some
                  {
                    pane;
                    embed_host;
                    block_id;
                    mode = State.Wysiwyg;
                    caret = `Pos caret_pos;
                  };
              notify_and_render ()))
          else (
            State.push_undo st;
            st.doc <- Ops.move_block_sibling st.doc block_id ~delta;
            st.focused <-
              Some
                {
                  pane;
                  embed_host;
                  block_id;
                  mode = State.Wysiwyg;
                  caret = `Pos caret_pos;
                };
            notify_and_render ()))
    | State.Drop_block { source_id; target_id; placement } ->
        if is_block_editable inst source_id && source_id <> target_id then (
          let allow =
            if not (is_ctx_id target_id) then true
            else
              match (real_id_of_sib target_id, placement) with
              | Some _, (Ops.Before | Ops.After) ->
                  List.mem source_id (proposed_roots_in_order inst)
              | _ -> false
          in
          if allow then (
            State.push_undo st;
            st.doc <-
              Ops.move_block_to ~now st.doc ~source_id ~target_id ~placement;
            notify_and_render ()))
    | State.Move_focus_vertical { pane; embed_host; block_id; delta; _ } ->
        let editable = collect_editable_ids st.doc (proposed_roots_in_order inst) in
        (match Ops.list_index_of block_id editable with
        | Some i ->
            let j = i + delta in
            if j >= 0 && j < List.length editable then (
              let next_id = List.nth editable j in
              st.focused <-
                Some
                  {
                    pane;
                    embed_host;
                    block_id = next_id;
                    mode = State.Wysiwyg;
                    caret = `End;
                  };
              render_instance inst dispatch)
        | None -> ())
    | State.Toggle_todo block_id ->
        if is_block_editable inst block_id then (
          State.push_undo st;
          st.doc <- Ops.toggle_todo ~now st.doc block_id;
          notify_and_render ())
    | State.Toggle_tag { block_id; tag } ->
        if is_block_editable inst block_id then (
          State.push_undo st;
          st.doc <- Ops.toggle_block_tag ~now ~tag st.doc block_id;
          notify_and_render ())
    | State.Toggle_collapse block_id ->
        if not (is_ctx_id block_id) then (
          st.doc <- Ops.toggle_collapse st.doc block_id;
          render_instance inst dispatch)
    | State.Delete_block { block_id; _ } ->
        if is_block_editable inst block_id then (
          let prop_roots = proposed_roots_in_order inst in
          let is_only_root =
            match prop_roots with [ only ] when only = block_id -> true | _ -> false
          in
          if not is_only_root then (
            State.push_undo st;
            st.doc <- fst (Ops.delete_block ~now st.doc block_id);
            st.focused <- None;
            notify_and_render ()))
    | State.Paste_outline
        { pane; embed_host; block_id; prefix; suffix; all_selected; raw_text } -> (
        if is_block_editable inst block_id then
          match Markdown.parse_pasted_outline raw_text with
          | None -> ()
          | Some (nodes, is_bulleted) ->
              State.push_undo st;
              let doc', focus_opt =
                Ops.paste_outline ~now st.doc ~target_block_id:block_id ~prefix
                  ~suffix ~all_selected ~is_bulleted nodes
              in
              st.doc <- doc';
              (match focus_opt with
              | Some fh ->
                  st.focused <-
                    Some
                      {
                        pane;
                        embed_host;
                        block_id = fh.block_id;
                        mode = State.Wysiwyg;
                        caret = (fh.caret :> State.caret_pos);
                      }
              | None -> ());
              notify_and_render ())
    | State.Open_slash_menu pm ->
        if is_block_editable inst pm.block_id then (
          st.slash_menu <- Some pm;
          st.link_menu <- None;
          render_floating inst dispatch)
    | State.Update_slash_selection idx ->
        (match st.slash_menu with
        | Some sm ->
            st.slash_menu <- Some { sm with selected = idx };
            render_floating inst dispatch
        | None -> ())
    | State.Close_slash_menu ->
        if Option.is_some st.slash_menu then (
          st.slash_menu <- None;
          render_floating inst dispatch)
    | State.Exec_slash_command { pane; embed_host; block_id; cmd_id } -> (
        st.slash_menu <- None;
        if is_block_editable inst block_id then
          match Doc.get_block st.doc block_id with
          | None -> render_floating inst dispatch
          | Some blk ->
              State.push_undo st;
              let cleaned = Outliner_view.strip_trailing_slash_token blk.content in
              let next_content =
                match cmd_id with
                | "todo" -> Syntax.set_todo_state cleaned Syntax.Todo
                | "today-tag" -> Syntax.add_tag ~tag:"today" cleaned
                | "pomo25" -> Syntax.ensure_pomo ~minutes:25 cleaned
                | "pomo15" -> Syntax.ensure_pomo ~minutes:15 cleaned
                | "pomo50" -> Syntax.ensure_pomo ~minutes:50 cleaned
                | "h2" -> "## " ^ (Syntax.parse_block_meta cleaned).body
                | "h3" -> "### " ^ (Syntax.parse_block_meta cleaned).body
                | _ -> cleaned
              in
              st.doc <- Ops.update_block_content ~now st.doc block_id next_content;
              st.focused <-
                Some { pane; embed_host; block_id; mode = State.Wysiwyg; caret = `End };
              notify_and_render ())
    | State.Open_link_menu pm ->
        if is_block_editable inst pm.block_id then (
          st.link_menu <- Some pm;
          st.slash_menu <- None;
          render_floating inst dispatch)
    | State.Update_link_selection idx ->
        (match st.link_menu with
        | Some lm ->
            st.link_menu <- Some { lm with selected = idx };
            render_floating inst dispatch
        | None -> ())
    | State.Close_link_menu ->
        if Option.is_some st.link_menu then (
          st.link_menu <- None;
          render_floating inst dispatch)
    | State.Exec_link_complete { pane; embed_host; block_id; title } -> (
        st.link_menu <- None;
        if is_block_editable inst block_id then
          match Doc.get_block st.doc block_id with
          | None -> render_floating inst dispatch
          | Some blk ->
              State.push_undo st;
              let next_content = Outliner_view.complete_link_token blk.content title in
              let doc, _ = Ops.ensure_page ~now st.doc title in
              st.doc <- Ops.update_block_content ~now doc block_id next_content;
              st.focused <-
                Some { pane; embed_host; block_id; mode = State.Wysiwyg; caret = `End };
              notify_and_render ())
    | State.Undo -> (
        if not inst.read_only then
          match st.undo_stack with
          | prev :: rest ->
              st.redo_stack <- st.doc :: st.redo_stack;
              st.undo_stack <- rest;
              st.doc <- prev;
              st.focused <- None;
              notify_and_render ()
          | [] -> ())
    | State.Redo -> (
        if not inst.read_only then
          match st.redo_stack with
          | next :: rest ->
              st.undo_stack <- st.doc :: st.undo_stack;
              st.redo_stack <- rest;
              st.doc <- next;
              st.focused <- None;
              notify_and_render ()
          | [] -> ())
    | _ -> ()
  in
  dispatch

let mount_proposal (tree_el : Dom_html.divElement Js.t)
    (popup_el : Dom_html.divElement Js.t) (json_str : string)
    (on_change_js : Js.Unsafe.any) =
  let j = try Yojson.Safe.from_string json_str with _ -> `Assoc [] in
  let cfg = parse_proposal_config j in
  let doc, _prop_roots = build_doc_from_config cfg in
  let today =
    let d = new%js Js.date_now in
    Date.make ~year:d##getFullYear ~month:(d##getMonth + 1) ~day:d##getDate
  in
  let prefs : Storage.ui_prefs =
    {
      theme = `Light;
      right_open = false;
      right_width = 280;
      left_open = false;
      muted = true;
      last_page_id = Some cfg.page_id;
    }
  in
  let st = State.init ~loading:true ~doc ~prefs ~today () in
  st.main_view <- State.Page_view { page_id = cfg.page_id; zoom_block_id = None };
  let sib_text_by_id = Hashtbl.create 16 in
  List.iter
    (fun s -> Hashtbl.replace sib_text_by_id s.s_block_id s.s_content)
    (cfg.siblings_before @ cfg.siblings_after);
  let on_change () =
    if Js.to_string (Js.typeof on_change_js) = "function" then
      ignore (Js.Unsafe.fun_call on_change_js [||])
  in
  let inst =
    {
      cfg;
      st;
      tree_el;
      popup_el;
      on_change;
      read_only = false;
      sib_text_by_id;
    }
  in
  active_inst := Some inst;
  let dispatch = make_dispatch inst in
  render_instance inst dispatch;
  Yojson.Safe.to_string (export_state_json inst)

let () =
  (* Global Cmd/Ctrl+Z undo/redo when editing inside the proposal widget *)
  ignore
    (Dom_html.addEventListener Dom_html.document Dom_html.Event.keydown
       (Dom_html.handler (fun ev ->
            match !active_inst with
            | None -> Js._true
            | Some inst ->
                let meta = Js.to_bool ev##.metaKey || Js.to_bool ev##.ctrlKey in
                let shift = Js.to_bool ev##.shiftKey in
                let key =
                  Js.Optdef.case ev##.key (fun () -> "") Js.to_string
                  |> String.lowercase_ascii
                in
                if meta && key = "z" && not inst.read_only then (
                  Dom.preventDefault ev;
                  let dispatch = make_dispatch inst in
                  dispatch (if shift then State.Redo else State.Undo);
                  Js._false)
                else Js._true))
       Js._false);

  let api =
    Js.Unsafe.obj
      [|
        ( "mount",
          Js.Unsafe.inject
            (Js.wrap_callback (fun tree_el popup_el json_s on_change ->
                 Js.string
                   (mount_proposal tree_el popup_el (Js.to_string json_s)
                      on_change))) );
        ( "getState",
          Js.Unsafe.inject
            (Js.wrap_callback (fun () ->
                 match !active_inst with
                 | Some inst ->
                     Js.string (Yojson.Safe.to_string (export_state_json inst))
                 | None -> Js.string "{}")) );
        ( "moveUp",
          Js.Unsafe.inject
            (Js.wrap_callback (fun () ->
                 match !active_inst with
                 | Some inst ->
                     if nudge_proposed_blocks inst ~delta:(-1) then (
                       let dispatch = make_dispatch inst in
                       render_instance inst dispatch;
                       inst.on_change ());
                     Js.string (Yojson.Safe.to_string (export_state_json inst))
                 | None -> Js.string "{}")) );
        ( "moveDown",
          Js.Unsafe.inject
            (Js.wrap_callback (fun () ->
                 match !active_inst with
                 | Some inst ->
                     if nudge_proposed_blocks inst ~delta:1 then (
                       let dispatch = make_dispatch inst in
                       render_instance inst dispatch;
                       inst.on_change ());
                     Js.string (Yojson.Safe.to_string (export_state_json inst))
                 | None -> Js.string "{}")) );
        ( "reset",
          Js.Unsafe.inject
            (Js.wrap_callback (fun () ->
                 match !active_inst with
                 | Some inst when not inst.read_only ->
                     let doc, _ = build_doc_from_config inst.cfg in
                     inst.st.doc <- doc;
                     inst.st.focused <- None;
                     inst.st.undo_stack <- [];
                     inst.st.redo_stack <- [];
                     let dispatch = make_dispatch inst in
                     render_instance inst dispatch;
                     inst.on_change ();
                     Js.string (Yojson.Safe.to_string (export_state_json inst))
                 | Some inst ->
                     Js.string (Yojson.Safe.to_string (export_state_json inst))
                 | None -> Js.string "{}")) );
        ( "setReadOnly",
          Js.Unsafe.inject
            (Js.wrap_callback (fun flag ->
                 match !active_inst with
                 | Some inst ->
                     inst.read_only <- Js.to_bool flag;
                     if inst.read_only then (
                       inst.st.focused <- None;
                       inst.st.slash_menu <- None;
                       inst.st.link_menu <- None);
                     let dispatch = make_dispatch inst in
                     render_instance inst dispatch
                 | None -> ())) );
        ( "focusFirst",
          Js.Unsafe.inject
            (Js.wrap_callback (fun () ->
                 match !active_inst with
                 | Some inst when not inst.read_only -> (
                     match proposed_roots_in_order inst with
                     | bid :: _ ->
                         let dispatch = make_dispatch inst in
                         dispatch
                           (State.Focus_block
                              {
                                pane = State.Main_pane;
                                embed_host = None;
                                block_id = bid;
                                mode = State.Wysiwyg;
                                caret = `End;
                              })
                     | [] -> ())
                 | _ -> ())) );
      |]
  in
  Js.Unsafe.set Js.Unsafe.global (Js.string "CocyrusOutlineApp") api
