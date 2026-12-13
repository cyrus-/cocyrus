open Cocyrus_core

let test_date () =
  let d = Date.make ~year:2026 ~month:11 ~day:28 in
  Alcotest.(check string) "iso" "2026-11-28" (Date.to_iso d);
  Alcotest.(check int) "dow Saturday" 6 (Date.day_of_week d);
  Alcotest.(check string) "long" "Saturday, November 28, 2026" (Date.format_long d);
  let next = Date.add_days d 3 in
  Alcotest.(check string) "cross month" "2026-12-01" (Date.to_iso next);
  let prev = Date.add_days (Date.make ~year:2024 ~month:3 ~day:1) (-1) in
  Alcotest.(check string) "leap year Feb 29" "2024-02-29" (Date.to_iso prev);
  Alcotest.(check int) "calendar grid 42" 42
    (List.length (Date.month_calendar_grid ~year:2026 ~month:11))

let test_syntax () =
  let m1 = Syntax.parse_block_meta "TODO Ship [[cocyrus]] #high {{pomo:25}}" in
  Alcotest.(check bool) "is todo" true
    (m1.todo = Some (Syntax.Todo, Syntax.Logseq_style));
  Alcotest.(check (option int)) "pomo 25" (Some 25)
    (Syntax.extract_pomo_minutes "TODO Ship [[cocyrus]] {{pomo:25}}");
  Alcotest.(check (option int)) "roam pomo" (Some 15)
    (Syntax.extract_pomo_minutes "{{[[TODO]]}} Focus {{[[POMO]]:15}}");
  Alcotest.(check string) "toggle roam todo" "{{[[DONE]]}} Task"
    (Syntax.toggle_todo "{{[[TODO]]}} Task");
  Alcotest.(check string) "toggle plain to todo" "TODO Hello"
    (Syntax.toggle_todo "Hello");
  Alcotest.(check string) "toggle todo to done" "DONE Hello"
    (Syntax.toggle_todo "TODO Hello");
  Alcotest.(check (list string)) "extract page links"
    [ "cocyrus"; "high" ]
    (Syntax.extract_page_links "TODO Ship [[cocyrus]] #high");
  Alcotest.(check (list string)) "extract block refs"
    [ "b_1abc" ]
    (Syntax.extract_block_refs "((b_1abc)) {{pomo:25}}");
  let tagged = Syntax.toggle_tag ~tag:"today" "TODO Ship feature #high" in
  Alcotest.(check bool) "has #today after add" true
    (Syntax.has_tag ~tag:"today" tagged);
  let untagged = Syntax.toggle_tag ~tag:"today" tagged in
  Alcotest.(check bool) "removed #today" false
    (Syntax.has_tag ~tag:"today" untagged);
  Alcotest.(check string) "clean untagged string" "TODO Ship feature #high" untagged;
  (* WYSIWYG decompose / recompose lossless roundtrip *)
  let raw_full = "TODO Design [[Automerge Sync]] schema #cocyrus #today {{pomo:25}}" in
  let parts = Syntax.decompose_wysiwyg raw_full in
  Alcotest.(check string) "wysiwyg body strips TODO, #today, pomo"
    "Design [[Automerge Sync]] schema #cocyrus" parts.body;
  Alcotest.(check bool) "wysiwyg preserves has_today" true parts.has_today;
  Alcotest.(check (option int)) "wysiwyg preserves pomo" (Some 25) parts.pomo;
  Alcotest.(check string) "wysiwyg recompose lossless" raw_full
    (Syntax.recompose_wysiwyg parts);
  let edited = Syntax.recompose_wysiwyg { parts with body = "Refine [[Automerge Sync]] schema #cocyrus" } in
  Alcotest.(check string) "wysiwyg edit keeps TODO/#today/pomo"
    "TODO Refine [[Automerge Sync]] schema #cocyrus #today {{pomo:25}}" edited;
  Alcotest.(check bool) "horizontal rule ---" true (Syntax.is_horizontal_rule "---");
  Alcotest.(check bool) "horizontal rule padded" true (Syntax.is_horizontal_rule "  ----  ");
  Alcotest.(check bool) "not horizontal rule" false (Syntax.is_horizontal_rule "--- heading");
  (* Inline Markdown images ![alt](url) *)
  let img_toks = Syntax.parse_inline "See ![diagram](api/media/abc123.png) and ![](https://example.com/x.jpg)" in
  let imgs =
    List.filter_map
      (function Syntax.Image { alt; url } -> Some (alt, url) | _ -> None)
      img_toks
  in
  Alcotest.(check (list (pair string string))) "parses inline images"
    [ ("diagram", "api/media/abc123.png"); ("", "https://example.com/x.jpg") ]
    imgs;
  Alcotest.(check string) "plain_label for image-only block" "[image]"
    (Syntax.plain_label "![image](api/media/abc123.png)");
  Alcotest.(check string) "plain_label for text + image block" "Whiteboard notes"
    (Syntax.plain_label "Whiteboard notes ![image](api/media/abc123.png)");
  Alcotest.(check (option int)) "{{toc}} defaults to H1-H2" (Some 2)
    (Syntax.parse_toc_block "{{toc}}");
  Alcotest.(check (option int)) "{{outline}} defaults to H1-H2" (Some 2)
    (Syntax.parse_toc_block "  {{ OUTLINE }}  ");
  Alcotest.(check (option int)) "{{toc:3}} allows H1-H3" (Some 3)
    (Syntax.parse_toc_block "{{toc:3}}");
  Alcotest.(check (option int)) "{{toc:9}} rejected" None
    (Syntax.parse_toc_block "{{toc:9}}");
  Alcotest.(check (option int)) "normal text not toc" None
    (Syntax.parse_toc_block "TODO read {{toc}} later")

let test_outliner_ops () =
  Id.set_deterministic_seed 42;
  let now = 1700000000.0 in
  let today = Date.make ~year:2026 ~month:11 ~day:28 in
  let doc = Seed.create_initial_doc ~today ~now in
  let today_id = Id.daily_page_id "2026-11-28" in
  let page = Option.get (Doc.get_page doc today_id) in
  Alcotest.(check bool) "today has sections" true (List.length page.children >= 4);

  (* Split a block *)
  let doc, new_id =
    Ops.append_block_to_page ~now ~content:"Hello World" doc ~page_id:today_id
      ~zoom_block_id:None
  in
  let doc, focus = Ops.split_block ~now doc ~block_id:new_id ~caret_pos:5 in
  let b1 = Option.get (Doc.get_block doc new_id) in
  Alcotest.(check string) "split before" "Hello" b1.content;
  let b2_id = (Option.get focus).block_id in
  let b2 = Option.get (Doc.get_block doc b2_id) in
  Alcotest.(check string) "split after" " World" b2.content;

  (* Indent b2 under b1, then outdent back *)
  let doc = Ops.indent_block ~now doc b2_id in
  let b1_after = Option.get (Doc.get_block doc new_id) in
  Alcotest.(check (list string)) "indented child" [ b2_id ] b1_after.children;
  let doc = Ops.outdent_block ~now doc b2_id in
  let b1_out = Option.get (Doc.get_block doc new_id) in
  Alcotest.(check (list string)) "outdented child" [] b1_out.children;

  (* Backspace at start merges b2 back into b1 *)
  let doc, mfocus =
    Ops.backspace_at_start ~now doc ~page_id:today_id ~zoom_block_id:None
      ~block_id:b2_id
  in
  let b1_merged = Option.get (Doc.get_block doc new_id) in
  Alcotest.(check string) "merged text" "Hello World" b1_merged.content;
  Alcotest.(check bool) "merged caret" true
    (mfocus = Some { Ops.block_id = new_id; caret = `Pos 5 });

  (* Drag-and-drop move_block_to: Inside, Before, After, and cycle guard *)
  let doc, drag_a =
    Ops.append_block_to_page ~now ~content:"Drag A" doc ~page_id:today_id
      ~zoom_block_id:None
  in
  let doc, drag_b =
    Ops.append_block_to_page ~now ~content:"Drag B" doc ~page_id:today_id
      ~zoom_block_id:None
  in
  let doc =
    Ops.move_block_to ~now doc ~source_id:drag_b ~target_id:drag_a
      ~placement:Ops.Inside
  in
  let a_blk = Option.get (Doc.get_block doc drag_a) in
  Alcotest.(check (list string)) "drag B inside A" [ drag_b ] a_blk.children;
  (* Cycle guard: moving A inside its own child B must be a no-op *)
  let doc =
    Ops.move_block_to ~now doc ~source_id:drag_a ~target_id:drag_b
      ~placement:Ops.Inside
  in
  let b_blk = Option.get (Doc.get_block doc drag_b) in
  Alcotest.(check (list string)) "cycle guard blocks moving parent into child" [] b_blk.children;
  (* Drag B before A *)
  let doc =
    Ops.move_block_to ~now doc ~source_id:drag_b ~target_id:drag_a
      ~placement:Ops.Before
  in
  let page_after = Option.get (Doc.get_page doc today_id) in
  let idx_b = Option.get (Ops.list_index_of drag_b page_after.children) in
  let idx_a = Option.get (Ops.list_index_of drag_a page_after.children) in
  Alcotest.(check bool) "drag B before A" true (idx_b + 1 = idx_a);

  (* Multi-block batch operations: todo toggle, tag toggle, markdown export, delete *)
  let doc, m1 =
    Ops.append_block_to_page ~now ~content:"TODO Batch 1" doc ~page_id:today_id
      ~zoom_block_id:None
  in
  let doc, m2 =
    Ops.append_block_to_page ~now ~content:"TODO Batch 2" doc ~page_id:today_id
      ~zoom_block_id:None
  in
  let doc = Ops.toggle_todo_blocks ~now doc [ m1; m2 ] in
  Alcotest.(check string) "batch toggle marks both DONE (1)" "DONE Batch 1"
    (Option.get (Doc.get_block doc m1)).content;
  Alcotest.(check string) "batch toggle marks both DONE (2)" "DONE Batch 2"
    (Option.get (Doc.get_block doc m2)).content;
  let doc = Ops.toggle_tag_blocks ~now ~tag:"today" doc [ m1; m2 ] in
  Alcotest.(check bool) "batch tag adds #today to both" true
    (Syntax.has_tag ~tag:"today" (Option.get (Doc.get_block doc m1)).content
    && Syntax.has_tag ~tag:"today" (Option.get (Doc.get_block doc m2)).content);
  let md = Ops.export_blocks_markdown doc [ m1; m2 ] in
  Alcotest.(check bool) "markdown export contains both" true
    (Doc.contains_ci ~needle:"Batch 1" md && Doc.contains_ci ~needle:"Batch 2" md);
  let doc = Ops.delete_blocks ~now doc [ m1; m2 ] in
  Alcotest.(check bool) "batch delete removes both" true
    (Option.is_none (Doc.get_block doc m1) && Option.is_none (Doc.get_block doc m2));

  (* Enter on a TODO or DONE item defaults the new sibling to TODO *)
  let doc, td1 =
    Ops.append_block_to_page ~now ~content:"DONE Finished task" doc
      ~page_id:today_id ~zoom_block_id:None
  in
  let doc, f_td =
    Ops.split_block_explicit ~now ~at_start:false doc ~block_id:td1
      ~before_content:"DONE Finished task" ~after_content:""
  in
  let td2 = (Option.get f_td).block_id in
  Alcotest.(check string) "Enter after DONE defaults to TODO" "TODO "
    (Option.get (Doc.get_block doc td2)).content;

  (* Enter at beginning of an item with subitems inserts new item BEFORE it
     and keeps ALL subitems beneath the original item! *)
  let doc, parent_item =
    Ops.append_block_to_page ~now ~content:"TODO Parent task" doc
      ~page_id:today_id ~zoom_block_id:None
  in
  let doc, sub_item =
    Ops.append_block_to_parent ~now ~content:"Subitem note" doc
      (Doc.Block_parent parent_item)
  in
  let doc, f_start =
    Ops.split_block_explicit ~now ~at_start:true doc ~block_id:parent_item
      ~before_content:"TODO " ~after_content:"Parent task"
  in
  let orig_after = Option.get (Doc.get_block doc parent_item) in
  Alcotest.(check string) "original item keeps full content" "TODO Parent task"
    orig_after.content;
  Alcotest.(check (list string)) "original item keeps all subitems" [ sub_item ]
    orig_after.children;
  let page_kids = (Option.get (Doc.get_page doc today_id)).children in
  let orig_idx = Option.get (Ops.list_index_of parent_item page_kids) in
  let inserted_above_id = List.nth page_kids (orig_idx - 1) in
  Alcotest.(check string) "focus moves to newly inserted entry above"
    inserted_above_id (Option.get f_start).block_id;
  let inserted_above = Option.get (Doc.get_block doc inserted_above_id) in
  Alcotest.(check string) "new item inserted above inherits TODO" "TODO "
    inserted_above.content;
  Alcotest.(check (list string)) "new item inserted above has NO subitems" []
    inserted_above.children;

  (* insert_or_focus_after_block inserts a regular block below, and reuses empty *)
  let doc, below1 = Ops.insert_or_focus_after_block ~now doc parent_item in
  let below1_id = Option.get below1 in
  Alcotest.(check string) "inserted below is empty" ""
    (Option.get (Doc.get_block doc below1_id)).content;
  let doc, below2 = Ops.insert_or_focus_after_block ~now doc parent_item in
  Alcotest.(check (option string)) "second call reuses existing empty sibling"
    (Some below1_id) below2;

  (* apply_template preserves collapsed state of template blocks *)
  let tmpl_id = doc.settings.daily_template_id in
  let tmpl_page = Option.get (Doc.get_page doc tmpl_id) in
  let first_tmpl_bid = List.hd tmpl_page.children in
  let doc = Ops.toggle_collapse doc first_tmpl_bid in
  let doc, next_day =
    Ops.ensure_daily_page ~now doc (Date.next_day today)
  in
  let doc, first_cloned =
    Ops.apply_template ~now doc ~template_id:tmpl_id ~target_page_id:next_day.id
  in
  let cloned_blk = Option.get (Doc.get_block doc (Option.get first_cloned)) in
  Alcotest.(check bool) "apply_template preserves collapsed state" true
    cloned_blk.collapsed;

  (* Archiving hides a block from visible_block_ids & Query.eval unless drawer expanded,
     and strips #today so unarchiving later won't re-inject it into Today *)
  let doc = Ops.toggle_block_tag ~now ~tag:"today" doc sub_item in
  Alcotest.(check bool) "sub_item has #today before archive" true
    (Syntax.has_tag ~tag:"today" (Option.get (Doc.get_block doc sub_item)).content);
  let doc = Ops.toggle_archive ~now doc sub_item in
  Alcotest.(check bool) "archiving removes #today tag" false
    (Syntax.has_tag ~tag:"today" (Option.get (Doc.get_block doc sub_item)).content);
  let parent_after = Option.get (Doc.get_block doc parent_item) in
  Alcotest.(check int) "parent counts 1 archived child" 1
    (Doc.count_archived_children doc parent_after.children);
  let vis_closed =
    Doc.visible_block_ids doc ~page_id:today_id ~zoom_block_id:None
  in
  Alcotest.(check bool) "archived child hidden when drawer closed" false
    (List.mem sub_item vis_closed);
  let vis_open =
    Doc.visible_block_ids
      ~expanded_archives:(Doc.StringSet.singleton parent_item)
      doc ~page_id:today_id ~zoom_block_id:None
  in
  Alcotest.(check bool) "archived child visible when parent drawer expanded" true
    (List.mem sub_item vis_open);
  ignore doc

let test_queries () =
  Id.set_deterministic_seed 99;
  let now = 1700000000.0 in
  let today = Date.make ~year:2026 ~month:11 ~day:28 in
  let doc = Seed.create_initial_doc ~today ~now in

  let q1 =
    Option.get (Query.parse_block {|{{query: under:"Professional Popcorn" todo}}|} )
  in
  let res1 = Query.eval doc ~context_date:today ~self_block_id:"none" q1 in
  Alcotest.(check int) "Professional Popcorn todo matches 3 items" 3
    (List.length res1);

  let q2 =
    Option.get (Query.parse_block {|{{query: under:"Personal Projects" #today}}|} )
  in
  let res2 = Query.eval doc ~context_date:today ~self_block_id:"none" q2 in
  Alcotest.(check int) "Personal Projects #today matches 2 items" 2
    (List.length res2);

  let q3 =
    Option.get
      (Query.parse_block {|{{embed: from:[[Long-Term Todos]] under:"Personal Projects" todo}}|})
  in
  let res3 = Query.eval doc ~context_date:today ~self_block_id:"none" q3 in
  Alcotest.(check int) "from + under + todo matches 3 open items" 3 (List.length res3);

  (* find_insert_parent locates the matching category heading *)
  let target_parent = Query.find_insert_parent doc q1 in
  Alcotest.(check bool) "insert parent resolves to Professional Popcorn heading" true
    (match target_parent with Some (Doc.Block_parent _) -> true | _ -> false);

  (* seed_affixes pre-seeds TODO + #today for new embedded items *)
  let pref, suff = Query.seed_affixes q2 in
  Alcotest.(check string) "seed prefix for #today" "" pref;
  Alcotest.(check string) "seed suffix for #today" " #today" suff;
  let pref3, _ = Query.seed_affixes q3 in
  Alcotest.(check string) "seed prefix for todo" "TODO " pref3;

  (* Enter inside a live transcluded query seeds TODO + required filter tags
     (both at end AND mid-line!) so the new item stays inside Query.eval *)
  let second_res = List.nth res2 1 in
  let ensure_q2 = Query.ensure_matches_query ~context_date:today q2 in
  let doc, f_mid =
    Ops.split_block_explicit ~now ~ensure_query:ensure_q2 ~at_start:false doc
      ~block_id:second_res.block.id
      ~before_content:"TODO Export existing #today"
      ~after_content:"Roam graph"
  in
  let mid_id = (Option.get f_mid).block_id in
  let mid_blk = Option.get (Doc.get_block doc mid_id) in
  Alcotest.(check bool) "mid-line split inside query keeps TODO and #today" true
    (Option.is_some (Syntax.parse_block_meta mid_blk.content).todo
    && Syntax.has_tag ~tag:"today" mid_blk.content);
  let res2_mid = Query.eval doc ~context_date:today ~self_block_id:"none" q2 in
  Alcotest.(check bool) "newly split block still matches query filter" true
    (List.exists (fun (r : Query.result) -> r.block.id = mid_id) res2_mid);

  (* Toggling #today dynamically updates query results *)
  let first_res = List.hd res2 in
  let doc = Ops.toggle_block_tag ~now ~tag:"today" doc first_res.block.id in
  let res2_after = Query.eval doc ~context_date:today ~self_block_id:"none" q2 in
  Alcotest.(check int) "untagging #today removes item from query live" 2
    (List.length res2_after);

  (* Query.page_stats includes todos embedded via {{query: ...}} *)
  let today_id = Id.daily_page_id "2026-11-28" in
  let stats = Query.page_stats doc ~today today_id in
  Alcotest.(check bool) "page_stats includes embedded todos" true
    (stats.todos_open >= 5)

let test_codec_roundtrip () =
  Id.set_deterministic_seed 7;
  let now = 1700000000000.0 in
  let today = Date.make ~year:2026 ~month:11 ~day:28 in
  let doc = Seed.create_initial_doc ~today ~now in
  let pomo : Doc.pomo_state =
    {
      active_block_id = Some "b_focus_1";
      mode = Doc.Focus;
      total_secs = 1500;
      remaining_secs = 900;
      running = true;
      started_at_ms = now;
      block_remaining = [ ("b_other", 420) ];
      session_id = "sess_1";
      last_completed_session_id = "sess_0";
      updated_at = now;
    }
  in
  let doc = { doc with pomo } in
  Alcotest.(check int) "wall-clock remaining after 65.4s" 835
    (Doc.effective_pomo_remaining ~now_ms:(now +. 65400.0) pomo);
  Alcotest.(check int) "wall-clock clamps at 0" 0
    (Doc.effective_pomo_remaining ~now_ms:(now +. 9999000.0) pomo);
  Alcotest.(check int) "paused remaining ignores wall-clock" 900
    (Doc.effective_pomo_remaining ~now_ms:(now +. 9999000.0)
       { pomo with running = false });
  let serialized = Codec.to_string doc in
  match Codec.of_string serialized with
  | Error e -> Alcotest.fail ("Codec decode failed: " ^ e)
  | Ok doc2 ->
      Alcotest.(check int) "page count matches"
        (Doc.StringMap.cardinal doc.pages)
        (Doc.StringMap.cardinal doc2.pages);
      Alcotest.(check int) "block count matches"
        (Doc.StringMap.cardinal doc.blocks)
        (Doc.StringMap.cardinal doc2.blocks);
      Alcotest.(check string) "todos page setting matches"
        doc.settings.backlog_page_id doc2.settings.backlog_page_id;
      Alcotest.(check (option string)) "synced pomo active_block_id roundtrips"
        (Some "b_focus_1") doc2.pomo.active_block_id;
      Alcotest.(check bool) "synced pomo running roundtrips"
        true doc2.pomo.running;
      Alcotest.(check int) "synced pomo remaining_secs roundtrips"
        900 doc2.pomo.remaining_secs;
      Alcotest.(check string) "synced pomo session_id roundtrips"
        "sess_1" doc2.pomo.session_id;
      Alcotest.(check (list (pair string int))) "synced block_remaining roundtrips"
        [ ("b_other", 420) ] doc2.pomo.block_remaining

let test_markdown_sync () =
  Id.set_deterministic_seed 42;
  let now = 1700000000.0 in
  let today = Date.make ~year:2026 ~month:11 ~day:28 in
  let doc = Seed.create_initial_doc ~today ~now in
  let todos_page =
    Option.get (Doc.get_page doc doc.settings.backlog_page_id)
  in
  let rel = Markdown.page_rel_path todos_page in
  Alcotest.(check string) "todos rel path" "Long-Term Todos.md" rel;
  let md = Markdown.export_page_md doc todos_page in

  (* 1. Reconciling unmodified Markdown is a 100% lossless ID-preserving no-op *)
  let orig_ids = Doc.subtree_ids doc todos_page.children in
  let doc_same = Markdown.reconcile_page_md ~now:(now +. 10.0) doc ~rel_path:rel ~md in
  let same_page = Option.get (Doc.get_page doc_same todos_page.id) in
  let same_ids = Doc.subtree_ids doc_same same_page.children in
  Alcotest.(check (list string)) "lossless roundtrip keeps identical block IDs"
    orig_ids same_ids;

  (* 2. Simulate an AI agent editing Long-Term Todos.md:
        - mark "Draft section 3 evaluation notes" DONE (preserving its block_id & pomo_done = 1!)
        - add a brand-new TODO under Deep Work *)
  let draft_before =
    List.find_map
      (fun bid ->
        match Doc.get_block doc bid with
        | Some b when Doc.contains_ci ~needle:"Draft section 3" b.content -> Some b
        | _ -> None)
      orig_ids
    |> Option.get
  in
  Alcotest.(check bool) "draft initially has pomo_done >= 1" true
    (draft_before.pomo_done >= 1);
  let replace_once ~needle ~with_ s =
    let nlen = String.length needle in
    let slen = String.length s in
    let rec find i =
      if i + nlen > slen then s
      else if String.sub s i nlen = needle then
        String.sub s 0 i ^ with_ ^ String.sub s (i + nlen) (slen - i - nlen)
      else find (i + 1)
    in
    find 0
  in
  let edited_md =
    md
    |> replace_once
         ~needle:"- TODO Draft section 3 evaluation notes"
         ~with_:"- DONE Draft section 3 evaluation notes"
    |> replace_once
         ~needle:"- ## Deep Work\n"
         ~with_:"- ## Deep Work\n  - TODO Agent-added task #today {{pomo:25}}\n"
  in
  let doc_edited =
    Markdown.reconcile_page_md ~now:(now +. 20.0) doc ~rel_path:rel ~md:edited_md
  in
  let draft_after = Option.get (Doc.get_block doc_edited draft_before.id) in
  Alcotest.(check bool) "agent edit preserves block_id and updates TODO -> DONE"
    true (Doc.contains_ci ~needle:"DONE Draft section 3" draft_after.content);
  Alcotest.(check int) "agent edit preserves pomo_done count"
    draft_before.pomo_done draft_after.pomo_done;
  let all_edited_ids =
    Doc.subtree_ids doc_edited
      (Option.get (Doc.get_page doc_edited todos_page.id)).children
  in
  let has_agent_task =
    List.exists
      (fun bid ->
        match Doc.get_block doc_edited bid with
        | Some b -> Doc.contains_ci ~needle:"Agent-added task" b.content
        | None -> false)
      all_edited_ids
  in
  Alcotest.(check bool) "agent-added task appears in Deep Work" true has_agent_task;

  (* 3. Creating a brand-new daily note file creates a Daily page *)
  let doc_new_daily =
    Markdown.reconcile_page_md ~now:(now +. 30.0) doc_edited
      ~rel_path:"daily/2026-12-01.md" ~md:"- TODO First December task\n"
  in
  let dec_page = Doc.get_page doc_new_daily (Id.daily_page_id "2026-12-01") in
  Alcotest.(check bool) "new daily markdown creates Daily page" true
    (match dec_page with Some { kind = Doc.Daily "2026-12-01"; _ } -> true | _ -> false)

let test_roam_import () =
  (* Verify Roam daily title parsing *)
  Alcotest.(check (option string)) "May 1st, 2026" (Some "2026-05-01")
    (Option.map Date.to_iso (Date.of_roam_title "May 1st, 2026"));
  Alcotest.(check (option string)) "November 29th, 2026" (Some "2026-11-29")
    (Option.map Date.to_iso (Date.of_roam_title "November 29th, 2026"));
  Alcotest.(check (option string)) "non-daily" None
    (Option.map Date.to_iso (Date.of_roam_title "daily routine"));

  (* Verify ^^highlight^^ and nested ^^**#tag**^^ syntax *)
  let hl_tags = Syntax.extract_tags "TODO ^^**#lift / #hike**^^ {{pomo:30}}" in
  Alcotest.(check bool) "extracts #lift inside ^^**...**^^" true
    (List.mem "lift" hl_tags && List.mem "hike" hl_tags);

  let sample_roam =
    {|[
      {"title": "April 30th, 2026", "uid": "04-30-2026", "children": [
        {"uid": "old1", "string": "{{[[TODO]]}} Old april item"}
      ]},
      {"title": "May 1st, 2026", "uid": "05-01-2026", "children": [
        {"uid": "d1", "string": "#morning routine", "heading": 2, "children": [
          {"uid": "d2", "string": "{{[[DONE]]}} ^^**brush**^^ {{[[POMO]]: 5}}", "props": {"POMO": 1700000000000}}
        ]},
        {"uid": "d_tasks", "string": "tasks", "children": [
          {"uid": "d_emb", "string": "{{embed-children: ((ROOT_TODO))}}"}
        ]}
      ]},
      {"title": "daily routine", "uid": "rt1", "children": [
        {"uid": "rt_wrap", "string": "DailyRoutine #roam/templates", "children": [
          {"uid": "rt_h", "string": "#morning routine", "heading": 2, "children": [
            {"uid": "rt_b1", "string": "{{[[TODO]]}} **triage** {{[[POMO]]: 10}}"}
          ]},
          {"uid": "rt_t", "string": "tasks", "children": [
            {"uid": "rt_e", "string": "{{embed-children: ((ROOT_TODO))}}"}
          ]}
        ]}
      ]},
      {"title": "popcorn", "uid": "pop1", "children": [
        {"uid": "ROOT_TODO", "string": "tasks", "children": [
          {"uid": "cat1", "string": "**professional popcorn**", "children": [
            {"uid": "t1", "string": "{{[[TODO]]}} Reply to email"},
            {"uid": "t2", "string": "{{{[[DONE]]}}} Finished typo task"}
          ]}
        ]}
      ]},
      {"title": "movies", "uid": "m1", "children": [{"uid": "mb1", "string": "Arrival"}]},
      {"title": "Movies", "uid": "m2", "children": [{"uid": "mb2", "string": "Dune"}]},
      {"title": "TODO", "uid": "stub1"}
    ]|}
  in
  Alcotest.(check bool) "detects Roam JSON array" true
    (Roam.is_roam_json_string sample_roam);
  let cfg : Roam.config =
    {
      Roam.default_config with
      since_date = Date.of_iso "2026-05-01";
      daily_template_title = Some "daily routine";
      todos_page_title = Some "popcorn";
    }
  in
  let doc, stats =
    match Roam.of_string ~config:cfg sample_roam with
    | Ok r -> r
    | Error e -> Alcotest.fail ("Roam import failed: " ^ e)
  in
  Alcotest.(check int) "skipped April 30th" 1 stats.skipped_old_dailies;
  Alcotest.(check int) "skipped empty stub TODO" 1 stats.skipped_empty_pages;
  Alcotest.(check int) "merged movies + Movies" 1 stats.merged_duplicate_pages;
  Alcotest.(check int) "imported 1 daily page" 1 stats.imported_daily_pages;

  (* Daily Template unwrapped #roam/templates and stripped tasks embed *)
  let tmpl = Option.get (Doc.get_page doc doc.settings.daily_template_id) in
  Alcotest.(check int) "Daily Template has 1 root (#morning routine)" 1
    (List.length tmpl.children);
  let tmpl_h = Option.get (Doc.get_block doc (List.hd tmpl.children)) in
  Alcotest.(check string) "heading field converted to ##" "## #morning routine"
    tmpl_h.content;
  let tmpl_b1 = Option.get (Doc.get_block doc (List.hd tmpl_h.children)) in
  Alcotest.(check string) "TODO and POMO normalized"
    "TODO **triage** {{pomo:10}}" tmpl_b1.content;

  (* Main todos unwrapped single root 'tasks' and fixed typo {{{[[DONE]]}}} *)
  let todos = Option.get (Doc.get_page doc doc.settings.backlog_page_id) in
  Alcotest.(check string) "todos title" "Long-Term Todos" todos.title;
  Alcotest.(check bool) "todos pinned" true todos.pinned;
  let t2 = Option.get (Doc.get_block doc "t2") in
  Alcotest.(check string) "triple-brace DONE normalized" "DONE Finished typo task"
    t2.content;

  (* May 1st daily page preserved UID d2, converted heading + pomo + pomo_done, and stripped redundant tasks embed *)
  let may1 = Option.get (Doc.get_page doc (Id.daily_page_id "2026-05-01")) in
  Alcotest.(check int) "May 1 stripped redundant tasks embed" 1
    (List.length may1.children);
  let d2 = Option.get (Doc.get_block doc "d2") in
  Alcotest.(check string) "d2 content" "DONE ^^**brush**^^ {{pomo:5}}" d2.content;
  Alcotest.(check int) "d2 pomo_done from props.POMO" 1 d2.pomo_done;

  (* Case-insensitive merge preserved capitalized title and both children *)
  let movies = Option.get (Doc.find_page_by_title doc "movies") in
  Alcotest.(check string) "prefers capitalized Movies" "Movies" movies.title;
  Alcotest.(check int) "merged both children" 2 (List.length movies.children);

  (* Roam daily title link resolution *)
  Alcotest.(check bool) "resolves May 1st, 2026 via find_page_by_title" true
    (Option.is_some (Doc.find_page_by_title doc "May 1st, 2026"))

let test_snooze () =
  Id.set_deterministic_seed 99;
  let now = 1700000000000.0 in
  let wake_ts = now +. 3600_000.0 in
  let today = Date.make ~year:2026 ~month:11 ~day:28 in
  let doc = Seed.create_initial_doc ~today ~now in
  let q =
    Option.get (Query.parse_block {|{{query: under:"Personal Projects" #today}}|} )
  in
  let res_before =
    Query.eval ~now_ms:now doc ~context_date:today ~self_block_id:"none" q
  in
  let target = List.hd res_before in
  let pid = Option.get (Doc.find_page_of_block doc target.block.id) in
  let parent_id =
    match Doc.find_parent doc target.block.id with
    | Some (Doc.Block_parent p) -> p
    | _ -> Alcotest.fail "expected block parent"
  in

  (* 1. Snoozing hides item from outline & query while keeping #today intact *)
  let doc = Ops.set_snoozed ~now ~until:(Some wake_ts) doc [ target.block.id ] in
  let snz_blk = Option.get (Doc.get_block doc target.block.id) in
  Alcotest.(check bool) "snooze preserves #today" true
    (Syntax.has_tag ~tag:"today" snz_blk.content);
  Alcotest.(check bool) "is_block_snoozed true before wake_ts" true
    (Doc.is_block_snoozed ~now_ms:now snz_blk);
  let vis_hidden = Doc.visible_block_ids ~now_ms:now doc ~page_id:pid ~zoom_block_id:None in
  Alcotest.(check bool) "hidden from active outline" false
    (List.mem target.block.id vis_hidden);
  let res_snz =
    Query.eval ~now_ms:now doc ~context_date:today ~self_block_id:"none" q
  in
  Alcotest.(check bool) "hidden from live query embed" false
    (List.exists (fun (r : Query.result) -> r.block.id = target.block.id) res_snz);

  (* 2. Expanding snoozed drawer reveals snoozed child *)
  let vis_drawer =
    Doc.visible_block_ids ~now_ms:now
      ~expanded_snoozed:(Doc.StringSet.singleton parent_id) doc ~page_id:pid
      ~zoom_block_id:None
  in
  Alcotest.(check bool) "visible when snoozed drawer is expanded" true
    (List.mem target.block.id vis_drawer);

  (* 3. Codec roundtrips snoozed_until and custom morning_hour *)
  let doc =
    Ops.update_settings doc { doc.settings with morning_hour = 7 }
  in
  let doc_rt =
    match Codec.of_string (Codec.to_string doc) with
    | Ok d -> d
    | Error e -> Alcotest.fail ("Codec roundtrip failed: " ^ e)
  in
  Alcotest.(check int) "morning_hour roundtrips" 7 doc_rt.settings.morning_hour;
  let rt_blk = Option.get (Doc.get_block doc_rt target.block.id) in
  Alcotest.(check (option (float 0.1))) "snoozed_until roundtrips" (Some wake_ts)
    rt_blk.snoozed_until;

  (* 3b. Simulate 32-bit js_of_ocaml Yojson `Intlit decoding of JS JSON.stringify
         epoch-ms integers (no decimal point, > 2^31-1)! *)
  let intlit_block_json =
    `Assoc
      [
        ("id", `String "b_intlit");
        ("content", `String "DONE Check intlit #today");
        ("children", `List []);
        ("collapsed", `Bool false);
        ("archived", `Bool true);
        ("archived_at", `Intlit "1796561000000");
        ("completed_at", `Intlit "1796560000000");
        ("snoozed_until", `Intlit "1796562000000");
        ("pomo_done", `Int 0);
        ("created_at", `Intlit "1796500000000");
        ("updated_at", `Intlit "1796500000123");
      ]
  in
  let intlit_doc_json =
    `Assoc
      [
        ("schema_version", `Int 1);
        ("settings", Codec.json_of_settings Doc.default_settings);
        ( "pomo",
          `Assoc
            [
              ("active_block_id", `Null);
              ("mode", `String "focus");
              ("total_secs", `Int 1500);
              ("remaining_secs", `Int 1500);
              ("running", `Bool true);
              ("started_at_ms", `Intlit "1796500000456");
              ("block_remaining", `Assoc []);
              ("session_id", `String "s1");
              ("last_completed_session_id", `String "");
              ("updated_at", `Intlit "1796500000456");
            ] );
        ("pages", `Assoc []);
        ("blocks", `Assoc [ ("b_intlit", intlit_block_json) ]);
      ]
  in
  let intlit_doc =
    match Codec.of_json intlit_doc_json with
    | Ok d -> d
    | Error e -> Alcotest.fail ("Codec.of_json Intlit failed: " ^ e)
  in
  let ib = Option.get (Doc.get_block intlit_doc "b_intlit") in
  Alcotest.(check (option (float 0.1))) "Intlit snoozed_until decoded"
    (Some 1796562000000.0) ib.snoozed_until;
  Alcotest.(check (option (float 0.1))) "Intlit archived_at decoded"
    (Some 1796561000000.0) ib.archived_at;
  Alcotest.(check (option (float 0.1))) "Intlit completed_at decoded"
    (Some 1796560000000.0) ib.completed_at;
  Alcotest.(check (float 0.1)) "Intlit created_at decoded"
    1796500000000.0 ib.created_at;
  Alcotest.(check (float 0.1)) "Intlit updated_at decoded"
    1796500000123.0 ib.updated_at;
  Alcotest.(check (float 0.1)) "Intlit pomo started_at_ms decoded"
    1796500000456.0 intlit_doc.pomo.started_at_ms;

  (* 4. Automatically wakes once wall-clock passes wake_ts *)
  let after_wake = wake_ts +. 1000.0 in
  let res_after =
    Query.eval ~now_ms:after_wake doc ~context_date:today ~self_block_id:"none" q
  in
  Alcotest.(check bool) "reappears in live query after wake time" true
    (List.exists (fun (r : Query.result) -> r.block.id = target.block.id) res_after);
  let doc_woke, woke_n = Ops.wake_expired_snoozes ~now:after_wake doc in
  Alcotest.(check int) "wake_expired_snoozes wakes 1 block" 1 woke_n;
  let woke_blk = Option.get (Doc.get_block doc_woke target.block.id) in
  Alcotest.(check (option (float 0.1))) "wake clears snoozed_until" None
    woke_blk.snoozed_until;

  (* 5. Archiving a snoozed block clears snoozed_until, strips #today, and records archived_at *)
  let doc_arch = Ops.toggle_archive ~now doc target.block.id in
  let arch_blk = Option.get (Doc.get_block doc_arch target.block.id) in
  Alcotest.(check bool) "archived is true" true arch_blk.archived;
  Alcotest.(check (option (float 0.1))) "archive records archived_at" (Some now)
    arch_blk.archived_at;
  Alcotest.(check (option (float 0.1))) "archive clears snoozed_until" None
    arch_blk.snoozed_until;
  Alcotest.(check bool) "archive strips #today" false
    (Syntax.has_tag ~tag:"today" arch_blk.content);
  (* Restoring clears archived_at *)
  let doc_unarch = Ops.toggle_archive ~now:(now +. 5000.0) doc_arch target.block.id in
  let unarch_blk = Option.get (Doc.get_block doc_unarch target.block.id) in
  Alcotest.(check bool) "archived cleared on restore" false unarch_blk.archived;
  Alcotest.(check (option (float 0.1))) "archived_at cleared on restore" None
    unarch_blk.archived_at;

  (* 6. Block lifecycle timestamps: created_at, completed_at, archived_at *)
  let t_create = 1796500001000.0 in
  let t_done = 1796500002000.0 in
  let t_edit = 1796500003000.0 in
  let t_arch = 1796500004000.0 in
  let t_undo = 1796500005000.0 in
  let today_id = Id.daily_page_id "2026-12-01" in
  let doc_ts, ts_bid =
    Ops.append_block_to_page ~now:t_create ~content:"TODO Lifecycle test" doc
      ~page_id:today_id ~zoom_block_id:None
  in
  let b0 = Option.get (Doc.get_block doc_ts ts_bid) in
  Alcotest.(check (float 0.1)) "created_at set on creation" t_create b0.created_at;
  Alcotest.(check (option (float 0.1))) "completed_at None initially" None b0.completed_at;
  Alcotest.(check (option (float 0.1))) "archived_at None initially" None b0.archived_at;
  let doc_ts = Ops.toggle_todo ~now:t_done doc_ts ts_bid in
  let b1 = Option.get (Doc.get_block doc_ts ts_bid) in
  Alcotest.(check (option (float 0.1))) "completed_at set on DONE" (Some t_done) b1.completed_at;
  let doc_ts = Ops.update_block_content ~now:t_edit doc_ts ts_bid "DONE Lifecycle test edited" in
  let b2 = Option.get (Doc.get_block doc_ts ts_bid) in
  Alcotest.(check (option (float 0.1))) "completed_at preserved when editing DONE text"
    (Some t_done) b2.completed_at;
  let doc_ts = Ops.toggle_archive ~now:t_arch doc_ts ts_bid in
  let b3 = Option.get (Doc.get_block doc_ts ts_bid) in
  Alcotest.(check (option (float 0.1))) "archived_at set on archive" (Some t_arch) b3.archived_at;
  Alcotest.(check (option (float 0.1))) "completed_at preserved on archive"
    (Some t_done) b3.completed_at;
  (* Codec JSON string roundtrip preserves all three timestamps *)
  let doc_ts_rt =
    match Codec.of_string (Codec.to_string doc_ts) with
    | Ok d -> d
    | Error e -> Alcotest.fail ("Codec roundtrip failed: " ^ e)
  in
  let b3_rt = Option.get (Doc.get_block doc_ts_rt ts_bid) in
  Alcotest.(check (float 0.1)) "created_at roundtrips" t_create b3_rt.created_at;
  Alcotest.(check (option (float 0.1))) "completed_at roundtrips" (Some t_done) b3_rt.completed_at;
  Alcotest.(check (option (float 0.1))) "archived_at roundtrips" (Some t_arch) b3_rt.archived_at;
  (* Unchecking DONE -> TODO clears completed_at *)
  let doc_ts = Ops.toggle_todo ~now:t_undo doc_ts ts_bid in
  let b4 = Option.get (Doc.get_block doc_ts ts_bid) in
  Alcotest.(check (option (float 0.1))) "completed_at cleared on uncheck" None b4.completed_at

let test_recurrence () =
  let sat = Date.make ~year:2026 ~month:12 ~day:5 in
  let next_iso ~today ~include_today s =
    match Syntax.parse_recurrence s with
    | None -> Alcotest.fail ("expected recurrence in: " ^ s)
    | Some r ->
        Date.to_iso (Syntax.next_recurrence_date ~today ~include_today r)
  in
  (* Weekly [F], [Tu], multi-day [M, W, F], [daily] *)
  Alcotest.(check string) "[F] from Sat Dec 5 -> Fri Dec 11" "2026-12-11"
    (next_iso ~today:sat ~include_today:false "TODO review [F]");
  Alcotest.(check string) "[daily] after morning -> tomorrow" "2026-12-06"
    (next_iso ~today:sat ~include_today:false "TODO meds [daily]");
  Alcotest.(check string) "[daily] before morning -> today" "2026-12-05"
    (next_iso ~today:sat ~include_today:true "TODO meds [daily]");
  Alcotest.(check string) "[Sa] before morning on Sat -> today" "2026-12-05"
    (next_iso ~today:sat ~include_today:true "TODO errands [Sa]");
  Alcotest.(check string) "[Sa] after morning on Sat -> next Sat" "2026-12-12"
    (next_iso ~today:sat ~include_today:false "TODO errands [Sa]");
  (* Monthly Nth: Dec 2026 has Fridays on 4(1st), 11(2nd), 18(3rd), 25(4th) *)
  Alcotest.(check string) "[F/2] from Sat Dec 5 -> Fri Dec 11" "2026-12-11"
    (next_iso ~today:sat ~include_today:false "TODO bills [F/2]");
  Alcotest.(check string) "[F/3] from Sat Dec 5 -> Fri Dec 18" "2026-12-18"
    (next_iso ~today:sat ~include_today:false "TODO checkup [F/3]");
  Alcotest.(check string) "[F/1] from Sat Dec 5 -> rolls over to Jan 1, 2027" "2027-01-01"
    (next_iso ~today:sat ~include_today:false "TODO monthly [F/1]");
  (* Multi-ordinal monthly: [M/2, 4], [Tu / 1, 3], [W/2,4] *)
  Alcotest.(check string) "[M/2, 4] from Sat Dec 5 -> 2nd Mon Dec 14" "2026-12-14"
    (next_iso ~today:sat ~include_today:false "TODO sync [M/2, 4]");
  let mon14 = Date.make ~year:2026 ~month:12 ~day:14 in
  Alcotest.(check string) "[M/2, 4] after morning on 2nd Mon -> 4th Mon Dec 28" "2026-12-28"
    (next_iso ~today:mon14 ~include_today:false "TODO sync [M/2, 4]");
  let mon28 = Date.make ~year:2026 ~month:12 ~day:28 in
  Alcotest.(check string) "[M/2, 4] after morning on 4th Mon -> 2nd Mon Jan 11" "2027-01-11"
    (next_iso ~today:mon28 ~include_today:false "TODO sync [M/2, 4]");
  Alcotest.(check string) "[Tu / 1, 3] from Sat Dec 5 -> 3rd Tue Dec 15" "2026-12-15"
    (next_iso ~today:sat ~include_today:false "TODO __finances__ [Tu / 1, 3]");
  Alcotest.(check string) "[W/2,4] with other bracket tag [David] first" "2026-12-09"
    (next_iso ~today:sat ~include_today:false "TODO call [David] [W/2,4]");
  (* Non-recurrence annotations must return None *)
  List.iter
    (fun s ->
      Alcotest.(check bool) ("not recurrence: " ^ s) true
        (Option.is_none (Syntax.parse_recurrence s)))
    [
      "TODO dishes [5]";
      "TODO project [30]";
      "TODO work [4h]";
      "TODO meet [Matthew, Thomas]";
      "TODO read [[F]]";
      "TODO check [F](https://example.com)";
      "TODO gym [3x a week]";
    ]

let test_streaks () =
  Id.set_deterministic_seed 202;
  let now = 1700000000000.0 in
  let d1 = Date.make ~year:2026 ~month:11 ~day:10 in
  let doc = Seed.create_initial_doc ~today:d1 ~now in
  (* Add #streak item to Daily Template *)
  let tmpl_id = doc.settings.daily_template_id in
  let doc, _ =
    Ops.append_block_to_page ~now ~content:"TODO ^^**brush**^^ #streak" doc
      ~page_id:tmpl_id ~zoom_block_id:None
  in
  let add_daily_item doc date content =
    let doc, p = Ops.ensure_daily_page ~now doc date in
    let doc, bid =
      Ops.append_block_to_page ~now ~content doc ~page_id:p.id
        ~zoom_block_id:None
    in
    (doc, bid)
  in
  (* Historical 5-day run: Nov 10..14 (without #streak tag on those old days!) *)
  let doc =
    List.fold_left
      (fun d day ->
        fst (add_daily_item d (Date.make ~year:2026 ~month:11 ~day) "DONE ^^**brush**^^"))
      doc [ 10; 11; 12; 13; 14 ]
  in
  (* Gap on Nov 15..16, then 3-day run Nov 17..19 *)
  let doc =
    List.fold_left
      (fun d day ->
        fst (add_daily_item d (Date.make ~year:2026 ~month:11 ~day) "DONE ^^**brush**^^"))
      doc [ 17; 18; 19 ]
  in
  (* Today is Nov 20, still TODO (pending) *)
  let nov20 = Date.make ~year:2026 ~month:11 ~day:20 in
  let doc, today_bid = add_daily_item doc nov20 "TODO ^^**brush**^^" in
  let doc, untracked_bid = add_daily_item doc nov20 "TODO random errand" in

  let untracked_blk = Option.get (Doc.get_block doc untracked_bid) in
  Alcotest.(check bool) "untracked item has no streak" true
    (Option.is_none (Streak.stats_for_block doc ~as_of:nov20 untracked_blk));

  let today_blk = Option.get (Doc.get_block doc today_bid) in
  let s_pending =
    Option.get (Streak.stats_for_block doc ~as_of:nov20 today_blk)
  in
  Alcotest.(check int) "pending today keeps 3-day active streak" 3 s_pending.current;
  Alcotest.(check bool) "done_today is false while TODO" false s_pending.done_today;
  Alcotest.(check int) "best streak captures earlier 5-day run" 5 s_pending.best;
  Alcotest.(check int) "total_done counts all 8 historical days" 8 s_pending.total_done;

  (* Checking off today extends current streak 3 -> 4 (and incremental cache stays exact) *)
  let prev_doc = doc in
  let doc = Ops.toggle_todo ~now prev_doc today_bid in
  Streak.note_block_change ~prev_doc ~next_doc:doc ~block_id:today_bid;
  let done_blk = Option.get (Doc.get_block doc today_bid) in
  let s_done = Option.get (Streak.stats_for_block doc ~as_of:nov20 done_blk) in
  Alcotest.(check int) "checking off extends streak to 4" 4 s_done.current;
  Alcotest.(check bool) "done_today is true after DONE" true s_done.done_today;
  Alcotest.(check int) "best remains 5" 5 s_done.best;
  Alcotest.(check int) "total_done is now 9" 9 s_done.total_done;

  (* Editing an unrelated block carries streak cache forward without breaking stats *)
  let prev_doc2 = doc in
  let doc =
    Ops.update_block_content ~now prev_doc2 untracked_bid "TODO random errand edited"
  in
  Streak.note_block_change ~prev_doc:prev_doc2 ~next_doc:doc ~block_id:untracked_bid;
  let s_still = Option.get (Streak.stats_for_block doc ~as_of:nov20 done_blk) in
  Alcotest.(check int) "unrelated edit preserves streak 4" 4 s_still.current;

  (* Unchecking today via general Streak.reconcile drops streak back 4 -> 3 *)
  let prev_doc3 = doc in
  let doc, dirty3 =
    Doc.track_mutations (fun () -> Ops.toggle_todo ~now prev_doc3 today_bid)
  in
  Alcotest.(check bool) "track_mutations recorded today_bid" true
    (List.mem today_bid dirty3.dirty_blocks && not dirty3.dirty_overflow);
  Streak.reconcile ~prev_doc:prev_doc3 ~next_doc:doc ~dirty:dirty3;
  let undone_blk = Option.get (Doc.get_block doc today_bid) in
  let s_undone = Option.get (Streak.stats_for_block doc ~as_of:nov20 undone_blk) in
  Alcotest.(check int) "unchecking reverts streak to 3" 3 s_undone.current;
  Alcotest.(check bool) "done_today is false after uncheck" false s_undone.done_today;

  (* Incremental link_index stays exact across add, edit, and delete *)
  let doc, link_bid =
    Ops.append_block_to_page ~now ~content:"TODO Check #alpha [[Beta]]" doc
      ~page_id:(Id.daily_page_id "2026-11-20") ~zoom_block_id:None
  in
  Alcotest.(check bool) "link_index finds #alpha" true
    (Doc.StringSet.mem link_bid (Doc.blocks_with_link doc "alpha"));
  Alcotest.(check bool) "link_index finds [[Beta]]" true
    (Doc.StringSet.mem link_bid (Doc.blocks_with_link doc "beta"));
  let doc = Ops.update_block_content ~now doc link_bid "TODO Check #gamma" in
  Alcotest.(check bool) "link_index removed #alpha after edit" false
    (Doc.StringSet.mem link_bid (Doc.blocks_with_link doc "alpha"));
  Alcotest.(check bool) "link_index added #gamma after edit" true
    (Doc.StringSet.mem link_bid (Doc.blocks_with_link doc "gamma"));
  let doc, _ = Ops.delete_block ~now doc link_bid in
  Alcotest.(check bool) "link_index removed #gamma after delete" false
    (Doc.StringSet.mem link_bid (Doc.blocks_with_link doc "gamma"));

  (* Incremental parent_index stays exact across split -> indent -> outdent -> backspace *)
  let p_nov20 = Id.daily_page_id "2026-11-20" in
  let (doc, split_f), dirty_split =
    Doc.track_mutations (fun () ->
        Ops.split_block_explicit ~now ~at_start:false doc ~block_id:untracked_bid
          ~before_content:"TODO random errand edited" ~after_content:"child")
  in
  let split_id = (Option.get split_f).block_id in
  Alcotest.(check bool) "split tracked new block & page" true
    (List.mem split_id dirty_split.dirty_blocks && List.mem p_nov20 dirty_split.dirty_pages);
  Alcotest.(check bool) "parent_index after split" true
    (Doc.find_parent doc split_id = Some (Doc.Page_root p_nov20));
  let doc, _ = Doc.track_mutations (fun () -> Ops.indent_block ~now doc split_id) in
  Alcotest.(check bool) "parent_index after indent" true
    (Doc.find_parent doc split_id = Some (Doc.Block_parent untracked_bid));
  let doc, _ = Doc.track_mutations (fun () -> Ops.outdent_block ~now doc split_id) in
  Alcotest.(check bool) "parent_index after outdent" true
    (Doc.find_parent doc split_id = Some (Doc.Page_root p_nov20));
  let (doc, _), dirty_bs =
    Doc.track_mutations (fun () ->
        Ops.backspace_at_start ~now doc ~page_id:p_nov20 ~zoom_block_id:None
          ~block_id:split_id)
  in
  Alcotest.(check bool) "backspace tracked deleted & merged blocks" true
    (List.mem split_id dirty_bs.dirty_blocks
    && List.mem untracked_bid dirty_bs.dirty_blocks
    && not dirty_bs.dirty_overflow);
  Alcotest.(check bool) "parent_index removes deleted block" true
    (Option.is_none (Doc.find_parent doc split_id))

let test_outline_paste () =
  Id.set_deterministic_seed 777;
  let now = 1700000000000.0 in
  let today = Date.make ~year:2026 ~month:12 ~day:8 in
  let doc = Seed.create_initial_doc ~today ~now in
  let doc, p = Ops.ensure_page ~now doc "Paste Test" in
  let doc, b_parent =
    Ops.append_block_to_page ~now ~content:"TODO Parent task" doc ~page_id:p.id
      ~zoom_block_id:None
  in
  let doc, b_child1 =
    Ops.append_block_to_parent ~now ~content:"Child one" doc
      (Doc.Block_parent b_parent)
  in
  let doc, _ =
    Ops.append_block_to_parent ~now ~content:"Grandchild" doc
      (Doc.Block_parent b_child1)
  in
  let doc, _ =
    Ops.append_block_to_parent ~now ~content:"Child two" doc
      (Doc.Block_parent b_parent)
  in
  let doc, b_sib =
    Ops.append_block_to_page ~now ~content:"Second root" doc ~page_id:p.id
      ~zoom_block_id:None
  in

  (* 1. Single plain line should NOT trigger outline paste *)
  Alcotest.(check bool) "single plain line returns None" true
    (Option.is_none (Markdown.parse_pasted_outline "hello world"));
  Alcotest.(check bool) "fenced code block returns None" true
    (Option.is_none (Markdown.parse_pasted_outline "```ocaml\nlet x = 1\n```"));

  (* 2. Export selected blocks -> parse -> paste into an empty target bullet *)
  let exported = Ops.export_blocks_markdown doc [ b_parent; b_sib ] in
  let nodes, is_bulleted =
    match Markdown.parse_pasted_outline exported with
    | Some pair -> pair
    | None -> Alcotest.fail ("expected parsed outline for:\n" ^ exported)
  in
  Alcotest.(check bool) "exported markdown detected as bulleted" true is_bulleted;
  Alcotest.(check int) "parsed 2 root nodes" 2 (List.length nodes);
  let doc, dst_page = Ops.ensure_page ~now doc "Paste Dest" in
  let doc, empty_bid =
    Ops.append_block_to_page ~now ~content:"" doc ~page_id:dst_page.id
      ~zoom_block_id:None
  in
  let doc, focus =
    Ops.paste_outline ~now doc ~target_block_id:empty_bid ~prefix:"" ~suffix:""
      ~all_selected:true ~is_bulleted nodes
  in
  Alcotest.(check bool) "paste returned focus hint" true (Option.is_some focus);
  let dst = Option.get (Doc.get_page doc dst_page.id) in
  let pasted_roots =
    List.filter_map (fun id -> Doc.get_block doc id) dst.children
    |> List.filter (fun (b : Doc.block) -> String.trim b.content <> "")
  in
  Alcotest.(check int) "2 pasted root blocks on dest page" 2
    (List.length pasted_roots);
  let r0 = List.nth pasted_roots 0 in
  let r1 = List.nth pasted_roots 1 in
  Alcotest.(check string) "root 0 text" "TODO Parent task" r0.content;
  Alcotest.(check string) "root 1 text" "Second root" r1.content;
  Alcotest.(check int) "root 0 has 2 children" 2 (List.length r0.children);
  let c0 = Option.get (Doc.get_block doc (List.nth r0.children 0)) in
  let c1 = Option.get (Doc.get_block doc (List.nth r0.children 1)) in
  Alcotest.(check string) "child 0 text" "Child one" c0.content;
  Alcotest.(check string) "child 1 text" "Child two" c1.content;
  Alcotest.(check int) "child 0 has 1 grandchild" 1 (List.length c0.children);
  let gc = Option.get (Doc.get_block doc (List.hd c0.children)) in
  Alcotest.(check string) "grandchild text" "Grandchild" gc.content;

  (* 3. Pasting bulleted outline at end of a non-empty block inserts as siblings after *)
  let doc, anchor =
    Ops.append_block_to_page ~now ~content:"Existing item" doc
      ~page_id:dst_page.id ~zoom_block_id:None
  in
  let single_nodes, single_bul =
    Option.get (Markdown.parse_pasted_outline "- New sibling\n  - Nested sub")
  in
  let doc, _ =
    Ops.paste_outline ~now doc ~target_block_id:anchor ~prefix:"Existing item"
      ~suffix:"" ~all_selected:false ~is_bulleted:single_bul single_nodes
  in
  let anchor_after = Option.get (Doc.get_block doc anchor) in
  Alcotest.(check string) "existing block preserved intact" "Existing item"
    anchor_after.content;
  let dst2 = Option.get (Doc.get_page doc dst_page.id) in
  let idx_anchor = Option.get (Ops.list_index_of anchor dst2.children) in
  let next_sib =
    Option.get (Doc.get_block doc (List.nth dst2.children (idx_anchor + 1)))
  in
  Alcotest.(check string) "pasted sibling placed right after anchor"
    "New sibling" next_sib.content;
  Alcotest.(check int) "pasted sibling kept nested child" 1
    (List.length next_sib.children);

  (* 4. Typing heading or TODO prefix inside bold/highlight spans hoists cleanly *)
  Alcotest.(check string) "hoist ## out of bold" "## **Section**"
    (Syntax.hoist_leading_block_prefix "**## Section**");
  Alcotest.(check string) "hoist # out of highlight" "# ^^Section^^"
    (Syntax.hoist_leading_block_prefix "^^# Section^^");
  Alcotest.(check string) "hoist ### out of highlight+bold" "### ^^**Sub**^^"
    (Syntax.hoist_leading_block_prefix "^^**### Sub**^^");
  Alcotest.(check string) "hoist TODO out of bold" "TODO **Call mom**"
    (Syntax.hoist_leading_block_prefix "**TODO Call mom**");
  Alcotest.(check string) "leave hashtag inside bold untouched" "**#tag only**"
    (Syntax.hoist_leading_block_prefix "**#tag only**")

let test_markdown_document_import_export () =
  Id.set_deterministic_seed 99;
  let now = 1700000000000.0 in
  let sample =
    {|# Survey Title

Intro paragraph referencing [[Related Page]] and [link](https://example.com).

## Findings

- First finding
  - Nested detail A
  - Nested detail B
- [ ] Follow-up task #today
- [x] Finished task

```python
# Not a heading inside code!

def solve(x):
    return x * 2
```

| System | Latency |
| --- | --- |
| Old | 22s |
| New | 6ms |

### Deep Dive

TODO Verify benchmarks
|}
  in
  let nodes = Markdown.parse_document_md ~table_mode:Markdown.Table_markdown sample in
  Alcotest.(check int) "single H1 root" 1 (List.length nodes);
  let h1 = List.hd nodes in
  Alcotest.(check string) "H1 preserved" "# Survey Title" h1.text;
  (* Children of H1: intro paragraph + ## Findings *)
  Alcotest.(check int) "H1 has 2 children (intro + H2)" 2 (List.length h1.children);
  let h2 = List.nth h1.children 1 in
  Alcotest.(check string) "H2 preserved" "## Findings" h2.text;
  (* H2 children: First finding (with 2 sub), TODO, DONE, code fence, table, ### Deep Dive *)
  Alcotest.(check int) "H2 has 6 children" 6 (List.length h2.children);
  let list_parent = List.nth h2.children 0 in
  Alcotest.(check int) "nested list preserved" 2 (List.length list_parent.children);
  let todo_item = List.nth h2.children 1 in
  Alcotest.(check string) "checkbox normalized to TODO" "TODO Follow-up task #today"
    todo_item.text;
  let done_item = List.nth h2.children 2 in
  Alcotest.(check string) "checked box normalized to DONE" "DONE Finished task"
    done_item.text;
  let code_blk = List.nth h2.children 3 in
  Alcotest.(check bool) "fenced code kept intact with # comment and blank line" true
    (Doc.contains_ci ~needle:"# Not a heading inside code!" code_blk.text
    && Doc.contains_ci ~needle:"def solve(x):" code_blk.text);
  let tbl_blk = List.nth h2.children 4 in
  Alcotest.(check bool) "pipe table preserved verbatim in Table_markdown mode" true
    (Doc.contains_ci ~needle:"| System | Latency |" tbl_blk.text
    && Doc.contains_ci ~needle:"| New | 6ms |" tbl_blk.text);
  let h3 = List.nth h2.children 5 in
  Alcotest.(check string) "H3 nested under H2" "### Deep Dive" h3.text;
  Alcotest.(check int) "H3 has 1 TODO child" 1 (List.length h3.children);

  (* Verify zero empty blocks anywhere in tree *)
  let rec has_empty (n : Markdown.parsed_node) =
    String.trim n.text = "" || List.exists has_empty n.children
  in
  Alcotest.(check bool) "no empty blocks from blank lines" false
    (List.exists has_empty nodes);

  (* Table_list mode converts rows into structured parent/child items *)
  let list_nodes = Markdown.parse_document_md ~table_mode:Markdown.Table_list sample in
  let h2_list = List.nth (List.hd list_nodes).children 1 in
  let row1 = List.nth h2_list.children 4 in
  Alcotest.(check string) "table row 1 parent" "Old" row1.text;
  Alcotest.(check int) "table row 1 has 1 detail child" 1 (List.length row1.children);
  Alcotest.(check string) "table row 1 detail" "**Latency**: 22s"
    (List.hd row1.children).text;

  (* Round-trip: insert into Doc.t -> export_subtree_md (Document) -> re-parse *)
  let doc, page = Ops.ensure_page ~now Doc.empty "Survey" in
  let rec insert_node d (n : Markdown.parsed_node) =
    let d', cids_rev =
      List.fold_left
        (fun (acc_d, acc_ids) ch ->
          let d2, cid = insert_node acc_d ch in
          (d2, cid :: acc_ids))
        (d, []) n.children
    in
    let blk = Ops.make_block ~now ~children:(List.rev cids_rev) n.text in
    (Ops.put_block d' blk, blk.id)
  in
  let doc, root_id = insert_node doc h1 in
  let doc = Ops.list_replace_children doc (Doc.Page_root page.id) [ root_id ] in
  let exported =
    Markdown.export_subtree_md ~format:Markdown.Export_document
      ~include_archived:false ~max_depth:12 doc [ root_id ]
  in
  let reparsed = Markdown.parse_document_md ~table_mode:Markdown.Table_markdown exported in
  Alcotest.(check int) "roundtrip preserves single H1 root" 1 (List.length reparsed);
  let rh1 = List.hd reparsed in
  Alcotest.(check string) "roundtrip H1 text" h1.text rh1.text;
  let rh2 = List.nth rh1.children 1 in
  Alcotest.(check string) "roundtrip H2 text" h2.text rh2.text;
  Alcotest.(check int) "roundtrip preserves all 6 H2 children" 6
    (List.length rh2.children);
  Alcotest.(check string) "roundtrip preserves fenced code"
    code_blk.text (List.nth rh2.children 3).text;
  Alcotest.(check string) "roundtrip preserves pipe table"
    tbl_blk.text (List.nth rh2.children 4).text;

  (* Fenced code block nested inside a bullet list item also round-trips cleanly *)
  let nested_md =
    "- Parent bullet\n  ```sh\n  # comment\n\n  echo hi\n  ```\n"
  in
  let nested_nodes = Markdown.parse_document_md nested_md in
  Alcotest.(check int) "nested bullet has 1 code child" 1
    (List.length (List.hd nested_nodes).children);
  let doc2, page2 = Ops.ensure_page ~now Doc.empty "NestedCode" in
  let doc2, nroot = insert_node doc2 (List.hd nested_nodes) in
  let doc2 = Ops.list_replace_children doc2 (Doc.Page_root page2.id) [ nroot ] in
  let exp_nested =
    Markdown.export_subtree_md ~format:Markdown.Export_document
      ~include_archived:false ~max_depth:8 doc2 [ nroot ]
  in
  let reparsed_nested = Markdown.parse_document_md exp_nested in
  Alcotest.(check string) "nested fenced code roundtrips verbatim"
    (List.hd (List.hd nested_nodes).children).text
    (List.hd (List.hd reparsed_nested).children).text

let test_mail_schema () =
  let now = 1796775000000.0 in
  let doc, inbox = Ops.ensure_inbox_page ~now Doc.empty in
  Alcotest.(check string) "inbox page id" Doc.inbox_page_id inbox.id;
  Alcotest.(check int) "inbox starts empty" 0 (List.length inbox.children);
  let att : Doc.mail_attachment =
    {
      att_id = "att_1";
      filename = "paper.pdf";
      mime_type = "application/pdf";
      size = 123456;
    }
  in
  let t_meta : Doc.mail_meta =
    {
      kind = Doc.Mail_thread;
      thread_id = "th_abc";
      message_id = "msg_2";
      rfc_message_id = "<m2@example.com>";
      subject = "Grant review";
      from_addr = "Alice <alice@umich.edu>";
      to_addrs = "cyrus@umich.edu";
      cc_addrs = "bob@umich.edu";
      delivered_to = "cyrus@umich.edu";
      date_ms = now;
      unread = true;
      in_inbox = true;
      has_html = true;
      message_count = 2;
      attachments = [ att ];
    }
  in
  let tbid = Doc.mail_thread_block_id "th_abc" in
  let tblk =
    Ops.make_block ~now ~id:tbid ~collapsed:true ~mail:(Some t_meta)
      "Grant review — Alice"
  in
  let doc = Ops.put_block doc tblk in
  let doc = Ops.put_page doc { inbox with children = [ tbid ] } in
  Alcotest.(check int) "1 unread thread" 1 (Doc.inbox_unread_count ~now_ms:now doc);
  let raw = Codec.to_string doc in
  let rt =
    match Codec.of_string raw with
    | Ok d -> d
    | Error e -> Alcotest.fail ("Codec roundtrip failed: " ^ e)
  in
  let rt_blk = Option.get (Doc.get_block rt tbid) in
  let rt_m = Option.get rt_blk.mail in
  Alcotest.(check string) "thread_id roundtrips" "th_abc" rt_m.thread_id;
  Alcotest.(check string) "delivered_to roundtrips" "cyrus@umich.edu" rt_m.delivered_to;
  Alcotest.(check int) "attachments roundtrip" 1 (List.length rt_m.attachments);
  Alcotest.(check string) "attachment filename" "paper.pdf"
    (List.hd rt_m.attachments).filename;
  let doc_read = Ops.set_mail_unread ~now rt tbid false in
  Alcotest.(check int) "0 unread after mark read" 0
    (Doc.inbox_unread_count ~now_ms:now doc_read);
  (* Non-mail blocks omit the mail field from serialized JSON *)
  let plain_blk = Ops.make_block ~now "Ordinary note" in
  let has_mail_key =
    match Codec.json_of_block plain_blk with
    | `Assoc fs -> Option.is_some (List.assoc_opt "mail" fs)
    | _ -> false
  in
  Alcotest.(check bool) "non-mail block omits mail JSON key" false has_mail_key

let () =
  Alcotest.run "cocyrus_core"
    [
      ("date", [ Alcotest.test_case "arithmetic & format" `Quick test_date ]);
      ("syntax", [ Alcotest.test_case "roam/logseq parsing & tags" `Quick test_syntax ]);
      ("ops", [ Alcotest.test_case "outliner operations & drag-drop" `Quick test_outliner_ops ]);
      ("queries", [ Alcotest.test_case "general live query embeds" `Quick test_queries ]);
      ("codec", [ Alcotest.test_case "json roundtrip" `Quick test_codec_roundtrip ]);
      ("markdown", [ Alcotest.test_case "bidirectional markdown sync" `Quick test_markdown_sync ]);
      ( "markdown_doc",
        [
          Alcotest.test_case "markdown document import/export roundtrip" `Quick
            test_markdown_document_import_export;
        ] );
      ("roam", [ Alcotest.test_case "roam json importer" `Quick test_roam_import ]);
      ("snooze", [ Alcotest.test_case "snooze hide, wake & roundtrip" `Quick test_snooze ]);
      ("recurrence", [ Alcotest.test_case "recurrence annotations & next dates" `Quick test_recurrence ]);
      ("streaks", [ Alcotest.test_case "daily routine streaks & history" `Quick test_streaks ]);
      ("paste", [ Alcotest.test_case "structured outline cut/copy/paste" `Quick test_outline_paste ]);
      ("mail", [ Alcotest.test_case "gmail mail metadata schema & inbox counts" `Quick test_mail_schema ]);
    ]
