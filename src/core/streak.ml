(* Habit / Daily Routine Streak Tracker.
   Any item tagged with #streak in a Daily Template (or on a daily note) is
   tracked across all Daily pages by matching its normalized plain label,
   retroactively counting historical completions with zero schema changes. *)

type index = {
  template_keys : Doc.StringSet.t;
  tracked_keys : Doc.StringSet.t;
  done_by_key : Doc.StringSet.t Doc.StringMap.t;
  daily_dates : Doc.StringSet.t;
}

type stats = {
  key : string;
  label : string;
  as_of : Date.t;
  current : int;
  done_today : bool;
  best : int;
  best_range : (Date.t * Date.t) option;
  last_30_done : int;
  total_done : int;
  done_dates : Doc.StringSet.t;
  daily_dates : Doc.StringSet.t;
}

let display_label (raw : string) : string =
  let without_tag = Syntax.remove_tag ~tag:"streak" raw in
  let meta = Syntax.parse_block_meta without_tag in
  if String.trim meta.body = "" then ""
  else
    let lbl = Syntax.plain_label without_tag in
    if lbl = "Untitled task" then "" else lbl

let canonical_key (raw : string) : string =
  String.lowercase_ascii (display_label raw)

let index_cache : (Doc.t * index) option ref = ref None
let stats_cache : (Doc.t * string * (string, stats) Hashtbl.t) option ref = ref None

let add_done (m : Doc.StringSet.t Doc.StringMap.t) key iso =
  let prev =
    match Doc.StringMap.find_opt key m with
    | Some s -> s
    | None -> Doc.StringSet.empty
  in
  Doc.StringMap.add key (Doc.StringSet.add iso prev) m

let remove_done (m : Doc.StringSet.t Doc.StringMap.t) key iso =
  match Doc.StringMap.find_opt key m with
  | None -> m
  | Some s -> Doc.StringMap.add key (Doc.StringSet.remove iso s) m

let build_index (doc : Doc.t) : index =
  (* 1. Collect canonical keys tagged #streak in any Template page *)
  let template_keys =
    Doc.StringMap.fold
      (fun _ (p : Doc.page) acc ->
        if p.kind <> Doc.Template then acc
        else
          let ids = Doc.subtree_ids doc p.children in
          List.fold_left
            (fun s bid ->
              match Doc.get_block doc bid with
              | Some b when Syntax.has_tag ~tag:"streak" b.content ->
                  let k = canonical_key b.content in
                  if k = "" then s else Doc.StringSet.add k s
              | _ -> s)
            acc ids)
      doc.pages Doc.StringSet.empty
  in
  let done_by_key = ref Doc.StringMap.empty in
  let daily_dates = ref Doc.StringSet.empty in
  let extra_keys = ref Doc.StringSet.empty in
  let daily_pages = ref [] in
  Doc.StringMap.iter
    (fun _ (p : Doc.page) ->
      match p.kind with
      | Doc.Daily iso ->
          daily_dates := Doc.StringSet.add iso !daily_dates;
          daily_pages := (iso, p) :: !daily_pages
      | _ -> ())
    doc.pages;
  (* 2. Single pass over daily pages: collect DONE completions for template_keys
        and discover any ad-hoc #streak tags placed directly on daily notes. *)
  List.iter
    (fun (iso, (p : Doc.page)) ->
      let ids = Doc.subtree_ids doc p.children in
      List.iter
        (fun bid ->
          match Doc.get_block doc bid with
          | None -> ()
          | Some b ->
              let has_tag = Syntax.has_tag ~tag:"streak" b.content in
              let meta = Syntax.parse_block_meta b.content in
              let is_done =
                match meta.todo with Some (Syntax.Done, _) -> true | _ -> false
              in
              if has_tag || (is_done && not (Doc.StringSet.is_empty template_keys))
              then (
                let k = canonical_key b.content in
                if k <> "" then (
                  if has_tag && not (Doc.StringSet.mem k template_keys) then
                    extra_keys := Doc.StringSet.add k !extra_keys;
                  if is_done && Doc.StringSet.mem k template_keys then
                    done_by_key := add_done !done_by_key k iso)))
        ids)
    !daily_pages;
  (* 3. If any ad-hoc daily #streak keys were found outside templates, backfill
        their historical DONE dates too. *)
  if not (Doc.StringSet.is_empty !extra_keys) then
    List.iter
      (fun (iso, (p : Doc.page)) ->
        let ids = Doc.subtree_ids doc p.children in
        List.iter
          (fun bid ->
            match Doc.get_block doc bid with
            | Some b -> (
                match (Syntax.parse_block_meta b.content).todo with
                | Some (Syntax.Done, _) ->
                    let k = canonical_key b.content in
                    if k <> "" && Doc.StringSet.mem k !extra_keys then
                      done_by_key := add_done !done_by_key k iso
                | _ -> ())
            | None -> ())
          ids)
      !daily_pages;
  let tracked_keys = Doc.StringSet.union template_keys !extra_keys in
  {
    template_keys;
    tracked_keys;
    done_by_key = !done_by_key;
    daily_dates = !daily_dates;
  }

let index_of_doc (doc : Doc.t) : index =
  match !index_cache with
  | Some (d, idx) when d == doc -> idx
  | _ ->
      let idx = build_index doc in
      index_cache := Some (doc, idx);
      idx

let is_done_content s =
  match (Syntax.parse_block_meta s).todo with
  | Some (Syntax.Done, _) -> true
  | _ -> false

(* O(1) incremental cache carry-forward for single-block edits/toggles so typing
   or checking off items never triggers a full scan of historical daily notes. *)
let note_block_change ~(prev_doc : Doc.t) ~(next_doc : Doc.t)
    ~(block_id : Doc.block_id) : unit =
  match !index_cache with
  | Some (d, idx) when d == prev_doc && prev_doc.pages == next_doc.pages -> (
      match (Doc.get_block prev_doc block_id, Doc.get_block next_doc block_id) with
      | Some pb, Some nb ->
          let p_done = is_done_content pb.content in
          let n_done = is_done_content nb.content in
          let p_tag = Syntax.has_tag ~tag:"streak" pb.content in
          let n_tag = Syntax.has_tag ~tag:"streak" nb.content in
          let carry_unchanged () =
            index_cache := Some (next_doc, idx);
            match !stats_cache with
            | Some (sd, iso, t) when sd == prev_doc ->
                stats_cache := Some (next_doc, iso, t)
            | _ -> ()
          in
          if (not p_done) && (not n_done) && (not p_tag) && (not n_tag) then
            carry_unchanged ()
          else if p_tag = n_tag then (
            let p_key = if p_done || p_tag then canonical_key pb.content else "" in
            let n_key = if n_done || n_tag then canonical_key nb.content else "" in
            if p_done = n_done && p_key = n_key then carry_unchanged ()
            else if
              (not p_tag)
              && (p_key = "" || not (Doc.StringSet.mem p_key idx.tracked_keys))
              && (n_key = "" || not (Doc.StringSet.mem n_key idx.tracked_keys))
            then carry_unchanged ()
            else if p_key = n_key && n_key <> "" && Doc.StringSet.mem n_key idx.tracked_keys
            then (
              match
                Option.bind
                  (Doc.find_page_of_block next_doc block_id)
                  (Doc.get_page next_doc)
              with
              | Some { Doc.kind = Doc.Daily iso; children; _ } ->
                  let still_done =
                    n_done
                    || List.exists
                         (fun bid ->
                           match Doc.get_block next_doc bid with
                           | Some b ->
                               is_done_content b.content
                               && canonical_key b.content = n_key
                           | None -> false)
                         (Doc.subtree_ids next_doc children)
                  in
                  let done_by_key =
                    if still_done then add_done idx.done_by_key n_key iso
                    else remove_done idx.done_by_key n_key iso
                  in
                  index_cache := Some (next_doc, { idx with done_by_key });
                  (match !stats_cache with
                  | Some (sd, s_iso, t) when sd == prev_doc ->
                      Hashtbl.remove t n_key;
                      stats_cache := Some (next_doc, s_iso, t)
                  | _ -> ())
              | Some _ -> carry_unchanged ()
              | None -> ()))
      | _ -> ())
  | _ -> ()

(* O(1) cache carry-forward for block splits / inserts (Enter) when neither the
   split block nor the new empty/TODO sibling alters streak completions or tags. *)
let note_block_insert ~(prev_doc : Doc.t) ~(next_doc : Doc.t)
    ~(orig_id : Doc.block_id) ~(new_id : Doc.block_id) : unit =
  match !index_cache with
  | Some (d, idx) when d == prev_doc -> (
      match
        ( Doc.get_block prev_doc orig_id,
          Doc.get_block next_doc orig_id,
          Doc.get_block next_doc new_id )
      with
      | Some pb, Some nb, Some fresh ->
          let fresh_ok =
            (not (is_done_content fresh.content))
            && not (Syntax.has_tag ~tag:"streak" fresh.content)
          in
          let p_done = is_done_content pb.content in
          let n_done = is_done_content nb.content in
          let p_tag = Syntax.has_tag ~tag:"streak" pb.content in
          let n_tag = Syntax.has_tag ~tag:"streak" nb.content in
          let orig_ok =
            p_done = n_done && p_tag = n_tag
            && ((not p_done && not p_tag)
               || canonical_key pb.content = canonical_key nb.content)
          in
          if fresh_ok && orig_ok then (
            index_cache := Some (next_doc, idx);
            match !stats_cache with
            | Some (sd, iso, t) when sd == prev_doc ->
                stats_cache := Some (next_doc, iso, t)
            | _ -> ())
      | _ -> ())
  | _ -> ()

(* General O(k) streak cache reconciliation for ANY tracked mutation (Enter,
   Backspace, Indent, Outdent, Toggle_todo, Archive, Snooze, Delete, etc.):
   carries the streak index forward whenever no touched block altered #streak
   tags or DONE completions, and incrementally patches single-block DONE toggles. *)
let reconcile ~(prev_doc : Doc.t) ~(next_doc : Doc.t) ~(dirty : Doc.dirty_set) :
    unit =
  if prev_doc == next_doc || dirty.dirty_overflow then ()
  else
    match !index_cache with
    | Some (d, idx) when d == prev_doc ->
        let pages_changed_kind =
          List.exists
            (fun pid ->
              match (Doc.get_page prev_doc pid, Doc.get_page next_doc pid) with
              | Some p1, Some p2 -> p1.kind <> p2.kind
              | _ -> true)
            dirty.dirty_pages
        in
        if not pages_changed_kind then (
          (* Fast check: did any dirty block touch #streak or a tracked DONE item? *)
          let changed_tracked = ref [] in
          let needs_rebuild = ref false in
          List.iter
            (fun bid ->
              if not !needs_rebuild then
                match (Doc.get_block prev_doc bid, Doc.get_block next_doc bid) with
                | Some pb, Some nb ->
                    let p_done = is_done_content pb.content in
                    let n_done = is_done_content nb.content in
                    let p_tag = Syntax.has_tag ~tag:"streak" pb.content in
                    let n_tag = Syntax.has_tag ~tag:"streak" nb.content in
                    if p_tag <> n_tag then needs_rebuild := true
                    else if p_done || n_done || p_tag then (
                      let pk = canonical_key pb.content in
                      let nk = canonical_key nb.content in
                      if p_done = n_done && pk = nk then ()
                      else if
                        (not p_tag)
                        && (pk = "" || not (Doc.StringSet.mem pk idx.tracked_keys))
                        && (nk = "" || not (Doc.StringSet.mem nk idx.tracked_keys))
                      then ()
                      else if pk = nk && nk <> "" && Doc.StringSet.mem nk idx.tracked_keys
                      then changed_tracked := (bid, nk, n_done) :: !changed_tracked
                      else needs_rebuild := true)
                | Some pb, None ->
                    let p_done = is_done_content pb.content in
                    let p_tag = Syntax.has_tag ~tag:"streak" pb.content in
                    if p_tag then needs_rebuild := true
                    else if p_done then (
                      let pk = canonical_key pb.content in
                      if pk <> "" && Doc.StringSet.mem pk idx.tracked_keys then
                        needs_rebuild := true)
                | None, Some nb ->
                    let n_done = is_done_content nb.content in
                    let n_tag = Syntax.has_tag ~tag:"streak" nb.content in
                    if n_tag then needs_rebuild := true
                    else if n_done then (
                      let nk = canonical_key nb.content in
                      if nk <> "" && Doc.StringSet.mem nk idx.tracked_keys then
                        needs_rebuild := true)
                | None, None -> ())
            dirty.dirty_blocks;
          if not !needs_rebuild then (
            match !changed_tracked with
            | [] ->
                index_cache := Some (next_doc, idx);
                (match !stats_cache with
                | Some (sd, iso, t) when sd == prev_doc ->
                    stats_cache := Some (next_doc, iso, t)
                | _ -> ())
            | [ (bid, key, n_done) ] -> (
                match
                  Option.bind
                    (Doc.find_page_of_block next_doc bid)
                    (Doc.get_page next_doc)
                with
                | Some { Doc.kind = Doc.Daily iso; children; _ } ->
                    let still_done =
                      n_done
                      || List.exists
                           (fun b ->
                             match Doc.get_block next_doc b with
                             | Some blk ->
                                 is_done_content blk.content
                                 && canonical_key blk.content = key
                             | None -> false)
                           (Doc.subtree_ids next_doc children)
                    in
                    let done_by_key =
                      if still_done then add_done idx.done_by_key key iso
                      else remove_done idx.done_by_key key iso
                    in
                    index_cache := Some (next_doc, { idx with done_by_key });
                    (match !stats_cache with
                    | Some (sd, s_iso, t) when sd == prev_doc ->
                        Hashtbl.remove t key;
                        stats_cache := Some (next_doc, s_iso, t)
                    | _ -> ())
                | Some _ ->
                    index_cache := Some (next_doc, idx);
                    (match !stats_cache with
                    | Some (sd, s_iso, t) when sd == prev_doc ->
                        stats_cache := Some (next_doc, s_iso, t)
                    | _ -> ())
                | None -> ())
            | _ -> ()))
    | _ -> ()

let is_block_tracked (doc : Doc.t) (blk : Doc.block) : bool =
  let meta = Syntax.parse_block_meta blk.content in
  if meta.heading > 0 || Option.is_none meta.todo then false
  else if Syntax.has_tag ~tag:"streak" blk.content then
    canonical_key blk.content <> ""
  else
    let idx = index_of_doc doc in
    if Doc.StringSet.is_empty idx.template_keys then false
    else
      let k = canonical_key blk.content in
      k <> "" && Doc.StringSet.mem k idx.template_keys

let compute_stats ~(as_of : Date.t) ~(label : string) (idx : index) (key : string) :
    stats =
  let done_dates =
    match Doc.StringMap.find_opt key idx.done_by_key with
    | Some s -> s
    | None -> Doc.StringSet.empty
  in
  let as_of_iso = Date.to_iso as_of in
  let done_today = Doc.StringSet.mem as_of_iso done_dates in
  let rec count_back d acc =
    if Doc.StringSet.mem (Date.to_iso d) done_dates then
      count_back (Date.prev_day d) (acc + 1)
    else acc
  in
  let current =
    if done_today then count_back as_of 0
    else count_back (Date.prev_day as_of) 0
  in
  let sorted_dates =
    Doc.StringSet.fold
      (fun iso acc ->
        match Date.of_iso iso with
        | Some d when Date.compare d as_of <= 0 -> d :: acc
        | _ -> acc)
      done_dates []
    |> List.sort Date.compare
  in
  let total_done = List.length sorted_dates in
  let best, best_range =
    let rec walk best_len best_rng run_start run_prev run_len = function
      | [] ->
          if run_len >= best_len && run_len > 0 then
            (run_len, Some (run_start, run_prev))
          else (best_len, best_rng)
      | d :: rest ->
          if Date.equal d (Date.next_day run_prev) then
            walk best_len best_rng run_start d (run_len + 1) rest
          else
            let best_len, best_rng =
              if run_len >= best_len && run_len > 0 then
                (run_len, Some (run_start, run_prev))
              else (best_len, best_rng)
            in
            walk best_len best_rng d d 1 rest
    in
    match sorted_dates with
    | [] -> (0, None)
    | first :: rest -> walk 0 None first first 1 rest
  in
  let last_30_done =
    let rec go d n acc =
      if n <= 0 then acc
      else
        let hit = if Doc.StringSet.mem (Date.to_iso d) done_dates then 1 else 0 in
        go (Date.prev_day d) (n - 1) (acc + hit)
    in
    go as_of 30 0
  in
  {
    key;
    label;
    as_of;
    current;
    done_today;
    best;
    best_range;
    last_30_done;
    total_done;
    done_dates;
    daily_dates = idx.daily_dates;
  }

let stats_for_key (doc : Doc.t) ~(as_of : Date.t) ~(label : string) (key : string) :
    stats =
  let as_of_iso = Date.to_iso as_of in
  let tbl =
    match !stats_cache with
    | Some (d, iso, t) when d == doc && iso = as_of_iso -> t
    | _ ->
        let t = Hashtbl.create 16 in
        stats_cache := Some (doc, as_of_iso, t);
        t
  in
  match Hashtbl.find_opt tbl key with
  | Some s -> { s with label }
  | None ->
      let idx = index_of_doc doc in
      let s = compute_stats ~as_of ~label idx key in
      Hashtbl.replace tbl key s;
      s

let stats_for_block (doc : Doc.t) ~(as_of : Date.t) (blk : Doc.block) :
    stats option =
  if not (is_block_tracked doc blk) then None
  else
    let label = display_label blk.content in
    let key = String.lowercase_ascii label in
    if key = "" then None else Some (stats_for_key doc ~as_of ~label key)
