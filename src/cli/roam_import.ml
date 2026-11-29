(* Native OCaml CLI for importing Roam Research JSON exports into cocyrus.
   Compiles natively (ocamlopt) so even multi-hundred-MB Roam exports convert cleanly
   and quickly into compact cocyrus snapshot JSON ready for /api/import or direct bootstrap. *)

open Cocyrus_core

let usage () =
  prerr_endline
    {|Usage: cocyrus-roam-import <roam-export.json> --out <snapshot.json> [options]

Options:
  --out <path>              Output cocyrus snapshot JSON path (required)
  --since <YYYY-MM-DD>      Only import daily notes on or after this date
  --daily-template <title>  Roam page title for Daily Template (auto-detects "daily routine")
  --todos-page <title>      Roam page title for pinned right-pane todos (auto-detects "popcorn" / "Long-Term Todos")
  --todos-title <title>     Display title for the imported todos page (default: "Long-Term Todos")
  --collapse-above <N>      Auto-collapse nested subtrees with >= N blocks (default: 40, 0 to disable)
  --keep-empty              Keep empty 0-block Roam stub pages (skipped by default)
  -h, --help                Show this help message|};
  exit 2

let () =
  let args = Array.to_list Sys.argv |> List.tl in
  let input_file = ref None in
  let out_file = ref None in
  let since_str = ref None in
  let daily_tmpl = ref None in
  let todos_page = ref None in
  let todos_title = ref "Long-Term Todos" in
  let collapse_above = ref 40 in
  let keep_empty = ref false in
  let rec parse = function
    | [] -> ()
    | ("-h" | "--help") :: _ -> usage ()
    | "--out" :: p :: rest ->
        out_file := Some p;
        parse rest
    | "--since" :: d :: rest ->
        since_str := Some d;
        parse rest
    | "--daily-template" :: t :: rest ->
        daily_tmpl := Some t;
        parse rest
    | "--todos-page" :: t :: rest ->
        todos_page := Some t;
        parse rest
    | "--todos-title" :: t :: rest ->
        todos_title := t;
        parse rest
    | "--collapse-above" :: n :: rest -> (
        match int_of_string_opt n with
        | Some v when v >= 0 ->
            collapse_above := v;
            parse rest
        | _ ->
            prerr_endline ("Invalid --collapse-above value: " ^ n);
            exit 2)
    | "--keep-empty" :: rest ->
        keep_empty := true;
        parse rest
    | flag :: _ when String.length flag > 0 && flag.[0] = '-' ->
        prerr_endline ("Unknown option: " ^ flag);
        usage ()
    | path :: rest ->
        input_file := Some path;
        parse rest
  in
  parse args;
  let in_path =
    match !input_file with
    | Some p -> p
    | None ->
        prerr_endline "Error: missing input Roam JSON file.";
        usage ()
  in
  let out_path =
    match !out_file with
    | Some p -> p
    | None ->
        prerr_endline "Error: missing --out <snapshot.json>.";
        usage ()
  in
  let since_date =
    match !since_str with
    | None -> None
    | Some s when String.trim s = "" -> None
    | Some s -> (
        match Date.of_iso (String.trim s) with
        | Some d -> Some d
        | None ->
            prerr_endline ("Error: invalid --since date (expected YYYY-MM-DD): " ^ s);
            exit 2)
  in
  let config : Roam.config =
    {
      since_date;
      daily_template_title = !daily_tmpl;
      todos_page_title = !todos_page;
      todos_target_title = !todos_title;
      auto_collapse_threshold = !collapse_above;
      keep_empty_pages = !keep_empty;
    }
  in
  let t0 = Sys.time () in
  Printf.eprintf "Reading Roam JSON from %s...\n%!" in_path;
  let json =
    try Yojson.Safe.from_file in_path
    with exn ->
      Printf.eprintf "Error reading JSON: %s\n%!" (Printexc.to_string exn);
      exit 1
  in
  let t1 = Sys.time () in
  Printf.eprintf "Parsed JSON in %.2fs. Converting to cocyrus schema...\n%!"
    (t1 -. t0);
  let now_ms = Unix.gettimeofday () *. 1000.0 in
  match Roam.import_yojson ~config ~now:now_ms json with
  | Error err ->
      Printf.eprintf "Import failed: %s\n%!" err;
      exit 1
  | Ok (doc, stats) ->
      let out_json = Codec.to_string doc in
      let oc = open_out_bin out_path in
      output_string oc out_json;
      output_char oc '\n';
      close_out oc;
      let t2 = Sys.time () in
      Printf.printf
        "Imported Roam graph -> %s (%.2fs total)\n\
         \  Source pages:       %d\n\
         \  Imported pages:     %d (%d daily, %d normal, 1 daily template)\n\
         \  Imported blocks:    %d\n\
         \  Skipped old days:   %d\n\
         \  Skipped empty:      %d\n\
         \  Merged CI dups:     %d\n\
         \  Daily template src: %s\n\
         \  Main todos src:     %s\n%!"
        out_path (t2 -. t0) stats.total_source_pages stats.imported_pages
        stats.imported_daily_pages stats.imported_normal_pages
        stats.imported_blocks stats.skipped_old_dailies
        stats.skipped_empty_pages stats.merged_duplicate_pages
        (Option.value stats.daily_template_source ~default:"(none)")
        (Option.value stats.todos_page_source ~default:"(none)")
