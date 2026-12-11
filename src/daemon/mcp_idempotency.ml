(* Persistent caller- and workspace-scoped idempotency store for MCP mutations (#7).
   Uses two-phase persistence in <dataDir>/mcp-idempotency.json (0600 perms,
   gitignored, 24h TTL, 500-record cap):
   1. Writes a "pending" record atomically BEFORE executing the mutation.
   2. Upgrades it to "completed" with the final receipt right AFTER commit.
   Crash-window semantics:
   - Crash AFTER "completed" is persisted (or lost HTTP response / orderly
     restart): replay returns the exact original receipt with no second write.
   - Crash BETWEEN "pending" and "completed" (commit outcome uncertain): replay
     returns structured `idempotency_in_doubt` instead of silently duplicating
     or falsely reporting success. *)

open Node_ffi

let ttl_ms = 24.0 *. 3600.0 *. 1000.0
let max_records = 500

type record = {
  scope_key : string; (* caller_id \000 workspace_id \000 tool_name \000 key *)
  payload_hash : string;
  status : string; (* "pending" | "completed" *)
  receipt : Yojson.Safe.t;
  created_at : float;
  expires_at : float;
}

type inflight_entry = {
  inf_payload_hash : string;
  mutable waiters : (Yojson.Safe.t -> unit) list;
}

type t = {
  path : string;
  workspace_id : string;
  mutable records : record list;
  inflight : (string, inflight_entry) Hashtbl.t;
}

(* Canonical JSON serialization with sorted object keys, excluding volatile
   transport-level fields (idempotency_key, include_timing, trace_id). *)
let rec canonicalize_json (j : Yojson.Safe.t) : Yojson.Safe.t =
  match j with
  | `Assoc fs ->
      let sorted =
        fs
        |> List.sort (fun (a, _) (b, _) -> String.compare a b)
        |> List.map (fun (k, v) -> (k, canonicalize_json v))
      in
      `Assoc sorted
  | `List xs -> `List (List.map canonicalize_json xs)
  | other -> other

let payload_hash_of_args (args : Yojson.Safe.t) : string =
  let stripped =
    match args with
    | `Assoc fs ->
        `Assoc
          (List.filter
             (fun (k, _) ->
               k <> "idempotency_key" && k <> "include_timing"
               && k <> "trace_id")
             fs)
    | other -> other
  in
  let canon = Yojson.Safe.to_string (canonicalize_json stripped) in
  Digest.to_hex (Digest.string canon)

let make_scope_key ~caller_id ~workspace_id ~tool_name ~key =
  caller_id ^ "\000" ^ workspace_id ^ "\000" ^ tool_name ^ "\000" ^ key

let take n xs =
  let rec go k acc = function
    | [] -> List.rev acc
    | _ when k <= 0 -> List.rev acc
    | x :: r -> go (k - 1) (x :: acc) r
  in
  go n [] xs

let record_to_json (r : record) : Yojson.Safe.t =
  `Assoc
    [
      ("scopeKey", `String r.scope_key);
      ("payloadHash", `String r.payload_hash);
      ("status", `String r.status);
      ("receipt", r.receipt);
      ("createdAt", `Float r.created_at);
      ("expiresAt", `Float r.expires_at);
    ]

let record_of_json = function
  | `Assoc fs -> (
      let get_s k =
        match List.assoc_opt k fs with Some (`String s) -> Some s | _ -> None
      in
      let get_f k =
        match List.assoc_opt k fs with
        | Some (`Float f) -> Some f
        | Some (`Int i) -> Some (float_of_int i)
        | Some (`Intlit s) -> float_of_string_opt s
        | _ -> None
      in
      let status = Option.value (get_s "status") ~default:"completed" in
      match
        ( get_s "scopeKey",
          get_s "payloadHash",
          List.assoc_opt "receipt" fs,
          get_f "createdAt",
          get_f "expiresAt" )
      with
      | Some scope_key, Some payload_hash, Some receipt, Some created_at, Some expires_at
        ->
          Some
            {
              scope_key;
              payload_hash;
              status;
              receipt;
              created_at;
              expires_at;
            }
      | _ -> None)
  | _ -> None

let prune ~now (records : record list) : record list =
  records
  |> List.filter (fun r -> r.expires_at > now)
  |> take max_records

let persist (t : t) : unit =
  let now = now_ms () in
  t.records <- prune ~now t.records;
  let json =
    `Assoc
      [
        ("ttlHours", `Int 24);
        ("records", `List (List.map record_to_json t.records));
      ]
  in
  write_file_atomic_utf8 t.path (Yojson.Safe.to_string json ^ "\n");
  try
    ignore
      (Js_of_ocaml.Js.Unsafe.meth_call (fs_mod ()) "chmodSync"
         [|
           Js_of_ocaml.Js.Unsafe.inject (Js_of_ocaml.Js.string t.path);
           Js_of_ocaml.Js.Unsafe.inject 0o600;
         |])
  with _ -> ()

let create ~data_dir ~workspace_id : t =
  let path = path_join [ data_dir; "mcp-idempotency.json" ] in
  let now = now_ms () in
  let records =
    match read_file_utf8 path with
    | None -> []
    | Some raw -> (
        try
          match Yojson.Safe.from_string raw with
          | `Assoc fs -> (
              match List.assoc_opt "records" fs with
              | Some (`List xs) ->
                  prune ~now (List.filter_map record_of_json xs)
              | _ -> [])
          | _ -> []
        with _ -> [])
  in
  { path; workspace_id; records; inflight = Hashtbl.create 16 }

let mark_replay (receipt : Yojson.Safe.t) : Yojson.Safe.t =
  match receipt with
  | `Assoc fs -> (
      match List.assoc_opt "content" fs with
      | Some (`List [ `Assoc c_fs ]) -> (
          match List.assoc_opt "text" c_fs with
          | Some (`String raw_txt) -> (
              try
                match Yojson.Safe.from_string raw_txt with
                | `Assoc inner_fs ->
                    let inner' =
                      `Assoc
                        (List.filter (fun (k, _) -> k <> "idempotent_replay") inner_fs
                        @ [ ("idempotent_replay", `Bool true) ])
                    in
                    let c_fs' =
                      List.map
                        (fun (k, v) ->
                          if k = "text" then (k, `String (Yojson.Safe.to_string inner'))
                          else (k, v))
                        c_fs
                    in
                    `Assoc
                      (List.map
                         (fun (k, v) ->
                           if k = "content" then (k, `List [ `Assoc c_fs' ])
                           else (k, v))
                         fs)
                | _ -> receipt
              with _ -> receipt)
          | _ -> receipt)
      | _ -> receipt)
  | other -> other

let is_error_result (res : Yojson.Safe.t) : bool =
  match res with
  | `Assoc fs -> (
      match List.assoc_opt "isError" fs with Some (`Bool true) -> true | _ -> false)
  | _ -> false

let err_tool_response (body : Yojson.Safe.t) : Yojson.Safe.t =
  `Assoc
    [
      ( "content",
        `List
          [
            `Assoc
              [
                ("type", `String "text");
                ("text", `String (Yojson.Safe.to_string body));
              ];
          ] );
      ("isError", `Bool true);
    ]

let conflict_response ~(key : string) : Yojson.Safe.t =
  err_tool_response
    (`Assoc
      [
        ("ok", `Bool false);
        ("error", `String "idempotency_conflict");
        ( "message",
          `String
            (Printf.sprintf
               "idempotency_key %S was already used with a different request payload."
               key) );
        ("idempotency_key", `String key);
      ])

let in_doubt_response ~(key : string) : Yojson.Safe.t =
  err_tool_response
    (`Assoc
      [
        ("ok", `Bool false);
        ("error", `String "idempotency_in_doubt");
        ( "message",
          `String
            (Printf.sprintf
               "A previous request with idempotency_key %S was interrupted before its receipt could be persisted (daemon crash window). Inspect the workspace before retrying with a fresh idempotency_key."
               key) );
        ("idempotency_key", `String key);
      ])

let upsert_record (t : t) (rec_ : record) : unit =
  let rest = List.filter (fun r -> r.scope_key <> rec_.scope_key) t.records in
  t.records <- rec_ :: rest;
  persist t

let remove_record (t : t) (scope_key : string) : unit =
  t.records <- List.filter (fun r -> r.scope_key <> scope_key) t.records;
  persist t

(* Wrap an async MCP mutation with two-phase persistence, concurrent-call
   coalescing, and crash-window detection. *)
let with_idempotency (t : t) ~(caller_id : string) ~(tool_name : string)
    ~(key : string) ~(args : Yojson.Safe.t)
    ~(run : (Yojson.Safe.t -> unit) -> unit) (cb : Yojson.Safe.t -> unit) : unit =
  let key = String.trim key in
  if key = "" then run cb
  else
    let now = now_ms () in
    let scope_key =
      make_scope_key ~caller_id ~workspace_id:t.workspace_id ~tool_name ~key
    in
    let phash = payload_hash_of_args args in
    t.records <- prune ~now t.records;
    match Hashtbl.find_opt t.inflight scope_key with
    | Some inf ->
        if inf.inf_payload_hash = phash then
          inf.waiters <- (fun r -> cb (mark_replay r)) :: inf.waiters
        else cb (conflict_response ~key)
    | None -> (
        match List.find_opt (fun r -> r.scope_key = scope_key) t.records with
        | Some existing when existing.status = "completed" ->
            if existing.payload_hash = phash then cb (mark_replay existing.receipt)
            else cb (conflict_response ~key)
        | Some existing ->
            (* Persisted "pending" record with no in-flight handler means an
               earlier process crashed between phase 1 and phase 2. *)
            if existing.payload_hash = phash then cb (in_doubt_response ~key)
            else cb (conflict_response ~key)
        | None ->
            let inf = { inf_payload_hash = phash; waiters = [] } in
            Hashtbl.replace t.inflight scope_key inf;
            (* Phase 1: durably mark pending before mutating *)
            upsert_record t
              {
                scope_key;
                payload_hash = phash;
                status = "pending";
                receipt = `Null;
                created_at = now;
                expires_at = now +. ttl_ms;
              };
            run (fun res ->
                Hashtbl.remove t.inflight scope_key;
                if is_error_result res then remove_record t scope_key
                else
                  let now2 = now_ms () in
                  upsert_record t
                    {
                      scope_key;
                      payload_hash = phash;
                      status = "completed";
                      receipt = res;
                      created_at = now2;
                      expires_at = now2 +. ttl_ms;
                    };
                cb res;
                List.iter (fun w -> w res) (List.rev inf.waiters)))
