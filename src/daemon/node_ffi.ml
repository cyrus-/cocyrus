(* Thin js_of_ocaml FFI bindings to Node.js built-ins + Automerge Node adapters
   exposed on globalThis.CocyrusNodeDeps by sync/run_daemon.mjs. *)

open Js_of_ocaml

let deps () : Js.Unsafe.any =
  Js.Unsafe.get Js.Unsafe.global (Js.string "CocyrusNodeDeps")

let fs_mod () = Js.Unsafe.get (deps ()) (Js.string "fs")
let path_mod () = Js.Unsafe.get (deps ()) (Js.string "path")
let http_mod () = Js.Unsafe.get (deps ()) (Js.string "http")
let os_mod () = Js.Unsafe.get (deps ()) (Js.string "os")
let crypto_mod () = Js.Unsafe.get (deps ()) (Js.string "crypto")
let chokidar_mod () = Js.Unsafe.get (deps ()) (Js.string "chokidar")

let sha256_hex (s : string) : string =
  let h =
    Js.Unsafe.meth_call (crypto_mod ()) "createHash"
      [| Js.Unsafe.inject (Js.string "sha256") |]
  in
  ignore (Js.Unsafe.meth_call h "update" [| Js.Unsafe.inject (Js.string s) |]);
  Js.to_string
    (Js.Unsafe.meth_call h "digest" [| Js.Unsafe.inject (Js.string "hex") |])

let hmac_sha256_hex ~(key : string) ~(msg : string) : string =
  let h =
    Js.Unsafe.meth_call (crypto_mod ()) "createHmac"
      [| Js.Unsafe.inject (Js.string "sha256"); Js.Unsafe.inject (Js.string key) |]
  in
  ignore (Js.Unsafe.meth_call h "update" [| Js.Unsafe.inject (Js.string msg) |]);
  Js.to_string
    (Js.Unsafe.meth_call h "digest" [| Js.Unsafe.inject (Js.string "hex") |])

let timing_safe_equal_hex (a : string) (b : string) : bool =
  if String.length a <> String.length b || String.length a = 0 then false
  else
    try
      let buf_ctor = Js.Unsafe.get Js.Unsafe.global (Js.string "Buffer") in
      let ba =
        Js.Unsafe.meth_call buf_ctor "from"
          [| Js.Unsafe.inject (Js.string a); Js.Unsafe.inject (Js.string "utf8") |]
      in
      let bb =
        Js.Unsafe.meth_call buf_ctor "from"
          [| Js.Unsafe.inject (Js.string b); Js.Unsafe.inject (Js.string "utf8") |]
      in
      Js.to_bool
        (Js.Unsafe.meth_call (crypto_mod ()) "timingSafeEqual" [| ba; bb |])
    with _ -> false

let process_obj () = Js.Unsafe.get Js.Unsafe.global (Js.string "process")

let env_opt (name : string) : string option =
  let env = Js.Unsafe.get (process_obj ()) (Js.string "env") in
  let v = Js.Unsafe.get env (Js.string name) in
  if Js.Optdef.test v then
    let s = Js.to_string (Js.Unsafe.coerce v) in
    if s = "" then None else Some s
  else None

let env_default name default = Option.value (env_opt name) ~default

let env_int name default =
  match env_opt name with
  | Some s -> ( match int_of_string_opt s with Some n -> n | None -> default)
  | None -> default

let repo_root () : string =
  Js.to_string (Js.Unsafe.get (deps ()) (Js.string "repoRoot"))

let homedir () : string =
  Js.to_string (Js.Unsafe.meth_call (os_mod ()) "homedir" [||])

let path_join (parts : string list) : string =
  let args = Array.of_list (List.map (fun s -> Js.Unsafe.inject (Js.string s)) parts) in
  Js.to_string (Js.Unsafe.meth_call (path_mod ()) "join" args)

let path_dirname (p : string) : string =
  Js.to_string
    (Js.Unsafe.meth_call (path_mod ()) "dirname" [| Js.Unsafe.inject (Js.string p) |])

let path_relative ~from ~to_ : string =
  Js.to_string
    (Js.Unsafe.meth_call (path_mod ()) "relative"
       [| Js.Unsafe.inject (Js.string from); Js.Unsafe.inject (Js.string to_) |])

let path_resolve (parts : string list) : string =
  let args = Array.of_list (List.map (fun s -> Js.Unsafe.inject (Js.string s)) parts) in
  Js.to_string (Js.Unsafe.meth_call (path_mod ()) "resolve" args)

let exists_sync (p : string) : bool =
  Js.to_bool
    (Js.Unsafe.meth_call (fs_mod ()) "existsSync" [| Js.Unsafe.inject (Js.string p) |])

let file_mtime_ms (p : string) : float =
  try
    let st =
      Js.Unsafe.meth_call (fs_mod ()) "statSync"
        [| Js.Unsafe.inject (Js.string p) |]
    in
    Js.float_of_number (Js.Unsafe.get st (Js.string "mtimeMs"))
  with _ -> 0.0

let mkdir_p (p : string) =
  let opts = Js.Unsafe.obj [| ("recursive", Js.Unsafe.inject Js._true) |] in
  ignore
    (Js.Unsafe.meth_call (fs_mod ()) "mkdirSync"
       [| Js.Unsafe.inject (Js.string p); Js.Unsafe.inject opts |])

let read_file_utf8 (p : string) : string option =
  try
    let s : Js.js_string Js.t =
      Js.Unsafe.meth_call (fs_mod ()) "readFileSync"
        [| Js.Unsafe.inject (Js.string p); Js.Unsafe.inject (Js.string "utf8") |]
    in
    Some (Js.to_string s)
  with _ -> None

let read_file_buffer (p : string) : Js.Unsafe.any option =
  try
    Some
      (Js.Unsafe.meth_call (fs_mod ()) "readFileSync"
         [| Js.Unsafe.inject (Js.string p) |])
  with _ -> None

let write_file_atomic_utf8 (p : string) (content : string) =
  mkdir_p (path_dirname p);
  let tmp = p ^ ".tmp" in
  ignore
    (Js.Unsafe.meth_call (fs_mod ()) "writeFileSync"
       [|
         Js.Unsafe.inject (Js.string tmp);
         Js.Unsafe.inject (Js.string content);
         Js.Unsafe.inject (Js.string "utf8");
       |]);
  ignore
    (Js.Unsafe.meth_call (fs_mod ()) "renameSync"
       [| Js.Unsafe.inject (Js.string tmp); Js.Unsafe.inject (Js.string p) |])

let write_file_atomic_bytes (p : string) (bytes : Js.Unsafe.any) =
  mkdir_p (path_dirname p);
  let tmp = p ^ ".tmp" in
  ignore
    (Js.Unsafe.meth_call (fs_mod ()) "writeFileSync"
       [| Js.Unsafe.inject (Js.string tmp); bytes |]);
  ignore
    (Js.Unsafe.meth_call (fs_mod ()) "renameSync"
       [| Js.Unsafe.inject (Js.string tmp); Js.Unsafe.inject (Js.string p) |])

let unlink_if_exists (p : string) =
  try
    if exists_sync p then
      ignore
        (Js.Unsafe.meth_call (fs_mod ()) "unlinkSync"
           [| Js.Unsafe.inject (Js.string p) |])
  with _ -> ()

let is_directory (p : string) : bool =
  try
    let st =
      Js.Unsafe.meth_call (fs_mod ()) "statSync" [| Js.Unsafe.inject (Js.string p) |]
    in
    Js.to_bool (Js.Unsafe.meth_call st "isDirectory" [||])
  with _ -> false

let readdir_names (dir : string) : string list =
  try
    let arr : Js.js_string Js.t Js.js_array Js.t =
      Js.Unsafe.meth_call (fs_mod ()) "readdirSync"
        [| Js.Unsafe.inject (Js.string dir) |]
    in
    Array.to_list (Array.map Js.to_string (Js.to_array arr))
  with _ -> []

let rec list_files_recursive (dir : string) : string list =
  if not (exists_sync dir) then []
  else
    List.concat_map
      (fun name ->
        if String.length name > 0 && name.[0] = '.' then []
        else
          let full = path_join [ dir; name ] in
          if is_directory full then list_files_recursive full else [ full ])
      (readdir_names dir)

let now_ms () : float =
  let date_obj = Js.Unsafe.get Js.Unsafe.global (Js.string "Date") in
  Js.float_of_number (Js.Unsafe.meth_call date_obj "now" [||])

let today_date () : Cocyrus_core.Date.t =
  let d = new%js Js.date_now in
  Cocyrus_core.Date.make ~year:d##getFullYear ~month:(d##getMonth + 1)
    ~day:d##getDate

let format_timestamp_hm () : string =
  let d = new%js Js.date_now in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d" d##getFullYear (d##getMonth + 1)
    d##getDate d##getHours d##getMinutes

let set_timeout (ms : int) (fn : unit -> unit) : Js.Unsafe.any =
  Js.Unsafe.fun_call
    (Js.Unsafe.get Js.Unsafe.global (Js.string "setTimeout"))
    [| Js.Unsafe.inject (Js.wrap_callback fn); Js.Unsafe.inject ms |]

let clear_timeout (tid : Js.Unsafe.any) =
  ignore
    (Js.Unsafe.fun_call
       (Js.Unsafe.get Js.Unsafe.global (Js.string "clearTimeout"))
       [| tid |])

let set_interval (ms : int) (fn : unit -> unit) : Js.Unsafe.any =
  Js.Unsafe.fun_call
    (Js.Unsafe.get Js.Unsafe.global (Js.string "setInterval"))
    [| Js.Unsafe.inject (Js.wrap_callback fn); Js.Unsafe.inject ms |]

let log_info (msg : string) =
  let con = Js.Unsafe.get Js.Unsafe.global (Js.string "console") in
  ignore
    (Js.Unsafe.meth_call con "log"
       [| Js.Unsafe.inject (Js.string ("[cocyrus-daemon] " ^ msg)) |])

let log_err (msg : string) =
  let con = Js.Unsafe.get Js.Unsafe.global (Js.string "console") in
  ignore
    (Js.Unsafe.meth_call con "error"
       [| Js.Unsafe.inject (Js.string ("[cocyrus-daemon] " ^ msg)) |])

(* Async subprocess runner (used for non-blocking git commit / git push) *)
let exec_file ~cwd (cmd : string) (args : string list)
    (cb : (string, string) result -> unit) =
  let fn = Js.Unsafe.get (deps ()) (Js.string "execFile") in
  let js_args = Js.array (Array.of_list (List.map Js.string args)) in
  let opts =
    Js.Unsafe.obj
      [|
        ("cwd", Js.Unsafe.inject (Js.string cwd));
        ("timeout", Js.Unsafe.inject 30000);
      |]
  in
  let done_cb =
    Js.wrap_callback (fun (err : Js.Unsafe.any) (stdout : Js.Unsafe.any)
        (stderr : Js.Unsafe.any) ->
        let has_err : bool =
          Js.to_bool
            (Js.Unsafe.fun_call (Js.Unsafe.js_expr "Boolean") [| err |])
        in
        if has_err then
          let err_s =
            try
              let s = Js.to_string (Js.Unsafe.coerce stderr) in
              if String.trim s <> "" then String.trim s
              else
                Js.to_string
                  (Js.Unsafe.coerce (Js.Unsafe.get err (Js.string "message")))
            with _ -> "command failed"
          in
          cb (Error err_s)
        else cb (Ok (Js.to_string (Js.Unsafe.coerce stdout))))
  in
  ignore
    (Js.Unsafe.fun_call fn
       [|
         Js.Unsafe.inject (Js.string cmd);
         Js.Unsafe.inject js_args;
         Js.Unsafe.inject opts;
         Js.Unsafe.inject done_cb;
       |])

let create_nodefs_storage (crdt_dir : string) : Js.Unsafe.any =
  let ctor = Js.Unsafe.get (deps ()) (Js.string "NodeFSStorageAdapter") in
  Js.Unsafe.new_obj ctor [| Js.Unsafe.inject (Js.string crdt_dir) |]

let create_wss () : Js.Unsafe.any =
  let ctor = Js.Unsafe.get (deps ()) (Js.string "WebSocketServer") in
  let opts = Js.Unsafe.obj [| ("noServer", Js.Unsafe.inject Js._true) |] in
  Js.Unsafe.new_obj ctor [| Js.Unsafe.inject opts |]

let create_ws_server_adapter (wss : Js.Unsafe.any) : Js.Unsafe.any =
  let ctor = Js.Unsafe.get (deps ()) (Js.string "NodeWSServerAdapter") in
  Js.Unsafe.new_obj ctor [| wss |]

let wss_client_count (wss : Js.Unsafe.any) : int =
  try
    let clients = Js.Unsafe.get wss (Js.string "clients") in
    Js.Unsafe.get clients (Js.string "size")
  with _ -> 0

let watch_dir (dir : string) ~(on_change : string -> unit) : Js.Unsafe.any =
  let awf =
    Js.Unsafe.obj
      [|
        ("stabilityThreshold", Js.Unsafe.inject 220);
        ("pollInterval", Js.Unsafe.inject 50);
      |]
  in
  let opts =
    Js.Unsafe.obj
      [|
        ("ignoreInitial", Js.Unsafe.inject Js._true);
        ("awaitWriteFinish", Js.Unsafe.inject awf);
        ("persistent", Js.Unsafe.inject Js._true);
      |]
  in
  let watcher =
    Js.Unsafe.meth_call (chokidar_mod ()) "watch"
      [| Js.Unsafe.inject (Js.string dir); Js.Unsafe.inject opts |]
  in
  let cb = Js.wrap_callback (fun p -> on_change (Js.to_string p)) in
  ignore
    (Js.Unsafe.meth_call watcher "on"
       [| Js.Unsafe.inject (Js.string "add"); Js.Unsafe.inject cb |]);
  ignore
    (Js.Unsafe.meth_call watcher "on"
       [| Js.Unsafe.inject (Js.string "change"); Js.Unsafe.inject cb |]);
  watcher

let on_process_signal (sig_name : string) (fn : unit -> unit) =
  ignore
    (Js.Unsafe.meth_call (process_obj ()) "on"
       [|
         Js.Unsafe.inject (Js.string sig_name);
         Js.Unsafe.inject (Js.wrap_callback fn);
       |])

let process_exit (code : int) =
  ignore
    (Js.Unsafe.meth_call (process_obj ()) "exit" [| Js.Unsafe.inject code |])
