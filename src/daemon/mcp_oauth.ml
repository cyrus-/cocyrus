(* Lightweight MCP OAuth 2.1 Authorization Server with Dynamic Client Registration
   (RFC 7591), Protected Resource Metadata (RFC 9728), Authorization Server
   Metadata (RFC 8414 / OIDC), and PKCE (S256).

   Enables Claude Web/Mobile, ChatGPT Web/Mobile, and Gemini Web/Mobile to
   connect to cocyrus by simply pasting https://<host>/cocyrus/mcp and clicking
   Approve (using the user's existing cocyrus login cookie or passphrase). *)

open Js_of_ocaml
open Node_ffi
module Http = Cycommon_node.Http

let access_token_ttl_ms = 30.0 *. 86400.0 *. 1000.0 (* 30 days *)
let refresh_token_ttl_ms = 180.0 *. 86400.0 *. 1000.0 (* 180 days *)
let auth_code_ttl_ms = 300.0 *. 1000.0 (* 5 minutes *)
let csrf_ttl_ms = 600.0 *. 1000.0 (* 10 minutes *)
let max_clients = 100
let max_tokens = 50

type oauth_client = {
  client_id : string;
  client_name : string;
  redirect_uris : string list;
  created_at : float;
}

type oauth_token = {
  token_id : string;
  access_token : string;
  refresh_token : string;
  client_id : string;
  client_name : string;
  scope : string;
  resource : string;
  created_at : float;
  expires_at : float;
  refresh_expires_at : float;
}

type auth_code = {
  code : string;
  client_id : string;
  client_name : string;
  redirect_uri : string;
  code_challenge : string;
  scope : string;
  resource : string;
  expires_at : float;
}

type t = {
  path : string;
  mutable clients : oauth_client list;
  mutable tokens : oauth_token list;
  codes : (string, auth_code) Hashtbl.t;
  csrf_nonces : (string, float) Hashtbl.t;
}

(* ---------- Crypto & URL helpers ---------- *)

let random_hex bytes =
  let buf =
    Js.Unsafe.meth_call (crypto_mod ()) "randomBytes" [| Js.Unsafe.inject bytes |]
  in
  Js.to_string
    (Js.Unsafe.meth_call buf "toString" [| Js.Unsafe.inject (Js.string "hex") |])

let sha256_base64url (s : string) : string =
  let h =
    Js.Unsafe.meth_call (crypto_mod ()) "createHash"
      [| Js.Unsafe.inject (Js.string "sha256") |]
  in
  ignore (Js.Unsafe.meth_call h "update" [| Js.Unsafe.inject (Js.string s) |]);
  Js.to_string
    (Js.Unsafe.meth_call h "digest"
       [| Js.Unsafe.inject (Js.string "base64url") |])

let constant_time_equal (a : string) (b : string) : bool =
  if a = "" || b = "" then false
  else
    let ha = sha256_base64url a in
    let hb = sha256_base64url b in
    let buf_ctor = Js.Unsafe.get Js.Unsafe.global (Js.string "Buffer") in
    let ba = Js.Unsafe.meth_call buf_ctor "from" [| Js.Unsafe.inject (Js.string ha) |] in
    let bb = Js.Unsafe.meth_call buf_ctor "from" [| Js.Unsafe.inject (Js.string hb) |] in
    Js.to_bool
      (Js.Unsafe.meth_call (crypto_mod ()) "timingSafeEqual" [| ba; bb |])

let url_encode (s : string) : string =
  Js.to_string (Js.encodeURIComponent (Js.string s))

let url_decode (s : string) : string =
  let plus_to_space = String.map (fun c -> if c = '+' then ' ' else c) s in
  try Js.to_string (Js.decodeURIComponent (Js.string plus_to_space))
  with _ -> plus_to_space

let html_escape (s : string) : string =
  let buf = Buffer.create (String.length s) in
  String.iter
    (function
      | '&' -> Buffer.add_string buf "&amp;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | '"' -> Buffer.add_string buf "&quot;"
      | '\'' -> Buffer.add_string buf "&#39;"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let parse_kv_encoded (raw : string) : (string * string) list =
  if String.trim raw = "" then []
  else
    String.split_on_char '&' raw
    |> List.filter_map (fun part ->
           if part = "" then None
           else
             match String.index_opt part '=' with
             | None -> Some (url_decode part, "")
             | Some i ->
                 let k = url_decode (String.sub part 0 i) in
                 let v =
                   url_decode (String.sub part (i + 1) (String.length part - i - 1))
                 in
                 Some (k, v))

let query_params_of_req (req : Http.req) : (string * string) list =
  let u = Http.url req in
  match String.index_opt u '?' with
  | None -> []
  | Some i ->
      parse_kv_encoded (String.sub u (i + 1) (String.length u - i - 1))

let kv_get params k =
  match List.assoc_opt k params with Some v -> String.trim v | None -> ""

let starts_with ~prefix s =
  let plen = String.length prefix in
  String.length s >= plen && String.sub s 0 plen = prefix

let is_valid_redirect_uri (u : string) : bool =
  let s = String.trim u in
  let low = String.lowercase_ascii s in
  String.length s >= 8 && String.length s <= 2048
  && (not (String.contains s '\r'))
  && (not (String.contains s '\n'))
  && (not (String.contains s ' '))
  && (starts_with ~prefix:"https://" low
     || starts_with ~prefix:"http://localhost" low
     || starts_with ~prefix:"http://127.0.0.1" low
     || starts_with ~prefix:"http://[::1]" low)

let host_of_url (u : string) : string =
  try
    let url_ctor = Js.Unsafe.get Js.Unsafe.global (Js.string "URL") in
    let parsed = Js.Unsafe.new_obj url_ctor [| Js.Unsafe.inject (Js.string u) |] in
    Js.to_string (Js.Unsafe.get parsed (Js.string "host"))
  with _ -> u

let public_base_url (req : Http.req) : string =
  let scheme = if Http.is_https req then "https" else "http" in
  let xfh = String.trim (Http.header req "x-forwarded-host") in
  let host =
    if xfh <> "" && Http.is_loopback req then xfh
    else
      let h = String.trim (Http.header req "host") in
      if h <> "" then h else "127.0.0.1:4242"
  in
  let prefix = Http.forwarded_prefix req in
  scheme ^ "://" ^ host ^ prefix

let cors_headers =
  [
    ("Access-Control-Allow-Origin", "*");
    ("Access-Control-Allow-Methods", "GET, POST, DELETE, OPTIONS");
    ( "Access-Control-Allow-Headers",
      "Accept, Authorization, Content-Type, Last-Event-ID, Mcp-Session-Id, MCP-Protocol-Version, X-Trace-Id" );
    ( "Access-Control-Expose-Headers",
      "WWW-Authenticate, Mcp-Session-Id, Server-Timing, X-Trace-Id" );
  ]

let handle_cors_preflight (res : Http.res) =
  Http.write_head res 204 cors_headers;
  ignore (Js.Unsafe.meth_call res "end" [||])

(* ---------- Persistence ---------- *)

let take n xs =
  let rec go k acc = function
    | [] -> List.rev acc
    | _ when k <= 0 -> List.rev acc
    | x :: r -> go (k - 1) (x :: acc) r
  in
  go n [] xs

let client_to_json (c : oauth_client) =
  `Assoc
    [
      ("clientId", `String c.client_id);
      ("clientName", `String c.client_name);
      ("redirectUris", `List (List.map (fun s -> `String s) c.redirect_uris));
      ("createdAt", `Float c.created_at);
    ]

let token_to_json (tok : oauth_token) =
  `Assoc
    [
      ("tokenId", `String tok.token_id);
      ("accessToken", `String tok.access_token);
      ("refreshToken", `String tok.refresh_token);
      ("clientId", `String tok.client_id);
      ("clientName", `String tok.client_name);
      ("scope", `String tok.scope);
      ("resource", `String tok.resource);
      ("createdAt", `Float tok.created_at);
      ("expiresAt", `Float tok.expires_at);
      ("refreshExpiresAt", `Float tok.refresh_expires_at);
    ]

let j_str fields k d =
  match List.assoc_opt k fields with Some (`String s) -> s | _ -> d

let j_flt fields k d =
  match List.assoc_opt k fields with
  | Some (`Float f) -> f
  | Some (`Int i) -> float_of_int i
  | _ -> d

let j_str_list fields k =
  match List.assoc_opt k fields with
  | Some (`List xs) ->
      List.filter_map (function `String s -> Some s | _ -> None) xs
  | _ -> []

let client_of_json = function
  | `Assoc fs ->
      let id = j_str fs "clientId" "" in
      if id = "" then None
      else
        Some
          {
            client_id = id;
            client_name = j_str fs "clientName" "MCP Client";
            redirect_uris = j_str_list fs "redirectUris";
            created_at = j_flt fs "createdAt" 0.0;
          }
  | _ -> None

let token_of_json = function
  | `Assoc fs ->
      let at = j_str fs "accessToken" "" in
      if at = "" then None
      else
        Some
          {
            token_id = j_str fs "tokenId" (String.sub at 0 (min 12 (String.length at)));
            access_token = at;
            refresh_token = j_str fs "refreshToken" "";
            client_id = j_str fs "clientId" "";
            client_name = j_str fs "clientName" "MCP Client";
            scope = j_str fs "scope" "mcp:tools mcp:resources";
            resource = j_str fs "resource" "";
            created_at = j_flt fs "createdAt" 0.0;
            expires_at = j_flt fs "expiresAt" 0.0;
            refresh_expires_at = j_flt fs "refreshExpiresAt" 0.0;
          }
  | _ -> None

let persist (t : t) =
  let json =
    `Assoc
      [
        ("clients", `List (List.map client_to_json t.clients));
        ("tokens", `List (List.map token_to_json t.tokens));
      ]
  in
  write_file_atomic_utf8 t.path (Yojson.Safe.pretty_to_string json ^ "\n");
  (try
     ignore
       (Js.Unsafe.meth_call (fs_mod ()) "chmodSync"
          [| Js.Unsafe.inject (Js.string t.path); Js.Unsafe.inject 0o600 |])
   with _ -> ())

let create ~data_dir : t =
  let path = path_join [ data_dir; "mcp-oauth.json" ] in
  let now = now_ms () in
  let clients, tokens =
    match read_file_utf8 path with
    | None -> ([], [])
    | Some raw -> (
        try
          match Yojson.Safe.from_string raw with
          | `Assoc fs ->
              let cs =
                match List.assoc_opt "clients" fs with
                | Some (`List xs) -> List.filter_map client_of_json xs
                | _ -> []
              in
              let ts =
                match List.assoc_opt "tokens" fs with
                | Some (`List xs) ->
                    List.filter_map token_of_json xs
                    |> List.filter (fun tk -> tk.refresh_expires_at > now)
                | _ -> []
              in
              (take max_clients cs, take max_tokens ts)
          | _ -> ([], [])
        with _ -> ([], []))
  in
  {
    path;
    clients;
    tokens;
    codes = Hashtbl.create 16;
    csrf_nonces = Hashtbl.create 16;
  }

(* ---------- Bearer verification & 401 challenge ---------- *)

let extract_bearer (req : Http.req) : string option =
  let hdr = String.trim (Http.header req "authorization") in
  let plen = 7 in
  if
    String.length hdr > plen
    && String.lowercase_ascii (String.sub hdr 0 plen) = "bearer "
  then Some (String.trim (String.sub hdr plen (String.length hdr - plen)))
  else None

let verify_bearer_token (t : t) (req : Http.req) : bool =
  match extract_bearer req with
  | None -> false
  | Some tok ->
      let now = now_ms () in
      List.exists
        (fun (tk : oauth_token) ->
          tk.expires_at > now && constant_time_equal tk.access_token tok)
        t.tokens

let identify_bearer_client (t : t) (req : Http.req) : string option =
  match extract_bearer req with
  | None -> None
  | Some tok ->
      let now = now_ms () in
      match
        List.find_opt
          (fun (tk : oauth_token) ->
            tk.expires_at > now && constant_time_equal tk.access_token tok)
          t.tokens
      with
      | Some tk -> Some ("oauth:" ^ tk.client_id)
      | None -> None

let send_mcp_unauthorized (req : Http.req) (res : Http.res) =
  let base = public_base_url req in
  let www_auth =
    Printf.sprintf
      {|Bearer realm="cocyrus", resource_metadata="%s/.well-known/oauth-protected-resource"|}
      base
  in
  Http.send_json
    ~extra_headers:(("WWW-Authenticate", www_auth) :: cors_headers)
    res 401
    (`Assoc
      [
        ("error", `String "unauthorized");
        ("error_description", `String "Bearer token or OAuth authorization required");
      ])

(* ---------- Discovery metadata endpoints ---------- *)

let handle_protected_resource_metadata (req : Http.req) (res : Http.res) =
  let base = public_base_url req in
  Http.send_json ~extra_headers:cors_headers res 200
    (`Assoc
      [
        ("resource", `String (base ^ "/mcp"));
        ("authorization_servers", `List [ `String base ]);
        ("scopes_supported", `List [ `String "mcp:tools"; `String "mcp:resources" ]);
        ("bearer_methods_supported", `List [ `String "header" ]);
      ])

let handle_auth_server_metadata (req : Http.req) (res : Http.res) =
  let base = public_base_url req in
  Http.send_json ~extra_headers:cors_headers res 200
    (`Assoc
      [
        ("issuer", `String base);
        ("authorization_endpoint", `String (base ^ "/oauth/authorize"));
        ("token_endpoint", `String (base ^ "/oauth/token"));
        ("registration_endpoint", `String (base ^ "/oauth/register"));
        ("revocation_endpoint", `String (base ^ "/oauth/revoke"));
        ("response_types_supported", `List [ `String "code" ]);
        ( "grant_types_supported",
          `List [ `String "authorization_code"; `String "refresh_token" ] );
        ( "token_endpoint_auth_methods_supported",
          `List [ `String "none"; `String "client_secret_post" ] );
        ("code_challenge_methods_supported", `List [ `String "S256" ]);
        ("scopes_supported", `List [ `String "mcp:tools"; `String "mcp:resources" ]);
        ("client_id_metadata_document_supported", `Bool true);
      ])

(* ---------- Dynamic Client Registration (POST /oauth/register) ---------- *)

let handle_register (t : t) (req : Http.req) (res : Http.res) =
  Http.read_body req (fun body ->
      match
        try Ok (Yojson.Safe.from_string body)
        with exn -> Error (Printexc.to_string exn)
      with
      | Error e ->
          Http.send_json ~extra_headers:cors_headers res 400
            (`Assoc
              [
                ("error", `String "invalid_client_metadata");
                ("error_description", `String ("Invalid JSON: " ^ e));
              ])
      | Ok (`Assoc fs) ->
          let raw_uris = j_str_list fs "redirect_uris" in
          let valid_uris = List.filter is_valid_redirect_uri raw_uris in
          if valid_uris = [] then
            Http.send_json ~extra_headers:cors_headers res 400
              (`Assoc
                [
                  ("error", `String "invalid_redirect_uri");
                  ( "error_description",
                    `String
                      "redirect_uris must include at least one valid https:// or localhost URI"
                  );
                ])
          else
            let raw_name = String.trim (j_str fs "client_name" "") in
            let client_name =
              if raw_name <> "" then raw_name
              else host_of_url (List.hd valid_uris)
            in
            let now = now_ms () in
            let client_id = "mcpc_" ^ random_hex 12 in
            let c =
              {
                client_id;
                client_name;
                redirect_uris = valid_uris;
                created_at = now;
              }
            in
            t.clients <- take max_clients (c :: t.clients);
            persist t;
            log_info
              (Printf.sprintf "Registered MCP OAuth client %s (%s)" client_name
                 client_id);
            Http.send_json ~extra_headers:cors_headers res 201
              (`Assoc
                [
                  ("client_id", `String c.client_id);
                  ("client_name", `String c.client_name);
                  ( "redirect_uris",
                    `List (List.map (fun s -> `String s) c.redirect_uris) );
                  ( "grant_types",
                    `List [ `String "authorization_code"; `String "refresh_token" ]
                  );
                  ("response_types", `List [ `String "code" ]);
                  ("token_endpoint_auth_method", `String "none");
                  ("client_id_issued_at", `Int (int_of_float (now /. 1000.0)));
                ])
      | Ok _ ->
          Http.send_json ~extra_headers:cors_headers res 400
            (`Assoc [ ("error", `String "invalid_client_metadata") ]))

(* ---------- Authorization Consent Page (GET/POST /oauth/authorize) ---------- *)

let lookup_client_for_authorize (t : t) ~client_id ~redirect_uri :
    (string, string) result =
  if client_id = "" then Error "Missing client_id"
  else if not (is_valid_redirect_uri redirect_uri) then
    Error "Invalid redirect_uri"
  else
    match List.find_opt (fun (c : oauth_client) -> c.client_id = client_id) t.clients with
    | Some c ->
        if List.mem redirect_uri c.redirect_uris then Ok c.client_name
        else Error "redirect_uri does not match registered client"
    | None ->
        (* Support Client ID Metadata Documents (https://... client_id) *)
        if starts_with ~prefix:"https://" (String.lowercase_ascii client_id) then
          Ok (host_of_url client_id)
        else Error "Unknown client_id (register via /oauth/register first)"

let render_consent_html ~base ~client_name ~redirect_host ~already_signed_in
    ~error_msg ~csrf ~client_id ~redirect_uri ~state ~code_challenge ~scope
    ~resource =
  let esc = html_escape in
  let err_block =
    match error_msg with
    | None -> ""
    | Some e ->
        Printf.sprintf {|<div class="err">%s</div>|} (esc e)
  in
  let auth_block =
    if already_signed_in then
      {|<div class="signed-in">✓ Signed in to cocyrus in this browser</div>|}
    else
      {|<label class="lbl" for="passphrase">Cocyrus Access Token / Passphrase</label>
        <input id="passphrase" name="passphrase" type="password" required autocomplete="current-password" placeholder="Enter your cocyrus token" autofocus />|}
  in
  Printf.sprintf
    {|<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8" />
<meta name="viewport" content="width=device-width,initial-scale=1" />
<title>Authorize %s · cocyrus</title>
<style>
  :root { color-scheme: light dark; }
  body { margin: 0; font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif;
         background: #0f1419; color: #e6edf3; min-height: 100vh; display: flex;
         align-items: center; justify-content: center; padding: 20px; box-sizing: border-box; }
  @media (prefers-color-scheme: light) {
    body { background: #f5f7fa; color: #1f2328; }
    .card { background: #fff !important; border-color: #d0d7de !important; }
    .meta { background: #f6f8fa !important; border-color: #e2e8f0 !important; }
    input { background: #fff !important; color: #1f2328 !important; border-color: #d0d7de !important; }
  }
  .card { width: 100%%; max-width: 420px; background: #161b22; border: 1px solid #30363d;
          border-radius: 14px; padding: 24px; box-shadow: 0 12px 32px rgba(0,0,0,0.28); }
  .brand { font-size: 13px; font-weight: 600; color: #4ad092; letter-spacing: 0.02em; margin-bottom: 6px; }
  h1 { margin: 0 0 8px; font-size: 19px; line-height: 1.3; }
  p { margin: 0 0 16px; font-size: 13.5px; opacity: 0.82; line-height: 1.5; }
  .meta { padding: 10px 12px; border-radius: 8px; background: #0d1117; border: 1px solid #21262d;
          font-size: 12.5px; margin-bottom: 16px; line-height: 1.55; }
  .signed-in { font-size: 12.5px; color: #4ad092; margin-bottom: 14px; font-weight: 500; }
  .lbl { display: block; font-size: 12px; font-weight: 600; margin-bottom: 6px; opacity: 0.85; }
  input[type=password] { width: 100%%; box-sizing: border-box; padding: 9px 11px; border-radius: 8px;
                         border: 1px solid #30363d; background: #0d1117; color: #e6edf3;
                         font-size: 14px; margin-bottom: 14px; }
  .err { padding: 8px 10px; border-radius: 8px; background: rgba(248,113,113,0.14);
         border: 1px solid rgba(248,113,113,0.35); color: #fca5a5; font-size: 12.5px; margin-bottom: 14px; }
  .btns { display: flex; gap: 10px; margin-top: 8px; }
  button { flex: 1; padding: 10px 14px; border-radius: 8px; font-size: 13.5px; font-weight: 600;
           cursor: pointer; border: 1px solid transparent; }
  .approve { background: #2c7a5b; color: #fff; }
  .approve:hover { filter: brightness(1.08); }
  .deny { background: transparent; border-color: #30363d; color: inherit; }
</style>
</head>
<body>
  <div class="card">
    <div class="brand">cocyrus MCP</div>
    <h1>Connect %s?</h1>
    <p>This app is requesting permission to search, read, and edit your cocyrus notes and to-dos via MCP. All AI edits appear in your Recent Edits log with one-click revert.</p>
    <div class="meta">
      <div><strong>App:</strong> %s</div>
      <div><strong>Redirect:</strong> %s</div>
    </div>
    %s
    <form method="POST" action="%s/oauth/authorize">
      <input type="hidden" name="csrf" value="%s" />
      <input type="hidden" name="client_id" value="%s" />
      <input type="hidden" name="redirect_uri" value="%s" />
      <input type="hidden" name="state" value="%s" />
      <input type="hidden" name="code_challenge" value="%s" />
      <input type="hidden" name="scope" value="%s" />
      <input type="hidden" name="resource" value="%s" />
      %s
      <div class="btns">
        <button type="submit" name="decision" value="deny" class="deny" formnovalidate>Cancel</button>
        <button type="submit" name="decision" value="approve" class="approve">Approve Access</button>
      </div>
    </form>
  </div>
</body>
</html>|}
    (esc client_name) (esc client_name) (esc client_name) (esc redirect_host)
    err_block (esc base) (esc csrf) (esc client_id) (esc redirect_uri)
    (esc state) (esc code_challenge) (esc scope) (esc resource) auth_block

let issue_csrf (t : t) =
  let now = now_ms () in
  let expired = ref [] in
  Hashtbl.iter
    (fun k exp -> if exp <= now then expired := k :: !expired)
    t.csrf_nonces;
  List.iter (Hashtbl.remove t.csrf_nonces) !expired;
  let tok = random_hex 24 in
  Hashtbl.replace t.csrf_nonces tok (now +. csrf_ttl_ms);
  tok

let consume_csrf (t : t) tok =
  match Hashtbl.find_opt t.csrf_nonces tok with
  | None -> false
  | Some exp ->
      Hashtbl.remove t.csrf_nonces tok;
      exp > now_ms ()

let redirect_with_params (res : Http.res) ~redirect_uri params =
  let sep = if String.contains redirect_uri '?' then "&" else "?" in
  let qs =
    params
    |> List.filter (fun (_, v) -> v <> "")
    |> List.map (fun (k, v) -> url_encode k ^ "=" ^ url_encode v)
    |> String.concat "&"
  in
  let loc = if qs = "" then redirect_uri else redirect_uri ^ sep ^ qs in
  Http.write_head res 302 [ ("Location", loc); ("Cache-Control", "no-store") ];
  ignore (Js.Unsafe.meth_call res "end" [||])

let handle_authorize_get (t : t) ~is_session_authorized (req : Http.req)
    (res : Http.res) =
  let qs = query_params_of_req req in
  let response_type = kv_get qs "response_type" in
  let client_id = kv_get qs "client_id" in
  let redirect_uri = kv_get qs "redirect_uri" in
  let state = kv_get qs "state" in
  let code_challenge = kv_get qs "code_challenge" in
  let method_ = kv_get qs "code_challenge_method" in
  let scope =
    let s = kv_get qs "scope" in
    if s = "" then "mcp:tools mcp:resources" else s
  in
  let resource = kv_get qs "resource" in
  if response_type <> "code" then
    Http.send_text res 400 "text/plain; charset=utf-8"
      "Unsupported response_type (expected code)"
  else if code_challenge = "" || (method_ <> "" && method_ <> "S256") then
    Http.send_text res 400 "text/plain; charset=utf-8"
      "PKCE S256 code_challenge is required"
  else
    match lookup_client_for_authorize t ~client_id ~redirect_uri with
    | Error msg -> Http.send_text res 400 "text/plain; charset=utf-8" msg
    | Ok client_name ->
        let base = public_base_url req in
        let csrf = issue_csrf t in
        let html =
          render_consent_html ~base ~client_name
            ~redirect_host:(host_of_url redirect_uri)
            ~already_signed_in:(is_session_authorized req) ~error_msg:None ~csrf
            ~client_id ~redirect_uri ~state ~code_challenge ~scope ~resource
        in
        Http.send_text ~cache_control:"no-store" res 200
          "text/html; charset=utf-8" html

let handle_authorize_post (t : t) ~is_session_authorized ~auth_tokens
    (req : Http.req) (res : Http.res) =
  Http.read_body req (fun body ->
      let form = parse_kv_encoded body in
      let csrf = kv_get form "csrf" in
      let decision = kv_get form "decision" in
      let client_id = kv_get form "client_id" in
      let redirect_uri = kv_get form "redirect_uri" in
      let state = kv_get form "state" in
      let code_challenge = kv_get form "code_challenge" in
      let scope = kv_get form "scope" in
      let resource = kv_get form "resource" in
      let passphrase = kv_get form "passphrase" in
      if not (consume_csrf t csrf) then
        Http.send_text res 400 "text/plain; charset=utf-8"
          "Authorization session expired — please retry from your AI app."
      else
        match lookup_client_for_authorize t ~client_id ~redirect_uri with
        | Error msg -> Http.send_text res 400 "text/plain; charset=utf-8" msg
        | Ok client_name ->
            if decision <> "approve" then
              redirect_with_params res ~redirect_uri
                [ ("error", "access_denied"); ("state", state) ]
            else
              let valid_pass =
                is_session_authorized req
                || List.exists
                     (fun expected ->
                       expected <> "" && constant_time_equal passphrase expected)
                     auth_tokens
              in
              if not valid_pass then
                let base = public_base_url req in
                let new_csrf = issue_csrf t in
                let html =
                  render_consent_html ~base ~client_name
                    ~redirect_host:(host_of_url redirect_uri)
                    ~already_signed_in:false
                    ~error_msg:(Some "Invalid cocyrus token. Please try again.")
                    ~csrf:new_csrf ~client_id ~redirect_uri ~state
                    ~code_challenge ~scope ~resource
                in
                Http.send_text ~cache_control:"no-store" res 401
                  "text/html; charset=utf-8" html
              else
                let now = now_ms () in
                let code = "mcpcode_" ^ random_hex 24 in
                Hashtbl.replace t.codes code
                  {
                    code;
                    client_id;
                    client_name;
                    redirect_uri;
                    code_challenge;
                    scope;
                    resource;
                    expires_at = now +. auth_code_ttl_ms;
                  };
                log_info
                  (Printf.sprintf "Approved MCP OAuth authorization for %s"
                     client_name);
                redirect_with_params res ~redirect_uri
                  [ ("code", code); ("state", state) ])

(* ---------- Token Exchange & Refresh (POST /oauth/token) ---------- *)

let parse_token_params (req : Http.req) (body : string) :
    (string * string) list =
  let ct = String.lowercase_ascii (Http.header req "content-type") in
  if starts_with ~prefix:"application/json" ct then
    try
      match Yojson.Safe.from_string body with
      | `Assoc fs ->
          List.filter_map
            (function k, `String v -> Some (k, v) | _ -> None)
            fs
      | _ -> []
    with _ -> []
  else parse_kv_encoded body

let handle_token (t : t) (req : Http.req) (res : Http.res) =
  Http.read_body req (fun body ->
      let params = parse_token_params req body in
      let grant_type = kv_get params "grant_type" in
      let now = now_ms () in
      let send_err code desc =
        Http.send_json ~extra_headers:cors_headers res 400
          (`Assoc [ ("error", `String code); ("error_description", `String desc) ])
      in
      match grant_type with
      | "authorization_code" -> (
          let code = kv_get params "code" in
          let client_id = kv_get params "client_id" in
          let redirect_uri = kv_get params "redirect_uri" in
          let code_verifier = kv_get params "code_verifier" in
          match Hashtbl.find_opt t.codes code with
          | None -> send_err "invalid_grant" "Unknown or already-used authorization code"
          | Some ac ->
              Hashtbl.remove t.codes code;
              if ac.expires_at <= now then
                send_err "invalid_grant" "Authorization code expired"
              else if client_id <> "" && ac.client_id <> client_id then
                send_err "invalid_grant" "client_id mismatch"
              else if redirect_uri <> "" && ac.redirect_uri <> redirect_uri then
                send_err "invalid_grant" "redirect_uri mismatch"
              else if
                code_verifier = ""
                || sha256_base64url code_verifier <> ac.code_challenge
              then send_err "invalid_grant" "Invalid PKCE code_verifier"
              else
                let access_token = "mcpat_" ^ random_hex 32 in
                let refresh_token = "mcprt_" ^ random_hex 32 in
                let tok =
                  {
                    token_id = "tok_" ^ random_hex 8;
                    access_token;
                    refresh_token;
                    client_id = ac.client_id;
                    client_name = ac.client_name;
                    scope = ac.scope;
                    resource = ac.resource;
                    created_at = now;
                    expires_at = now +. access_token_ttl_ms;
                    refresh_expires_at = now +. refresh_token_ttl_ms;
                  }
                in
                t.tokens <-
                  take max_tokens
                    (tok
                    :: List.filter
                         (fun x -> x.refresh_expires_at > now)
                         t.tokens);
                persist t;
                log_info
                  (Printf.sprintf "Issued MCP OAuth token for %s" ac.client_name);
                Http.send_json ~extra_headers:cors_headers res 200
                  (`Assoc
                    [
                      ("access_token", `String tok.access_token);
                      ("token_type", `String "Bearer");
                      ( "expires_in",
                        `Int (int_of_float (access_token_ttl_ms /. 1000.0)) );
                      ("refresh_token", `String tok.refresh_token);
                      ("scope", `String tok.scope);
                    ]))
      | "refresh_token" -> (
          let rt = kv_get params "refresh_token" in
          let client_id = kv_get params "client_id" in
          match
            List.find_opt
              (fun tk ->
                tk.refresh_expires_at > now
                && constant_time_equal tk.refresh_token rt
                && (client_id = "" || tk.client_id = client_id))
              t.tokens
          with
          | None -> send_err "invalid_grant" "Invalid or expired refresh_token"
          | Some old ->
              let access_token = "mcpat_" ^ random_hex 32 in
              let refresh_token = "mcprt_" ^ random_hex 32 in
              let updated =
                {
                  old with
                  access_token;
                  refresh_token;
                  expires_at = now +. access_token_ttl_ms;
                  refresh_expires_at = now +. refresh_token_ttl_ms;
                }
              in
              t.tokens <-
                List.map
                  (fun tk -> if tk.token_id = old.token_id then updated else tk)
                  t.tokens;
              persist t;
              Http.send_json ~extra_headers:cors_headers res 200
                (`Assoc
                  [
                    ("access_token", `String updated.access_token);
                    ("token_type", `String "Bearer");
                    ( "expires_in",
                      `Int (int_of_float (access_token_ttl_ms /. 1000.0)) );
                    ("refresh_token", `String updated.refresh_token);
                    ("scope", `String updated.scope);
                  ]))
      | _ -> send_err "unsupported_grant_type" "Supported: authorization_code, refresh_token")

(* ---------- Revocation & UI listing ---------- *)

let handle_revoke (t : t) (req : Http.req) (res : Http.res) =
  Http.read_body req (fun body ->
      let params = parse_token_params req body in
      let tok = kv_get params "token" in
      if tok <> "" then (
        t.tokens <-
          List.filter
            (fun tk ->
              not
                (constant_time_equal tk.access_token tok
                || constant_time_equal tk.refresh_token tok))
            t.tokens;
        persist t);
      Http.send_json ~extra_headers:cors_headers res 200
        (`Assoc [ ("ok", `Bool true) ]))

let list_connected_json (t : t) : Yojson.Safe.t =
  let now = now_ms () in
  let active = List.filter (fun tk -> tk.refresh_expires_at > now) t.tokens in
  `List
    (List.map
       (fun tk ->
         `Assoc
           [
             ("tokenId", `String tk.token_id);
             ("clientId", `String tk.client_id);
             ("clientName", `String tk.client_name);
             ("createdAt", `Float tk.created_at);
             ("expiresAt", `Float tk.expires_at);
           ])
       active)

let revoke_by_id (t : t) (token_id : string) : bool =
  let before = List.length t.tokens in
  t.tokens <- List.filter (fun tk -> tk.token_id <> token_id) t.tokens;
  let removed = List.length t.tokens < before in
  if removed then persist t;
  removed
