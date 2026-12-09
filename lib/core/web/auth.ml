(* Pure-OCaml Authentication Primitives for Quartz (`Quartz.Auth`).
   Zero Unix dependency -- works identically on native servers, Edge workers,
   Desktop WebView hosts, and MirageOS unikernels.
   Provides:
   - PBKDF2-HMAC-SHA256 password hashing & constant-time verification
   - RFC 7519 HS256 JWT signing, verification, and strict exp/nbf/iss/aud checks
   - RFC 7636 OAuth2 PKCE (S256) verifier/challenge & authorize URL builder
   - HttpOnly JWT cookie helpers & drop-in `require_jwt` middleware *)

type jwt_claims = {
  sub : string;
  iss : string option;
  aud : string option;
  iat : int option;
  nbf : int option;
  exp : int option;
  extra : (string * Json.t) list;
}

type pkce_pair = {
  verifier : string;
  challenge : string;
  challenge_method : string;
}

let hash_password = Crypto_util.hash_password
let verify_password = Crypto_util.verify_password

let sign_jwt
    ~(secret : string)
    ~(sub : string)
    ?iss
    ?aud
    ?iat
    ?nbf
    ?exp
    ?(extra = [])
    () : string =
  let header_json =
    Json.to_string
      (Json.obj [ ("alg", Json.string "HS256"); ("typ", Json.string "JWT") ])
  in
  let fields = ref (("sub", Json.string sub) :: extra) in
  (match iss with Some v -> fields := ("iss", Json.string v) :: !fields | None -> ());
  (match aud with Some v -> fields := ("aud", Json.string v) :: !fields | None -> ());
  (match iat with Some v -> fields := ("iat", Json.int v) :: !fields | None -> ());
  (match nbf with Some v -> fields := ("nbf", Json.int v) :: !fields | None -> ());
  (match exp with Some v -> fields := ("exp", Json.int v) :: !fields | None -> ());
  let payload_json = Json.to_string (Json.obj (List.rev !fields)) in
  let h_b64 = Crypto_util.base64url_encode header_json in
  let p_b64 = Crypto_util.base64url_encode payload_json in
  let signing_input = h_b64 ^ "." ^ p_b64 in
  let sig_bytes = Crypto_util.hmac_sha256_bytes ~secret signing_input in
  let s_b64 = Crypto_util.base64url_encode sig_bytes in
  signing_input ^ "." ^ s_b64

let int_of_json_opt = function
  | Json.Int i -> Some i
  | Json.Float f -> Some (int_of_float f)
  | _ -> None

let string_of_json_opt = function
  | Json.String s -> Some s
  | _ -> None

let verify_jwt
    ~(secret : string)
    ?now_s
    ?expected_iss
    ?expected_aud
    (token : string) : (jwt_claims, string) result =
  match String.split_on_char '.' token with
  | [ h_b64; p_b64; s_b64 ] ->
    let signing_input = h_b64 ^ "." ^ p_b64 in
    let expected_sig =
      Crypto_util.base64url_encode (Crypto_util.hmac_sha256_bytes ~secret signing_input)
    in
    if not (Crypto_util.equal_const_time expected_sig s_b64) then
      Error "Invalid JWT signature"
    else (
      match Crypto_util.base64url_decode h_b64, Crypto_util.base64url_decode p_b64 with
      | Some h_str, Some p_str ->
        (match Json.parse h_str, Json.parse p_str with
         | Ok (Json.Object h_kvs), Ok (Json.Object p_kvs) ->
           let alg_ok =
             match List.assoc_opt "alg" h_kvs with
             | Some (Json.String "HS256") -> true
             | _ -> false
           in
           if not alg_ok then Error "Unsupported JWT algorithm"
           else (
             let sub =
               match List.assoc_opt "sub" p_kvs with
               | Some (Json.String s) -> s
               | _ -> ""
             in
             let iss = Option.bind (List.assoc_opt "iss" p_kvs) string_of_json_opt in
             let aud = Option.bind (List.assoc_opt "aud" p_kvs) string_of_json_opt in
             let iat = Option.bind (List.assoc_opt "iat" p_kvs) int_of_json_opt in
             let nbf = Option.bind (List.assoc_opt "nbf" p_kvs) int_of_json_opt in
             let exp = Option.bind (List.assoc_opt "exp" p_kvs) int_of_json_opt in
             let expired =
               match now_s, exp with
               | Some now, Some e -> now >= e
               | _ -> false
             in
             let not_yet_valid =
               match now_s, nbf with
               | Some now, Some nb -> now < nb
               | _ -> false
             in
             let iss_mismatch =
               match expected_iss with
               | Some want -> iss <> Some want
               | None -> false
             in
             let aud_mismatch =
               match expected_aud with
               | Some want -> aud <> Some want
               | None -> false
             in
             if expired then Error "JWT token expired"
             else if not_yet_valid then Error "JWT token not yet valid (nbf)"
             else if iss_mismatch then Error "JWT issuer mismatch (iss)"
             else if aud_mismatch then Error "JWT audience mismatch (aud)"
             else if sub = "" then Error "JWT missing subject claim"
             else
               let reserved = [ "sub"; "iss"; "aud"; "iat"; "nbf"; "exp" ] in
               let extra = List.filter (fun (k, _) -> not (List.mem k reserved)) p_kvs in
               Ok { sub; iss; aud; iat; nbf; exp; extra })
         | _ -> Error "Malformed JWT JSON payload")
      | _ -> Error "Malformed JWT base64url encoding")
  | _ -> Error "Malformed JWT structure"

let pkce_pair () : pkce_pair =
  let verifier = Crypto_util.base64url_encode (Crypto_util.random_bytes 32) in
  let challenge = Crypto_util.base64url_encode (Crypto_util.sha256_bytes verifier) in
  { verifier; challenge; challenge_method = "S256" }

let oauth2_authorize_url
    ~(authorize_endpoint : string)
    ~(client_id : string)
    ~(redirect_uri : string)
    ~(scopes : string list)
    ~(state : string)
    ~(pkce : pkce_pair)
    () : string =
  let qs =
    Es_std.Search_params.to_string
      [
        ("response_type", "code");
        ("client_id", client_id);
        ("redirect_uri", redirect_uri);
        ("scope", String.concat " " scopes);
        ("state", state);
        ("code_challenge", pkce.challenge);
        ("code_challenge_method", pkce.challenge_method);
      ]
  in
  if String.contains authorize_endpoint '?' then authorize_endpoint ^ "&" ^ qs
  else authorize_endpoint ^ "?" ^ qs

let extract_token_from_req ?(cookie_name = "quartz_jwt") (req : Middleware.req) : string option =
  match Middleware.header_opt "authorization" req with
  | Some v when String.length v > 7 && String.lowercase_ascii (String.sub v 0 7) = "bearer " ->
    Some (String.trim (String.sub v 7 (String.length v - 7)))
  | _ ->
    (match Middleware.header_opt "cookie" req with
     | Some raw -> Cookie.get cookie_name raw
     | None -> None)

let set_auth_cookie
    ?(cookie_name = "quartz_jwt")
    ?(max_age = 86400)
    ?(secure = true)
    ?(same_site = Cookie.Lax)
    ~(token : string)
    (res : Middleware.res) : Middleware.res =
  let opts =
    {
      Cookie.default_opts with
      max_age = Some max_age;
      http_only = true;
      secure;
      same_site;
    }
  in
  let header_val = Cookie.format_set_cookie ~opts ~name:cookie_name ~value:token () in
  Middleware.add_header "Set-Cookie" header_val res

let clear_auth_cookie
    ?(cookie_name = "quartz_jwt")
    ?(secure = true)
    (res : Middleware.res) : Middleware.res =
  let opts =
    {
      Cookie.default_opts with
      max_age = Some 0;
      http_only = true;
      secure;
      same_site = Cookie.Lax;
    }
  in
  let header_val = Cookie.format_set_cookie ~opts ~name:cookie_name ~value:"" () in
  Middleware.add_header "Set-Cookie" header_val res

let require_jwt
    ~(secret : string)
    ?(cookie_name = "quartz_jwt")
    ?expected_iss
    ?expected_aud
    ?now_fn
    () : Middleware.t =
  fun next req ->
    match extract_token_from_req ~cookie_name req with
    | None -> Middleware.unauthorized "Missing bearer token or session cookie"
    | Some tok ->
      let now_s = Option.map (fun f -> f ()) now_fn in
      match verify_jwt ~secret ?now_s ?expected_iss ?expected_aud tok with
      | Error msg -> Middleware.unauthorized msg
      | Ok claims ->
        let req' = { req with headers = ("x-quartz-sub", claims.sub) :: req.headers } in
        next req'
