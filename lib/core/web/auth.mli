(** Pure-OCaml authentication primitives ([Quartz.Auth]).
    Zero Unix dependencies -- works identically on native servers, Edge workers,
    desktop WebView hosts, and MirageOS unikernels. *)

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

val hash_password : ?iterations:int -> string -> string
(** PBKDF2-HMAC-SHA256 salted password hash (defaults to 100,000 iterations). *)

val verify_password : password:string -> stored_hash:string -> bool
(** Constant-time password verification against a stored PBKDF2 hash. *)

val sign_jwt :
  secret:string ->
  sub:string ->
  ?iss:string ->
  ?aud:string ->
  ?iat:int ->
  ?nbf:int ->
  ?exp:int ->
  ?extra:(string * Json.t) list ->
  unit ->
  string
(** Sign an RFC 7519 HS256 JWT. *)

val verify_jwt :
  secret:string ->
  ?now_s:int ->
  ?expected_iss:string ->
  ?expected_aud:string ->
  string ->
  (jwt_claims, string) result
(** Verify an HS256 JWT signature, algorithm header, [exp]/[nbf] window,
    and optional [iss]/[aud] claims. *)

val pkce_pair : unit -> pkce_pair
(** Generate an RFC 7636 S256 PKCE verifier and challenge pair. *)

val oauth2_authorize_url :
  authorize_endpoint:string ->
  client_id:string ->
  redirect_uri:string ->
  scopes:string list ->
  state:string ->
  pkce:pkce_pair ->
  unit ->
  string
(** Build a standard OAuth2 Authorization Code + PKCE URL. *)

val extract_token_from_req : ?cookie_name:string -> Middleware.req -> string option
(** Extract a JWT from [Authorization: Bearer ...] or the configured cookie. *)

val set_auth_cookie :
  ?cookie_name:string ->
  ?max_age:int ->
  ?secure:bool ->
  ?same_site:Cookie.same_site ->
  token:string ->
  Middleware.res ->
  Middleware.res
(** Attach an [HttpOnly] JWT cookie to an HTTP response. *)

val clear_auth_cookie :
  ?cookie_name:string ->
  ?secure:bool ->
  Middleware.res ->
  Middleware.res
(** Expire the JWT cookie on logout ([Max-Age=0]). *)

val require_jwt :
  secret:string ->
  ?cookie_name:string ->
  ?expected_iss:string ->
  ?expected_aud:string ->
  ?now_fn:(unit -> int) ->
  unit ->
  Middleware.t
(** Middleware enforcing valid HS256 JWT authentication and injecting [x-quartz-sub]. *)
