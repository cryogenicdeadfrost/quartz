(* test/test_v44.ml — Verification suite for Quartz v4.4.0:
   - Pure-OCaml Auth (PBKDF2 passwords, HS256 JWT, OAuth2 PKCE, require_jwt middleware)
   - Cross-device Desktop launcher & loopback token guard (`Quartz.Desktop`)
   - Desktop (Windows WebView2 / macOS WKWebView / Tauri) & Mobile (PWA / Capacitor) emitters
   - Multi-stage FROM scratch Docker emitter
   - Upgraded HMR mtime diffing (code vs static asset vs deletion)
   - Centered Scene3d default camera, Components.code_block lang tag, Dom.mobile_head_tags *)

open Quartz

let assert_true msg cond =
  if not cond then (
    Printf.eprintf "ASSERTION FAILED: %s\n%!" msg;
    exit 1)

let contains s sub =
  let ls = String.length s and lsub = String.length sub in
  let rec go i =
    if i + lsub > ls then false
    else if String.sub s i lsub = sub then true
    else go (i + 1)
  in
  go 0

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun e -> rm_rf (Filename.concat path e)) (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let test_auth_module () =
  let hash = Auth.hash_password ~iterations:200 "correct-horse-battery" in
  assert_true "valid password verifies" (Auth.verify_password ~password:"correct-horse-battery" ~stored_hash:hash);
  assert_true "wrong password rejected" (not (Auth.verify_password ~password:"wrong-pass" ~stored_hash:hash));

  let secret = "super-secret-signing-key" in
  let tok =
    Auth.sign_jwt ~secret ~sub:"user_42" ~iat:1700000000 ~exp:1700003600
      ~extra:[ ("role", Json.string "admin") ] ()
  in
  (match Auth.verify_jwt ~secret ~now_s:1700000100 tok with
   | Ok c ->
     assert_true "jwt sub matches" (c.sub = "user_42");
     assert_true "jwt exp matches" (c.exp = Some 1700003600);
     assert_true "jwt extra role preserved" (List.assoc_opt "role" c.extra = Some (Json.string "admin"))
   | Error e -> assert_true ("jwt verify failed unexpectedly: " ^ e) false);

  assert_true "expired jwt rejected"
    (match Auth.verify_jwt ~secret ~now_s:1700009999 tok with Error _ -> true | Ok _ -> false);
  assert_true "wrong secret rejected"
    (match Auth.verify_jwt ~secret:"other-key" tok with Error _ -> true | Ok _ -> false);
  assert_true "tampered jwt rejected"
    (match Auth.verify_jwt ~secret (tok ^ "x") with Error _ -> true | Ok _ -> false);

  let pkce = Auth.pkce_pair () in
  assert_true "pkce S256 method" (pkce.challenge_method = "S256");
  assert_true "pkce verifier non-empty" (String.length pkce.verifier >= 32);
  assert_true "pkce challenge != verifier" (pkce.challenge <> pkce.verifier);
  let url =
    Auth.oauth2_authorize_url
      ~authorize_endpoint:"https://auth.example.com/authorize"
      ~client_id:"cid-1"
      ~redirect_uri:"https://app.example.com/cb"
      ~scopes:[ "openid"; "profile" ]
      ~state:"st-99"
      ~pkce ()
  in
  assert_true "oauth2 url includes code_challenge" (contains url ("code_challenge=" ^ pkce.challenge));

  let mw = Auth.require_jwt ~secret ~now_fn:(fun () -> 1700000100) () in
  let ok_handler (req : Middleware.req) =
    let sub = Option.value ~default:"" (Middleware.header_opt "x-quartz-sub" req) in
    Middleware.ok sub
  in
  let mk_req headers : Middleware.req =
    { meth = "GET"; path = "/private"; query = []; headers; body = ""; client_ip = "127.0.0.1" }
  in
  let r_unauth = mw ok_handler (mk_req []) in
  assert_true "require_jwt rejects missing token with 401" (contains r_unauth.status "401");
  let r_bearer = mw ok_handler (mk_req [ ("Authorization", "Bearer " ^ tok) ]) in
  assert_true "require_jwt accepts Bearer token" (contains r_bearer.status "200" && r_bearer.body = "user_42");
  let r_cookie = mw ok_handler (mk_req [ ("Cookie", "quartz_jwt=" ^ tok) ]) in
  assert_true "require_jwt accepts Cookie token" (contains r_cookie.status "200" && r_cookie.body = "user_42");
  let login_res = Auth.set_auth_cookie ~max_age:3600 ~token:tok (Middleware.ok "ok") in
  assert_true "set_auth_cookie emits HttpOnly JWT cookie"
    (List.exists (fun (k, v) -> k = "Set-Cookie" && contains v "quartz_jwt=" && contains v "HttpOnly") login_res.headers);
  let logout_res = Auth.clear_auth_cookie (Middleware.ok "bye") in
  assert_true "clear_auth_cookie expires cookie"
    (List.exists (fun (k, v) -> k = "Set-Cookie" && contains v "Max-Age=0") logout_res.headers);
  Printf.printf "  [PASS] Quartz.Auth (PBKDF2, HS256 JWT, PKCE S256, auth cookies, require_jwt)\n%!"

let test_desktop_runtime () =
  let prof = Desktop.default_profile_dir ~title:"My Quartz App" in
  assert_true "profile dir sanitized" (contains prof "quartz-desktop-my-quartz-app");
  let win_cmd =
    Desktop.build_launch_command ~platform:`Windows ~url:"http://127.0.0.1:9123/?q_app_token=abc"
      ~profile_dir:prof ()
  in
  let mac_cmd =
    Desktop.build_launch_command ~platform:`Macos ~url:"http://127.0.0.1:9123/?q_app_token=abc"
      ~profile_dir:prof ()
  in
  let lin_cmd =
    Desktop.build_launch_command ~platform:`Linux ~url:"http://127.0.0.1:9123/?q_app_token=abc"
      ~profile_dir:prof ()
  in
  assert_true "windows launch uses isolated user-data-dir + fallback"
    (contains win_cmd "msedge --app=" && contains win_cmd "--user-data-dir=" && contains win_cmd "chrome --app=");
  assert_true "macos launch checks Edge/Chrome app mode + fallback"
    (contains mac_cmd "Microsoft Edge" && contains mac_cmd "open -n");
  assert_true "linux launch checks chromium/chrome/xdg-open"
    (contains lin_cmd "chromium --app=" && contains lin_cmd "--user-data-dir=" && contains lin_cmd "xdg-open");
  let port = Desktop.pick_ephemeral_port () in
  assert_true "ephemeral port > 1024" (port > 1024);
  assert_true "wait_for_port times out cleanly on closed port" (not (Desktop.wait_for_port ~timeout_s:0.06 port));

  let guard = Desktop.loopback_token_guard ~token:"tok123" () in
  let inner _ = Middleware.ok "secret-ui" in
  let mk ~path ~query ~headers : Middleware.req =
    { meth = "GET"; path; query; headers; body = ""; client_ip = "127.0.0.1" }
  in
  let denied = guard inner (mk ~path:"/" ~query:[] ~headers:[]) in
  assert_true "desktop guard blocks missing token" (contains denied.status "403");
  let health = guard inner (mk ~path:"/healthz" ~query:[] ~headers:[]) in
  assert_true "desktop guard allows /healthz" (contains health.status "200");
  let boot = guard inner (mk ~path:"/" ~query:[ ("q_app_token", "tok123") ] ~headers:[]) in
  assert_true "desktop guard accepts query token and sets HttpOnly cookie"
    (contains boot.status "200"
     && List.exists (fun (k, v) -> k = "Set-Cookie" && contains v "quartz_desktop_tok=tok123") boot.headers);
  let cookie_ok = guard inner (mk ~path:"/api" ~query:[] ~headers:[ ("Cookie", "quartz_desktop_tok=tok123") ]) in
  assert_true "desktop guard accepts session cookie" (contains cookie_ok.status "200");
  Printf.printf "  [PASS] Quartz.Desktop (cross-platform launcher, ephemeral port, loopback token guard)\n%!"

let test_desktop_mobile_and_scratch_emitters () =
  let base = Filename.concat (Filename.get_temp_dir_name ()) "quartz_v44_emit_test" in
  rm_rf base;
  let desk_dir = Deploy.emit_desktop ~out_dir:(Filename.concat base "desktop") ~app_name:"DemoApp" () in
  assert_true "windows WebView2 csproj emitted" (Sys.file_exists (Filename.concat desk_dir "windows/QuartzHost.csproj"));
  let win_cs = read_file (Filename.concat desk_dir "windows/QuartzHost.cs") in
  assert_true "windows host uses WebView2" (contains win_cs "Microsoft.Web.WebView2.WinForms");
  assert_true "macos swift WKWebView emitted" (Sys.file_exists (Filename.concat desk_dir "macos/QuartzHost.swift"));
  assert_true "tauri sidecar config emitted" (Sys.file_exists (Filename.concat desk_dir "tauri/tauri.conf.json"));

  let mob_dir = Deploy.emit_mobile ~out_dir:(Filename.concat base "mobile") ~app_name:"DemoApp" () in
  assert_true "mobile manifest emitted" (Sys.file_exists (Filename.concat mob_dir "manifest.webmanifest"));
  assert_true "mobile sw.js emitted" (Sys.file_exists (Filename.concat mob_dir "sw.js"));
  assert_true "mobile safe-area css emitted" (Sys.file_exists (Filename.concat mob_dir "mobile-safe-area.css"));
  let cap = read_file (Filename.concat mob_dir "capacitor.config.json") in
  assert_true "capacitor config has appName" (contains cap "DemoApp");
  assert_true "mobile bridge.js emitted" (Sys.file_exists (Filename.concat mob_dir "bridge.js"));

  let dock_dir = Deploy.emit_docker_and_fly ~out_dir:(Filename.concat base "docker") ~app_name:"demo" () in
  let df = read_file (Filename.concat dock_dir "Dockerfile") in
  assert_true "Dockerfile uses FROM scratch static build" (contains df "FROM scratch" && contains df "strip _build/default/bin/main.exe");
  rm_rf base;
  Printf.printf "  [PASS] Deploy emitters (Desktop WebView2/WKWebView/Tauri, Mobile PWA/Capacitor, FROM scratch Docker)\n%!"

let test_hmr_diff_and_v44_fixes () =
  let prev = Hashtbl.create 4 in
  Hashtbl.replace prev "lib/a.ml" 100.0;
  Hashtbl.replace prev "public/theme.css" 100.0;
  let cur_same = Hashtbl.copy prev in
  assert_true "hmr unchanged" (Vite.diff_mtimes ~prev ~cur:cur_same = Vite.Unchanged);
  let cur_css = Hashtbl.copy prev in
  Hashtbl.replace cur_css "public/theme.css" 105.0;
  assert_true "hmr css edit -> Assets_only" (Vite.diff_mtimes ~prev ~cur:cur_css = Vite.Assets_only);
  let cur_ml = Hashtbl.copy prev in
  Hashtbl.replace cur_ml "lib/a.ml" 108.0;
  assert_true "hmr ml edit -> Code_changed" (Vite.diff_mtimes ~prev ~cur:cur_ml = Vite.Code_changed);
  let cur_del = Hashtbl.copy prev in
  Hashtbl.remove cur_del "public/theme.css";
  assert_true "hmr asset delete -> Assets_only" (Vite.diff_mtimes ~prev ~cur:cur_del = Vite.Assets_only);

  let cam = Scene3d.perspective_camera () in
  let _, y, _ = cam.pos in
  assert_true "Scene3d default camera centered vertically (y = 0.0)" (y = 0.0);

  let cb_html = Dom.render_to_string (Components.code_block ~lang:"bash" "echo hi") in
  assert_true "code_block shows actual lang badge BASH" (contains cb_html "BASH");
  assert_true "code_block drops hardcoded OCaml Native" (not (contains cb_html "OCaml Native"));

  let mob_head = Dom.mobile_head_tags () in
  assert_true "mobile_head_tags includes viewport-fit=cover" (contains mob_head "viewport-fit=cover");
  assert_true "mobile_head_tags includes manifest" (contains mob_head "manifest.webmanifest");
  Printf.printf "  [PASS] HMR diffing, centered Scene3d camera, code_block lang, Dom.mobile_head_tags\n%!"

let () =
  Printf.printf "Running Quartz v4.4.0 verification tests...\n%!";
  test_auth_module ();
  test_desktop_runtime ();
  test_desktop_mobile_and_scratch_emitters ();
  test_hmr_diff_and_v44_fixes ();
  Printf.printf "All Quartz v4.4.0 tests passed.\n%!"
