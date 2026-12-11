(* test/test_v44.ml — Verification suite for Quartz v4.4.x (current: v4.4.4.4):
   - Real OS CSPRNG C stub (BCryptGenRandom / getrandom / arc4random_buf)
   - Hardened Auth (PBKDF2, HS256 JWT exp/nbf/iss/aud, OAuth2 PKCE, cookies, require_jwt)
   - Native Desktop (OS install-path browser discovery, loopback guard, --bundle asset packer)
   - Real process-supervising Dev_supervisor (spawn, restart -> new PID, stop)
   - Real MirageOS 4 TCP accept loop unikernel + static FROM scratch Docker + macOS dynamic port
   - Centered Scene3d camera, code_block lang, Dom.mobile_head_tags, Server.serve_embedded_asset *)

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

let test_os_csprng () =
  let backend = Unix_adapters.csprng_backend () in
  assert_true ("known OS CSPRNG backend: " ^ backend)
    (List.mem backend [ "win32-bcrypt"; "bsd-arc4random"; "linux-getrandom"; "posix-urandom" ]);
  let seen = Hashtbl.create 512 in
  for _ = 1 to 500 do
    let tok = Crypto_util.random_hex 16 in
    assert_true "random_hex 16 has 32 hex chars" (String.length tok = 32);
    assert_true "zero CSPRNG collisions across 500 back-to-back calls" (not (Hashtbl.mem seen tok));
    Hashtbl.add seen tok ()
  done;
  Printf.printf "  [PASS] Native OS CSPRNG (%s, 500 unique 128-bit tokens)\n%!" backend

let test_auth_module () =
  let hash = Auth.hash_password ~iterations:200 "correct-horse-battery" in
  assert_true "valid password verifies" (Auth.verify_password ~password:"correct-horse-battery" ~stored_hash:hash);
  assert_true "wrong password rejected" (not (Auth.verify_password ~password:"wrong-pass" ~stored_hash:hash));

  let secret = "super-secret-signing-key" in
  let tok =
    Auth.sign_jwt ~secret ~sub:"user_42" ~iss:"quartz.auth" ~aud:"quartz.api"
      ~iat:1700000000 ~nbf:1700000050 ~exp:1700003600
      ~extra:[ ("role", Json.string "admin") ] ()
  in
  (match Auth.verify_jwt ~secret ~now_s:1700000100 ~expected_iss:"quartz.auth" ~expected_aud:"quartz.api" tok with
   | Ok c ->
     assert_true "jwt sub matches" (c.sub = "user_42");
     assert_true "jwt iss matches" (c.iss = Some "quartz.auth");
     assert_true "jwt aud matches" (c.aud = Some "quartz.api");
     assert_true "jwt nbf matches" (c.nbf = Some 1700000050);
     assert_true "jwt exp matches" (c.exp = Some 1700003600);
     assert_true "jwt extra role preserved" (List.assoc_opt "role" c.extra = Some (Json.string "admin"))
   | Error e -> assert_true ("jwt verify failed unexpectedly: " ^ e) false);

  assert_true "nbf future jwt rejected"
    (match Auth.verify_jwt ~secret ~now_s:1700000010 tok with Error _ -> true | Ok _ -> false);
  assert_true "expired jwt rejected"
    (match Auth.verify_jwt ~secret ~now_s:1700009999 tok with Error _ -> true | Ok _ -> false);
  assert_true "iss mismatch rejected"
    (match Auth.verify_jwt ~secret ~now_s:1700000100 ~expected_iss:"other.iss" tok with Error _ -> true | Ok _ -> false);
  assert_true "aud mismatch rejected"
    (match Auth.verify_jwt ~secret ~now_s:1700000100 ~expected_aud:"other.aud" tok with Error _ -> true | Ok _ -> false);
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

  let mw =
    Auth.require_jwt ~secret ~expected_iss:"quartz.auth" ~expected_aud:"quartz.api"
      ~now_fn:(fun () -> 1700000100) ()
  in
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
  Printf.printf "  [PASS] Quartz.Auth (PBKDF2, HS256 JWT exp/nbf/iss/aud, PKCE S256, cookies, require_jwt)\n%!"

let test_desktop_and_bundle () =
  let prof = Desktop.default_profile_dir ~title:"My Quartz App" in
  assert_true "profile dir sanitized" (contains prof "quartz-desktop-my-quartz-app");
  let win_argv =
    Desktop.build_launch_argv ~platform:`Windows
      ~browser_path:"C:\\Program Files (x86)\\Microsoft\\Edge\\Application\\msedge.exe"
      ~url:"http://127.0.0.1:9123/?q_app_token=abc" ~profile_dir:prof ()
  in
  assert_true "windows argv uses direct msedge.exe path" (contains win_argv.(0) "msedge.exe");
  assert_true "windows argv passes --app= and --user-data-dir="
    (Array.exists (fun a -> contains a "--app=") win_argv
     && Array.exists (fun a -> contains a "--user-data-dir=") win_argv);
  (try
     let port = Desktop.pick_ephemeral_port () in
     assert_true "ephemeral port > 1024" (port > 1024);
     assert_true "wait_for_port times out cleanly on closed port" (not (Desktop.wait_for_port ~timeout_s:0.06 port))
   with Unix.Unix_error ((Unix.EPERM | Unix.EACCES), _, _) ->
     Printf.printf "  [SKIP] Loopback ephemeral port probe (socket bind blocked by OS sandbox)\n%!");

  let guard = Desktop.loopback_token_guard ~token:"tok123" () in
  let inner _ = Middleware.ok "secret-ui" in
  let mk ~path ~query ~headers : Middleware.req =
    { meth = "GET"; path; query; headers; body = ""; client_ip = "127.0.0.1" }
  in
  assert_true "desktop guard blocks missing token" (contains (guard inner (mk ~path:"/" ~query:[] ~headers:[])).status "403");
  assert_true "desktop guard allows /healthz" (contains (guard inner (mk ~path:"/healthz" ~query:[] ~headers:[])).status "200");
  let boot = guard inner (mk ~path:"/" ~query:[ ("q_app_token", "tok123") ] ~headers:[]) in
  assert_true "desktop guard accepts query token and sets HttpOnly cookie"
    (contains boot.status "200"
     && List.exists (fun (k, v) -> k = "Set-Cookie" && contains v "quartz_desktop_tok=tok123") boot.headers);
  assert_true "desktop guard accepts session cookie"
    (contains (guard inner (mk ~path:"/api" ~query:[] ~headers:[ ("Cookie", "quartz_desktop_tok=tok123") ])).status "200");

  (* Test desktop --bundle asset packer & in-memory Server.serve_embedded_asset *)
  let base = Filename.concat (Filename.get_temp_dir_name ()) "quartz_v441_bundle_test" in
  rm_rf base;
  let pub = Filename.concat base "public" in
  Deploy.ensure_dir_p (Filename.concat pub "assets");
  let write_f p s =
    let oc = open_out_bin p in
    output_string oc s;
    close_out oc
  in
  write_f (Filename.concat pub "theme.css") "body{color:#fff}";
  write_f (Filename.concat pub "assets/icon.bin") "\x89PNG\r\n\x1a\n";
  let out_ml = Filename.concat base "embedded_assets.ml" in
  let count, bytes = Desktop.bundle_embedded_assets ~src_dir:pub ~out_ml () in
  assert_true "bundled 2 assets" (count = 2);
  assert_true "bundled bytes match" (bytes = 16 + 8);
  let generated = read_file out_ml in
  assert_true "embedded_assets.ml contains /theme.css" (contains generated {|"/theme.css"|});
  assert_true "embedded_assets.ml contains /assets/icon.bin" (contains generated {|"/assets/icon.bin"|});
  let emb_res =
    Server.serve_embedded_asset
      [ ("/theme.css", "body{color:#fff}"); ("/assets/app.js", "console.log(1)") ]
      (mk ~path:"/theme.css" ~query:[] ~headers:[])
  in
  (match emb_res with
   | Some r ->
     assert_true "embedded asset serves 200 text/css" (contains r.status "200" && contains r.content_type "text/css" && r.body = "body{color:#fff}")
   | None -> assert_true "embedded asset must resolve" false);
  rm_rf base;
  Printf.printf "  [PASS] Quartz.Desktop (OS path discovery, loopback guard, --bundle single-exe packer)\n%!"

let test_desktop_mobile_mirage_and_scratch_emitters () =
  let base = Filename.concat (Filename.get_temp_dir_name ()) "quartz_v441_emit_test" in
  rm_rf base;
  let desk_dir = Deploy.emit_desktop ~out_dir:(Filename.concat base "desktop") ~app_name:"DemoApp" () in
  assert_true "windows WebView2 csproj emitted" (Sys.file_exists (Filename.concat desk_dir "windows/QuartzHost.csproj"));
  let win_cs = read_file (Filename.concat desk_dir "windows/QuartzHost.cs") in
  assert_true "windows host uses WebView2" (contains win_cs "Microsoft.Web.WebView2.WinForms");
  let mac_sw = read_file (Filename.concat desk_dir "macos/QuartzHost.swift") in
  assert_true "macos Swift host uses dynamic pickFreePort + waitForHealth"
    (contains mac_sw "pickFreePort()" && contains mac_sw "waitForHealth");
  assert_true "tauri sidecar config emitted" (Sys.file_exists (Filename.concat desk_dir "tauri/tauri.conf.json"));

  let mob_dir = Deploy.emit_mobile ~out_dir:(Filename.concat base "mobile") ~app_name:"DemoApp" () in
  assert_true "mobile manifest emitted" (Sys.file_exists (Filename.concat mob_dir "manifest.webmanifest"));
  assert_true "mobile sw.js emitted" (Sys.file_exists (Filename.concat mob_dir "sw.js"));
  assert_true "mobile safe-area css emitted" (Sys.file_exists (Filename.concat mob_dir "mobile-safe-area.css"));
  assert_true "capacitor config has appName" (contains (read_file (Filename.concat mob_dir "capacitor.config.json")) "DemoApp");
  assert_true "mobile bridge.js emitted" (Sys.file_exists (Filename.concat mob_dir "bridge.js"));

  let dock_dir = Deploy.emit_docker_and_fly ~out_dir:(Filename.concat base "docker") ~app_name:"demo" () in
  let df = read_file (Filename.concat dock_dir "Dockerfile") in
  assert_true "Dockerfile statically links via OCAMLPARAM ccopt=-static + FROM scratch + ldd check"
    (contains df {|OCAMLPARAM="_,ccopt=-static"|} && contains df "FROM scratch" && contains df "ldd");

  let mir_dir = Deploy.emit_mirage ~out_dir:(Filename.concat base "mirage") () in
  let uni = read_file (Filename.concat mir_dir "unikernel.ml") in
  assert_true "Mirage unikernel has real TCP listen + read_loop + handle_raw_http + preload_kv"
    (contains uni "Stack.TCP.listen"
     && contains uni "Stack.TCP.read"
     && contains uni "App_mirage.handle_raw_http"
     && contains uni "preload_kv"
     && contains uni "Stack.TCP.write");
  rm_rf base;
  Printf.printf "  [PASS] Deploy emitters (static FROM scratch, real MirageOS TCP unikernel, Desktop, Mobile)\n%!"

let test_hmr_supervisor_and_core_fixes () =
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

  (* Real process supervisor lifecycle test on POSIX *)
  if not Sys.win32 then (
    let ch = Vite.Dev_supervisor.spawn ~argv:[| "/bin/sleep"; "5" |] in
    let pid1 = Option.get ch.pid in
    assert_true "supervisor spawned child pid > 0" (pid1 > 0);
    let pid2 = Vite.Dev_supervisor.restart ch in
    assert_true "supervisor restart produces new pid" (pid2 > 0 && pid2 <> pid1);
    Vite.Dev_supervisor.stop ch;
    assert_true "supervisor stop clears pid" (ch.pid = None)
  );

  let cam = Scene3d.perspective_camera () in
  let _, y, _ = cam.pos in
  assert_true "Scene3d default camera centered vertically (y = 0.0)" (y = 0.0);

  let cb_html = Dom.render_to_string (Components.code_block ~lang:"bash" "echo hi") in
  assert_true "code_block shows actual lang badge BASH" (contains cb_html "BASH");
  assert_true "code_block drops hardcoded OCaml Native" (not (contains cb_html "OCaml Native"));

  let mob_head = Dom.mobile_head_tags () in
  assert_true "mobile_head_tags includes viewport-fit=cover" (contains mob_head "viewport-fit=cover");
  assert_true "Version.current is 4.4.4.4" (Version.current = "4.4.4.4");

  (* Persistent File_storage append_log / read_log across WAL reopen *)
  let wal_file = Filename.concat (Filename.get_temp_dir_name ()) "quartz_v443_wal_log.wal" in
  if Sys.file_exists wal_file then Unix.unlink wal_file;
  let fs1 = Unix_adapters.File_storage.open_wal ~wal_path:wal_file in
  let (module S1) = Unix_adapters.File_storage.as_storage fs1 in
  S1.append_log ~topic:"audit" "boot";
  S1.append_log ~topic:"audit" "deploy";
  assert_true "File_storage read_log returns appended entries" (S1.read_log ~topic:"audit" = [ "boot"; "deploy" ]);
  let fs2 = Unix_adapters.File_storage.open_wal ~wal_path:wal_file in
  let (module S2) = Unix_adapters.File_storage.as_storage fs2 in
  assert_true "File_storage replays log entries from disk" (S2.read_log ~topic:"audit" = [ "boot"; "deploy" ]);
  if Sys.file_exists wal_file then Unix.unlink wal_file;

  (* Security: bind address resolution & static path traversal hardening *)
  assert_true "resolve_bind_addr loopback"
    (Server.resolve_bind_addr "127.0.0.1" = Unix.inet_addr_loopback
     && Server.resolve_bind_addr "localhost" = Unix.inet_addr_loopback);
  assert_true "resolve_bind_addr any"
    (Server.resolve_bind_addr "0.0.0.0" = Unix.inet_addr_any);
  let sec_dir = Filename.concat (Filename.get_temp_dir_name ()) "quartz_v442_sec_test" in
  rm_rf sec_dir;
  let pub_dir = Filename.concat sec_dir "public" in
  Deploy.ensure_dir_p pub_dir;
  let wf p s = let oc = open_out_bin p in output_string oc s; close_out oc in
  wf (Filename.concat sec_dir "secret.txt") "TOP_SECRET";
  wf (Filename.concat pub_dir "ok.css") "body{margin:0}";
  let mk_get path : Middleware.req =
    { meth = "GET"; path; query = []; headers = []; body = ""; client_ip = "127.0.0.1" }
  in
  assert_true "serve_public_file serves valid asset"
    (match Server.serve_public_file ~public_dir:pub_dir (mk_get "/ok.css") with
     | Some r -> r.body = "body{margin:0}" | None -> false);
  List.iter
    (fun bad ->
      assert_true ("serve_public_file blocks traversal: " ^ bad)
        (Server.serve_public_file ~public_dir:pub_dir (mk_get bad) = None))
    [ "/../secret.txt"; "/%2e%2e/secret.txt"; "/..\\secret.txt"; "/%5c..%5csecret.txt";
      "/ok.css%00.png"; "/C:/Windows/win.ini"; "/./ok.css" ];
  assert_true "serve_public_file rejects POST on static file"
    (Server.serve_public_file ~public_dir:pub_dir { (mk_get "/ok.css") with meth = "POST" } = None);
  rm_rf sec_dir;
  Printf.printf "  [PASS] Dev_supervisor, HMR diff, path traversal & loopback bind security, Version\n%!"

let () =
  Printf.printf "Running Quartz %s verification tests...\n%!" Version.tag;
  test_os_csprng ();
  test_auth_module ();
  test_desktop_and_bundle ();
  test_desktop_mobile_mirage_and_scratch_emitters ();
  test_hmr_supervisor_and_core_fixes ();
  Printf.printf "All Quartz %s tests passed.\n%!" Version.tag
