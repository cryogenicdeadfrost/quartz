(* Native Cross-Platform Desktop Launcher (`Quartz.Desktop`).
   Tauri-style local loopback model with zero Electron/Chromium bloat:
   - Binds to 127.0.0.1 on an ephemeral or explicit port
   - Polls TCP loopback readiness before spawning the OS window (no blind sleep)
   - Protects local endpoints with a per-launch cryptographic session token
   - Launches an isolated app profile (--user-data-dir) so closing the window
     exits the local OCaml server cleanly *)

open Quartz_core

type platform = [ `Windows | `Macos | `Linux ]

let detect_platform () : platform =
  if Sys.win32 || Sys.os_type = "Win32" || Sys.os_type = "Cygwin" then `Windows
  else if Sys.file_exists "/System/Library/CoreServices/SystemVersion.plist" then `Macos
  else `Linux

let pick_ephemeral_port () : int =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close sock with _ -> ())
    (fun () ->
      Unix.setsockopt sock Unix.SO_REUSEADDR true;
      Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname sock with
      | Unix.ADDR_INET (_, port) -> port
      | _ -> 8080)

let wait_for_port ?(timeout_s = 3.0) (port : int) : bool =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let addr = Unix.ADDR_INET (Unix.inet_addr_loopback, port) in
  let rec probe () =
    let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    let ok =
      try
        Unix.connect sock addr;
        true
      with _ -> false
    in
    (try Unix.close sock with _ -> ());
    if ok then true
    else if Unix.gettimeofday () >= deadline then false
    else (
      Unix.sleepf 0.025;
      probe ())
  in
  probe ()

let sanitize_slug s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') then
        Buffer.add_char b (Char.lowercase_ascii c)
      else Buffer.add_char b '-')
    s;
  let res = Buffer.contents b in
  if res = "" then "quartz-app" else res

let default_profile_dir ~(title : string) : string =
  Filename.concat (Filename.get_temp_dir_name ()) ("quartz-desktop-" ^ sanitize_slug title)

let shell_quote s =
  "'" ^ String.concat "'\\''" (String.split_on_char '\'' s) ^ "'"

let build_launch_command
    ~(platform : platform)
    ~(url : string)
    ?(width = 1200)
    ?(height = 800)
    ?(profile_dir = "")
    () : string =
  let prof_arg_win =
    if profile_dir = "" then ""
    else Printf.sprintf " --user-data-dir=\"%s\"" profile_dir
  in
  let prof_arg_posix =
    if profile_dir = "" then ""
    else " --user-data-dir=" ^ shell_quote profile_dir
  in
  match platform with
  | `Windows ->
    Printf.sprintf
      "msedge --app=\"%s\" --window-size=%d,%d --no-first-run --disable-extensions%s || chrome --app=\"%s\" --window-size=%d,%d --no-first-run%s || start \"\" \"%s\""
      url width height prof_arg_win url width height prof_arg_win url
  | `Macos ->
    let chrome_bin = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" in
    let edge_bin = "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge" in
    Printf.sprintf
      "if [ -x %s ]; then %s --app=%s --window-size=%d,%d --no-first-run%s; elif [ -x %s ]; then %s --app=%s --window-size=%d,%d --no-first-run%s; else open -n %s; fi"
      (shell_quote edge_bin) (shell_quote edge_bin) (shell_quote url) width height prof_arg_posix
      (shell_quote chrome_bin) (shell_quote chrome_bin) (shell_quote url) width height prof_arg_posix
      (shell_quote url)
  | `Linux ->
    Printf.sprintf
      "if command -v chromium >/dev/null 2>&1; then chromium --app=%s --window-size=%d,%d --no-first-run%s; elif command -v google-chrome >/dev/null 2>&1; then google-chrome --app=%s --window-size=%d,%d --no-first-run%s; else xdg-open %s; fi"
      (shell_quote url) width height prof_arg_posix
      (shell_quote url) width height prof_arg_posix
      (shell_quote url)

let loopback_token_guard ~(token : string) () : Middleware.t =
  let cookie_name = "quartz_desktop_tok" in
  fun next req ->
    if req.path = "/healthz" || req.path = "/readyz" then next req
    else
      let cookie_ok =
        match Middleware.header_opt "cookie" req with
        | Some raw ->
          (match Cookie.get cookie_name raw with
           | Some v -> Crypto_util.equal_const_time v token
           | None -> false)
        | None -> false
      in
      let query_ok =
        match List.assoc_opt "q_app_token" req.query with
        | Some v -> Crypto_util.equal_const_time v token
        | None -> false
      in
      if cookie_ok then next req
      else if query_ok then
        let res = next req in
        let set_c =
          Printf.sprintf "%s=%s; Path=/; HttpOnly; SameSite=Strict" cookie_name token
        in
        { res with headers = ("Set-Cookie", set_c) :: res.headers }
      else Middleware.forbidden "Desktop loopback token required"

let run
    ?(title = "Quartz Desktop")
    ?(width = 1200)
    ?(height = 800)
    ?(port = 0)
    ?(public_dir = "public")
    ?routes
    ?(open_window = true)
    ?(exit_on_close = true)
    (app : unit -> Dom.node) : unit =
  let actual_port = if port <= 0 then pick_ephemeral_port () else port in
  let token = Crypto_util.random_hex 24 in
  let profile_dir = default_profile_dir ~title in
  Deploy.ensure_dir_p profile_dir;
  let launch_url = Printf.sprintf "http://127.0.0.1:%d/?q_app_token=%s" actual_port token in
  Server.use_middleware (loopback_token_guard ~token ());
  if open_window then (
    let plat = detect_platform () in
    let cmd = build_launch_command ~platform:plat ~url:launch_url ~width ~height ~profile_dir () in
    ignore
      (Thread.create
         (fun () ->
           if wait_for_port ~timeout_s:4.0 actual_port then (
             ignore (Sys.command cmd);
             if exit_on_close then exit 0
           ))
         ()));
  Printf.printf "  [quartz.desktop] launching %s on 127.0.0.1:%d (isolated profile)\n%!" title actual_port;
  Server.run_browser ~port:actual_port ~title ~public_dir ?routes app
