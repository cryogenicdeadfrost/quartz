(* Native Cross-Platform Desktop Launcher & Single-Binary Asset Bundler (`Quartz.Desktop`).
   Tauri-style local loopback model with zero Electron/Chromium bloat:
   - Finds Edge/Chrome/Brave by real OS install paths (not assuming PATH)
   - Binds to 127.0.0.1 on an ephemeral port with a per-launch CSPRNG token
   - Polls TCP loopback readiness before spawning the OS window
   - Launches an isolated --user-data-dir process via Unix.create_process so
     closing the window exits the local OCaml server cleanly
   - `bundle_embedded_assets` packs `public/` into an OCaml module for true
     single-`.exe` desktop distribution *)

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

let find_first_existing (paths : string list) : string option =
  List.find_opt Sys.file_exists paths

let windows_browser_candidates () : string list =
  let local_app = Option.value ~default:"" (Sys.getenv_opt "LOCALAPPDATA") in
  let local_paths =
    if local_app = "" then []
    else
      [
        local_app ^ "\\Microsoft\\Edge\\Application\\msedge.exe";
        local_app ^ "\\Google\\Chrome\\Application\\chrome.exe";
        local_app ^ "\\BraveSoftware\\Brave-Browser\\Application\\brave.exe";
      ]
  in
  [
    "C:\\Program Files (x86)\\Microsoft\\Edge\\Application\\msedge.exe";
    "C:\\Program Files\\Microsoft\\Edge\\Application\\msedge.exe";
    "C:\\Program Files\\Google\\Chrome\\Application\\chrome.exe";
    "C:\\Program Files (x86)\\Google\\Chrome\\Application\\chrome.exe";
    "C:\\Program Files\\BraveSoftware\\Brave-Browser\\Application\\brave.exe";
  ]
  @ local_paths

let macos_browser_candidates () : string list =
  [
    "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge";
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
    "/Applications/Brave Browser.app/Contents/MacOS/Brave Browser";
  ]

let linux_browser_candidates () : string list =
  [
    "/usr/bin/chromium";
    "/usr/bin/chromium-browser";
    "/usr/bin/google-chrome";
    "/usr/bin/microsoft-edge";
    "/usr/bin/brave-browser";
  ]

let detect_browser_binary ~(platform : platform) () : string option =
  match platform with
  | `Windows -> find_first_existing (windows_browser_candidates ())
  | `Macos -> find_first_existing (macos_browser_candidates ())
  | `Linux -> find_first_existing (linux_browser_candidates ())

let build_launch_argv
    ~(platform : platform)
    ?(browser_path : string option)
    ~(url : string)
    ?(width = 1200)
    ?(height = 800)
    ?(profile_dir = "")
    () : string array =
  let resolved =
    match browser_path with
    | Some p when p <> "" -> Some p
    | _ -> detect_browser_binary ~platform ()
  in
  let prof_args =
    if profile_dir = "" then [] else [ "--user-data-dir=" ^ profile_dir ]
  in
  match resolved with
  | Some bin ->
    Array.of_list
      ([
         bin;
         "--app=" ^ url;
         Printf.sprintf "--window-size=%d,%d" width height;
         "--no-first-run";
         "--no-default-browser-check";
         "--disable-extensions";
         "--new-window";
       ]
       @ prof_args)
  | None ->
    (match platform with
     | `Windows -> [| "cmd.exe"; "/C"; "start"; ""; url |]
     | `Macos -> [| "/usr/bin/open"; "-n"; url |]
     | `Linux -> [| "/usr/bin/xdg-open"; url |])

let shell_quote s =
  "'" ^ String.concat "'\\''" (String.split_on_char '\'' s) ^ "'"

let build_launch_command
    ~(platform : platform)
    ?(browser_path : string option)
    ~(url : string)
    ?(width = 1200)
    ?(height = 800)
    ?(profile_dir = "")
    () : string =
  let argv = build_launch_argv ~platform ?browser_path ~url ~width ~height ~profile_dir () in
  let quote =
    match platform with
    | `Windows -> fun a -> if String.contains a ' ' then "\"" ^ a ^ "\"" else a
    | `Macos | `Linux -> shell_quote
  in
  String.concat " " (Array.to_list (Array.map quote argv))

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

(* Packs a directory (e.g. `public/` or `dist_site/`) into a standalone OCaml module
   so a compiled desktop `.exe` serves all assets directly from memory with zero external files. *)
let bundle_embedded_assets ~(src_dir : string) ~(out_ml : string) () : int * int =
  let files = ref [] in
  let total_bytes = ref 0 in
  let read_bin path =
    let ic = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () -> really_input_string ic (in_channel_length ic))
  in
  let rec walk rel_prefix dir =
    if Sys.file_exists dir && Sys.is_directory dir then
      let entries = Sys.readdir dir in
      Array.sort String.compare entries;
      Array.iter
        (fun entry ->
          if entry <> ".DS_Store" && entry <> ".git" then
            let full = Filename.concat dir entry in
            let rel = if rel_prefix = "" then "/" ^ entry else rel_prefix ^ "/" ^ entry in
            if Sys.is_directory full then walk rel full
            else (
              let data = read_bin full in
              total_bytes := !total_bytes + String.length data;
              files := (rel, data) :: !files))
        entries
  in
  walk "" src_dir;
  let ordered = List.rev !files in
  Deploy.ensure_dir_p (Filename.dirname out_ml);
  let oc = open_out_bin out_ml in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      output_string oc
        "(* Auto-generated by `quartz desktop --bundle` -- embedded static assets *)\n\n";
      output_string oc "let assets : (string * string) list = [\n";
      List.iter
        (fun (rel, data) ->
          Printf.fprintf oc "  (%S, %S);\n" rel data)
        ordered;
      output_string oc "]\n");
  (List.length ordered, !total_bytes)

let run
    ?(title = "Quartz Desktop")
    ?(width = 1200)
    ?(height = 800)
    ?(port = 0)
    ?(public_dir = "public")
    ?(embedded_assets = [])
    ?routes
    ?(open_window = true)
    ?(exit_on_close = true)
    (app : unit -> Dom.node) : unit =
  let actual_port = if port <= 0 then pick_ephemeral_port () else port in
  let token = Crypto_util.random_hex 24 in
  (* Unique per-run profile dir ensures the browser owns a dedicated process
     rather than delegating to an existing browser instance and returning early. *)
  let run_suffix = String.sub token 0 8 in
  let profile_dir = default_profile_dir ~title ^ "-" ^ run_suffix in
  Deploy.ensure_dir_p profile_dir;
  let launch_url = Printf.sprintf "http://127.0.0.1:%d/?q_app_token=%s" actual_port token in
  Server.use_middleware (loopback_token_guard ~token ());
  if open_window then (
    let plat = detect_platform () in
    let argv = build_launch_argv ~platform:plat ~url:launch_url ~width ~height ~profile_dir () in
    ignore
      (Thread.create
         (fun () ->
           if wait_for_port ~timeout_s:4.0 actual_port then (
             let pid = Unix.create_process argv.(0) argv Unix.stdin Unix.stdout Unix.stderr in
             (try ignore (Unix.waitpid [] pid) with _ -> ());
             if exit_on_close then exit 0
           ))
         ()));
  Printf.printf "  [quartz.desktop] launching %s on 127.0.0.1:%d (%d embedded assets)\n%!"
    title actual_port (List.length embedded_assets);
  Server.run_browser ~host:"127.0.0.1" ~port:actual_port ~title ~public_dir ~embedded_assets ?routes app
