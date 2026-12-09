(* Vite-style Static Bundler (`quartz build`), 6-Stage WCAG + APCA + A11y Doctor (`quartz check`),
   Content-Hashed Asset Pipeline, /public Copier, llms.txt Emitter, and `Unix.stat` HMR Watcher. *)

open Quartz_core

let write_text_file path content =
  Deploy.ensure_dir_p (Filename.dirname path);
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let copy_file ~src ~dst =
  Deploy.ensure_dir_p (Filename.dirname dst);
  let ic = open_in_bin src in
  let data =
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () -> really_input_string ic (in_channel_length ic))
  in
  write_text_file dst data

let rec copy_dir_recursive ~src ~dst =
  if Sys.file_exists src && Sys.is_directory src then (
    Deploy.ensure_dir_p dst;
    Array.iter
      (fun entry ->
        let sp = Filename.concat src entry in
        let dp = Filename.concat dst entry in
        if Sys.is_directory sp then copy_dir_recursive ~src:sp ~dst:dp
        else copy_file ~src:sp ~dst:dp)
      (Sys.readdir src)
  )

let minify_css (src : string) : string =
  let n = String.length src in
  let b = Buffer.create n in
  let i = ref 0 in
  let prev_ws = ref false in
  while !i < n do
    let c = src.[!i] in
    if c = '/' && !i + 1 < n && src.[!i + 1] = '*' then (
      i := !i + 2;
      while !i + 1 < n && not (src.[!i] = '*' && src.[!i + 1] = '/') do incr i done;
      i := !i + 2
    ) else if c = ' ' || c = '\n' || c = '\r' || c = '\t' then (
      if not !prev_ws then (
        Buffer.add_char b ' ';
        prev_ws := true
      );
      incr i
    ) else (
      Buffer.add_char b c;
      prev_ws := false;
      incr i
    )
  done;
  String.trim (Buffer.contents b)

let minify_js (src : string) : string =
  String.split_on_char '\n' src
  |> List.filter_map (fun raw ->
       let t = String.trim raw in
       if t = "" then None
       else if String.length t >= 2 && t.[0] = '/' && t.[1] = '/' then None
       else Some t)
  |> String.concat "\n"

module Asset_manifest = struct
  type t = (string, string) Hashtbl.t

  let fingerprint_public_dir ~public_dir ~out_dir : t =
    let tbl = Hashtbl.create 16 in
    let rec walk rel_dir =
      let abs_dir = if rel_dir = "" then public_dir else Filename.concat public_dir rel_dir in
      if Sys.file_exists abs_dir && Sys.is_directory abs_dir then
        Array.iter
          (fun entry ->
            let rel = if rel_dir = "" then entry else rel_dir ^ "/" ^ entry in
            let sp = Filename.concat abs_dir entry in
            if Sys.is_directory sp then walk rel
            else
              let ext = String.lowercase_ascii (Filename.extension entry) in
              if ext = ".css" || ext = ".js" || ext = ".svg" || ext = ".png" || ext = ".webp" || ext = ".woff2" then (
                let ic = open_in_bin sp in
                let raw =
                  Fun.protect ~finally:(fun () -> close_in_noerr ic)
                    (fun () -> really_input_string ic (in_channel_length ic))
                in
                let h = String.sub (Crypto_util.sha256_hex raw) 0 8 in
                let stem = Filename.remove_extension entry in
                let hashed_rel = Printf.sprintf "assets/%s.%s%s" stem h ext in
                write_text_file (Filename.concat out_dir hashed_rel) raw;
                Hashtbl.replace tbl rel hashed_rel
              ))
          (Sys.readdir abs_dir)
    in
    walk "";
    tbl

  let resolve (m : t) (orig : string) : string =
    let key =
      if String.length orig > 0 && orig.[0] = '/' then String.sub orig 1 (String.length orig - 1)
      else orig
    in
    Option.value ~default:orig (Hashtbl.find_opt m key)

  let to_json (m : t) : Json.t =
    let pairs =
      Hashtbl.fold (fun k v acc -> (k, Json.string v) :: acc) m []
      |> List.sort (fun (a, _) (b, _) -> String.compare a b)
    in
    Json.obj pairs
end

let run_vite_build
    ~out_dir
    ?(base_url = "https://quartz.ocaml.org")
    ?(title = "Quartz App")
    ?(public_dir = "public")
    ?(minify = true)
    (pages : (string * string * (unit -> Dom.node)) list) =
  let t0 = Unix.gettimeofday () in
  Deploy.ensure_dir_p out_dir;
  let assets_dir = Filename.concat out_dir "assets" in
  Deploy.ensure_dir_p assets_dir;
  if Sys.file_exists assets_dir && Sys.is_directory assets_dir then
    Array.iter
      (fun entry ->
        if (String.length entry > 15 && String.sub entry 0 15 = "quartz-runtime.")
           || (String.length entry > 7 && String.sub entry 0 7 = "styles.") then
          (try Sys.remove (Filename.concat assets_dir entry) with _ -> ()))
      (Sys.readdir assets_dir);
  Printf.printf "\n  [quartz %s] building static production bundle + hashed runtime for %s...\n" Version.tag title;

  let raw_runtime_js = Quartz_browser.Browser_runtime.client_runtime_js in
  let runtime_js = if minify then minify_js raw_runtime_js else raw_runtime_js in
  let rt_hash = String.sub (Crypto_util.sha256_hex runtime_js) 0 8 in
  let rt_rel = Printf.sprintf "assets/quartz-runtime.%s.js" rt_hash in
  write_text_file (Filename.concat out_dir rt_rel) runtime_js;

  if Sys.file_exists public_dir && Sys.is_directory public_dir then
    copy_dir_recursive ~src:public_dir ~dst:out_dir;
  let asset_manifest = Asset_manifest.fingerprint_public_dir ~public_dir ~out_dir in

  let total_bytes = ref 0 in
  let manifest_entries = ref [] in
  let all_css_rules = ref [ App.base_reset_css ] in
  let prepared_pages =
    List.map
      (fun (filename, route_path, view_fn) ->
        let p0 = Unix.gettimeofday () in
        Router.navigate route_path;
        let node = view_fn () in
        let compiled = Dom.compile_node node in
        if compiled.css <> "" then all_css_rules := !all_css_rules @ String.split_on_char '\n' compiled.css;
        let dt = (Unix.gettimeofday () -. p0) *. 1000.0 in
        (filename, route_path, node, dt))
      pages
  in
  let raw_css = String.concat "\n" (Style.deduplicate_css !all_css_rules) in
  let deduped_css = if minify then minify_css raw_css else raw_css in
  let base_css_hash = String.sub (Crypto_util.sha256_hex deduped_css) 0 8 in
  let base_css_rel = Printf.sprintf "assets/styles.%s.css" base_css_hash in
  write_text_file (Filename.concat out_dir base_css_rel) deduped_css;

  let relative_prefix filename =
    let depth = max 0 (List.length (String.split_on_char '/' filename) - 1) in
    String.concat "" (List.init depth (fun _ -> "../"))
  in
  List.iter
    (fun (filename, route_path, node, dt) ->
      Router.navigate route_path;
      let full_path = Filename.concat out_dir filename in
      let meta = Dom.{ (default_meta ~title ()) with canonical = Some (base_url ^ route_path) } in
      let pref = relative_prefix filename in
      let n_bytes =
        Server.export_page
          ~path:full_path
          ~title
          ~meta
          ~external_css_href:(pref ^ base_css_rel)
          ~external_js_src:(pref ^ rt_rel)
          (fun () -> node)
      in
      total_bytes := !total_bytes + n_bytes;
      manifest_entries :=
        Json.obj
          [
            ("route", Json.string route_path);
            ("file", Json.string filename);
            ("bytes", Json.int n_bytes);
          ]
        :: !manifest_entries;
      Printf.printf "  [OK] %-28s %-14s %6.2f kB  |  rendered in %.2f ms\n"
        full_path ("(" ^ route_path ^ ")") (float_of_int n_bytes /. 1024.0) dt)
    prepared_pages;

  let sitemap_urls =
    String.concat "\n"
      (List.map
         (fun (_, route_path, _) ->
           Printf.sprintf "  <url><loc>%s%s</loc></url>" base_url route_path)
         pages)
  in
  let sitemap_xml =
    Printf.sprintf
      "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">\n%s\n</urlset>\n"
      sitemap_urls
  in
  write_text_file (Filename.concat out_dir "sitemap.xml") sitemap_xml;
  write_text_file (Filename.concat out_dir "robots.txt")
    (Printf.sprintf "User-agent: *\nAllow: /\nSitemap: %s/sitemap.xml\n" base_url);
  write_text_file (Filename.concat out_dir "build-manifest.json")
    (Json.to_pretty_string
       (Json.obj
          [
            ("engine", Json.string Version.engine_id);
            ("runtimeAsset", Json.string rt_rel);
            ("baseCssAsset", Json.string base_css_rel);
            ("assetMap", Asset_manifest.to_json asset_manifest);
            ("pages", Json.array (List.rev !manifest_entries));
          ]));
  let llms_routes =
    List.map (fun (_, p, _) -> Router.route ~title:p p (fun _ -> Dom.empty)) pages
  in
  write_text_file (Filename.concat out_dir "llms.txt")
    (Deploy.generate_llms_txt ~title ~base_url llms_routes);
  write_text_file (Filename.concat out_dir ".nojekyll") "";
  let index_html_path = Filename.concat out_dir "index.html" in
  let four_oh_four_path = Filename.concat out_dir "404.html" in
  if Sys.file_exists index_html_path && not (Sys.file_exists four_oh_four_path) then
    copy_file ~src:index_html_path ~dst:four_oh_four_path;
  ignore (Deploy.emit_standalone_edge_bundle ~out_dir ~dist_dir:out_dir ());

  (* Build-time responsive image optimization when `vips`, `convert`, or `cwebp` is available *)
  let has_bin name = Sys.command (Printf.sprintf "command -v %s >/dev/null 2>&1" (Filename.quote name)) = 0 in
  let optimized_imgs = ref 0 in
  if Sys.file_exists public_dir && Sys.is_directory public_dir then (
    let tool =
      if has_bin "vips" then `Vips
      else if has_bin "convert" then `Imagemagick
      else if has_bin "cwebp" then `Cwebp
      else `None
    in
    if tool <> `None then
      Array.iter
        (fun entry ->
          let ext = String.lowercase_ascii (Filename.extension entry) in
          if ext = ".png" || ext = ".jpg" || ext = ".jpeg" then (
            let src_img = Filename.concat public_dir entry in
            let stem = Filename.remove_extension entry in
            List.iter
              (fun w ->
                let dst_img = Filename.concat out_dir (Printf.sprintf "%s-%dw.webp" stem w) in
                let cmd =
                  match tool with
                  | `Vips -> Printf.sprintf "vips thumbnail %s %s %d >/dev/null 2>&1" (Filename.quote src_img) (Filename.quote dst_img) w
                  | `Imagemagick -> Printf.sprintf "convert %s -resize %dx %s >/dev/null 2>&1" (Filename.quote src_img) w (Filename.quote dst_img)
                  | `Cwebp -> Printf.sprintf "cwebp -q 82 -resize %d 0 %s -o %s >/dev/null 2>&1" w (Filename.quote src_img) (Filename.quote dst_img)
                  | `None -> "true"
                in
                if Sys.command cmd = 0 then incr optimized_imgs)
              [ 480; 960 ]
          ))
        (Sys.readdir public_dir)
  );
  ignore !optimized_imgs;

  let total_ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
  Printf.printf "  [OK] %-28s %-14s %6.2f kB  |  shared islands + Scene3d runtime\n"
    rt_rel "(JS Runtime)" (float_of_int (String.length runtime_js) /. 1024.0);
  Printf.printf "  [OK] %-28s %-14s %6.2f kB  |  generated SEO, manifest & llms.txt\n"
    (Filename.concat out_dir "sitemap.xml + llms.txt") "(SEO/AI)"
    (float_of_int (String.length sitemap_xml) /. 1024.0);
  Printf.printf "  -------------------------------------------------------------------------\n";
  Printf.printf "  [OK] Built %d pages + hashed assets (%.2f kB HTML total) in %.2f ms.\n\n%!"
    (List.length pages) (float_of_int !total_bytes /. 1024.0) total_ms

let run_vite_check
    ?(port = 8080)
    ?(max_kb = 64.0)
    ~(routes : Router.route_def list)
    ~(sample_paths : string list)
    (app : unit -> Dom.node) =
  let t0 = Unix.gettimeofday () in
  Printf.printf "\n  QUARTZ %s DOCTOR, WCAG/APCA AUDITOR & STATIC ANALYZER\n" Version.tag;
  Printf.printf "  ====================================================================\n";

  (* 1. Route & Internal Link Verification *)
  let checked_links, broken_links = Router.audit_routes routes sample_paths app in
  Printf.printf "  [1/6] Route & Link Graph Check\n";
  Printf.printf "        * Registered Route Patterns : %d\n" (List.length routes);
  Printf.printf "        * Verified Internal <a href>: %d links (%s)\n"
    (List.length checked_links) (String.concat ", " checked_links);
  if broken_links = [] then
    Printf.printf "        * Dead / Unmatched Links    : 0 (PASS)\n"
  else (
    List.iter
      (fun (from_p, bad) ->
        Printf.printf "        [FAIL] BROKEN LINK on %s -> %s\n" from_p bad)
      broken_links;
    exit 1
  );

  (* 2. Per-Page DOM, Atomic CSS, A11y, Islands & Page Weight Budget Audit *)
  Printf.printf "\n  [2/6] SSR DOM, Scoped CSS, Islands & Page Budget (<= %.0f kB) Audit\n" max_kb;
  let total_warns = ref 0 in
  let total_contrast_checks = ref 0 in
  let total_contrast_warns = ref 0 in
  let total_apca_checks = ref 0 in
  let total_apca_warns = ref 0 in
  List.iter
    (fun p ->
      let p0 = Unix.gettimeofday () in
      Router.navigate p;
      let node = app () in
      let diag = Dom.diagnose node in
      let compiled = Dom.compile_node node in
      let dt = (Unix.gettimeofday () -. p0) *. 1000.0 in
      let kb = float_of_int (String.length compiled.html + String.length compiled.css) /. 1024.0 in
      total_warns := !total_warns + List.length diag.a11y_warnings;
      total_contrast_checks := !total_contrast_checks + diag.contrast_checks;
      total_contrast_warns := !total_contrast_warns + List.length diag.contrast_warnings;
      total_apca_checks := !total_apca_checks + diag.apca_checks;
      total_apca_warns := !total_apca_warns + List.length diag.apca_warnings;
      if kb > max_kb then incr total_warns;
      Printf.printf "        * Route %-22s | %3d nodes | %2d hnd | %2d CSS | %5.1f kB | %.2f ms\n"
        p diag.element_count diag.handler_count diag.scoped_css_count kb dt;
      List.iter (fun w -> Printf.printf "          [WARN] %s\n" w) diag.a11y_warnings;
      List.iter (fun cw -> Printf.printf "          [WARN] [WCAG] %s\n" cw) diag.contrast_warnings)
    sample_paths;

  (* 3. WCAG 2.1 + APCA Color Contrast Audit *)
  Printf.printf "\n  [3/6] WCAG 2.1 & APCA Perceptual Luminance Audit\n";
  Printf.printf "        * Audited Color Pairs       : %d foreground/background pairs\n" !total_contrast_checks;
  Printf.printf "        * WCAG 2.1 Violations       : %d %s\n"
    !total_contrast_warns
    (if !total_contrast_warns = 0 then "(PASS)" else "(WARN)");
  Printf.printf "        * APCA Lc (<35) Warnings    : %d (%d pairs evaluated)\n"
    !total_apca_warns !total_apca_checks;

  (* 4. Accessibility & CLS Audit *)
  Printf.printf "\n  [4/6] Accessibility (WAI-ARIA, Labels, Alt) Audit\n";
  Printf.printf "        * Accessibility Warnings    : %d %s\n"
    !total_warns (if !total_warns = 0 then "(PASS)" else "(WARN)");

  (* 5. API Endpoint Check *)
  let apis = Server.get_api_routes () in
  Printf.printf "\n  [5/6] Embedded REST APIs & ISR Cache\n";
  Printf.printf "        * Registered GET Endpoints  : %d\n" (Hashtbl.length apis);
  Hashtbl.iter
    (fun path fn ->
      let sample = fn [] in
      Printf.printf "        * GET %-21s -> %d bytes JSON\n" path (String.length sample))
    apis;

  (* 6. Network Socket Probe *)
  Printf.printf "\n  [6/6] Network Socket Readiness Probe (port %d)\n" port;
  let sock_ok =
    try
      let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      Unix.setsockopt s Unix.SO_REUSEADDR true;
      Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
      Unix.close s;
      true
    with _ -> false
  in
  Printf.printf "        * TCP Loopback Bind : %s\n"
    (if sock_ok then "AVAILABLE & READY (PASS)" else "PORT IN USE BY ANOTHER PROCESS");

  let elapsed = (Unix.gettimeofday () -. t0) *. 1000.0 in
  Printf.printf "  ====================================================================\n";
  Printf.printf "  [OK] All 6 stages checked with %d warnings in %.2f ms.\n\n%!"
    (!total_warns + !total_contrast_warns) elapsed

(* HMR Directory Watcher using Unix.stat mtimes *)
let collect_mtimes ~exts dirs : (string, float) Hashtbl.t =
  let tbl = Hashtbl.create 64 in
  let has_ext f =
    List.exists (fun e -> Filename.check_suffix f e) exts
  in
  let rec walk dir =
    if Sys.file_exists dir && Sys.is_directory dir then
      Array.iter
        (fun entry ->
          if entry <> "_build" && entry <> ".git" && entry <> "dist_site" then
            let p = Filename.concat dir entry in
            try
              let st = Unix.stat p in
              if st.st_kind = Unix.S_DIR then walk p
              else if has_ext p then Hashtbl.replace tbl p st.st_mtime
            with _ -> ())
        (Sys.readdir dir)
  in
  List.iter walk dirs;
  tbl

type hmr_change =
  | Unchanged
  | Assets_only
  | Code_changed

let is_code_file path =
  Filename.check_suffix path ".ml" || Filename.check_suffix path ".mli"

let diff_mtimes ~(prev : (string, float) Hashtbl.t) ~(cur : (string, float) Hashtbl.t) : hmr_change =
  let change = ref Unchanged in
  let mark path =
    if is_code_file path then change := Code_changed
    else if !change = Unchanged then change := Assets_only
  in
  Hashtbl.iter
    (fun path mt ->
      match Hashtbl.find_opt prev path with
      | Some old_mt when old_mt = mt -> ()
      | _ -> mark path)
    cur;
  Hashtbl.iter
    (fun path _ ->
      if not (Hashtbl.mem cur path) then mark path)
    prev;
  !change

let start_hmr_watcher ?(dirs = [ "lib"; "bin"; "public" ]) ?(poll_sec = 0.15) () =
  let exts = [ ".ml"; ".mli"; ".css"; ".js"; ".svg" ] in
  let baseline = ref (collect_mtimes ~exts dirs) in
  let stop = ref false in
  let _th =
    Thread.create
      (fun () ->
        while not !stop do
          Unix.sleepf poll_sec;
          let cur = collect_mtimes ~exts dirs in
          match diff_mtimes ~prev:!baseline ~cur with
          | Unchanged -> ()
          | Assets_only ->
            baseline := cur;
            let n = Websocket.Rooms.broadcast ~room:"__hmr" "hmr_reload" in
            ignore (Pubsub.publish ~topic:"__hmr" "hmr_reload");
            Printf.printf "  [HMR] Static asset updated -> notified %d browser client(s)\n%!" n
          | Code_changed ->
            baseline := cur;
            let rc = Sys.command "dune build" in
            if rc = 0 then (
              let n = Websocket.Rooms.broadcast ~room:"__hmr" "hmr_reload" in
              ignore (Pubsub.publish ~topic:"__hmr" "hmr_reload");
              Printf.printf "  [HMR] Rebuilt cleanly -> notified %d browser client(s)\n%!" n
            )
        done)
      ()
  in
  (fun () -> stop := true)

(* Real Process-Supervising Dev Server: rebuilds on .ml/.mli edits, restarts the
   managed server child process cleanly, and triggers browser reload once live. *)
module Dev_supervisor = struct
  type child = {
    mutable pid : int option;
    argv : string array;
  }

  let spawn ~(argv : string array) : child =
    let pid = Unix.create_process argv.(0) argv Unix.stdin Unix.stdout Unix.stderr in
    { pid = Some pid; argv }

  let stop (c : child) : unit =
    match c.pid with
    | None -> ()
    | Some pid ->
      c.pid <- None;
      (try Unix.kill pid Sys.sigterm with _ -> ());
      let rec wait_loop attempts =
        match Unix.waitpid [ Unix.WNOHANG ] pid with
        | 0, _ when attempts > 0 ->
          Unix.sleepf 0.04;
          wait_loop (attempts - 1)
        | 0, _ ->
          (try Unix.kill pid Sys.sigkill with _ -> ());
          (try ignore (Unix.waitpid [] pid) with _ -> ())
        | _ -> ()
      in
      (try wait_loop 15 with _ -> ())

  let restart (c : child) : int =
    stop c;
    let pid = Unix.create_process c.argv.(0) c.argv Unix.stdin Unix.stdout Unix.stderr in
    c.pid <- Some pid;
    pid
end

let run_dev_supervisor
    ?(dirs = [ "lib"; "bin"; "public" ])
    ?(poll_sec = 0.2)
    ?(build_cmd = "dune build")
    ~(exec_argv : string array)
    () : unit =
  let exts = [ ".ml"; ".mli"; ".css"; ".js"; ".svg" ] in
  let baseline = ref (collect_mtimes ~exts dirs) in
  let running = ref true in
  let child = Dev_supervisor.spawn ~argv:exec_argv in
  let shutdown _ = running := false in
  (try Sys.set_signal Sys.sigint (Sys.Signal_handle shutdown) with _ -> ());
  (try Sys.set_signal Sys.sigterm (Sys.Signal_handle shutdown) with _ -> ());
  Printf.printf "  [quartz dev] supervising %s (watching %s)\n%!"
    exec_argv.(0) (String.concat ", " dirs);
  Fun.protect
    ~finally:(fun () -> Dev_supervisor.stop child)
    (fun () ->
      while !running do
        Unix.sleepf poll_sec;
        let cur = collect_mtimes ~exts dirs in
        match diff_mtimes ~prev:!baseline ~cur with
        | Unchanged -> ()
        | Assets_only ->
          baseline := cur;
          let n = Websocket.Rooms.broadcast ~room:"__hmr" "hmr_reload" in
          ignore (Pubsub.publish ~topic:"__hmr" "hmr_reload");
          Printf.printf "  [quartz dev] static asset changed -> reloaded %d client(s)\n%!" n
        | Code_changed ->
          baseline := cur;
          Printf.printf "  [quartz dev] OCaml source changed -> running `%s`...\n%!" build_cmd;
          let rc = Sys.command build_cmd in
          if rc = 0 then (
            let new_pid = Dev_supervisor.restart child in
            ignore (Websocket.Rooms.broadcast ~room:"__hmr" "hmr_reload");
            ignore (Pubsub.publish ~topic:"__hmr" "hmr_reload");
            Printf.printf "  [quartz dev] restarted server (pid %d) with fresh build\n%!" new_pid
          ) else
            Printf.eprintf "  [quartz dev] build failed (exit %d); keeping previous server alive\n%!" rc
      done)
