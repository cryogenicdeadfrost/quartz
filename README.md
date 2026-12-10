# Quartz

Quartz is a full-stack web framework for OCaml (`>= 4.14` and `5.x`). It lets you write reactive UI components, server-rendered HTML, parameterized SQL queries, WebSocket/SSE streams, and 3D WebGL2/WebGPU scenes in a single type-checked OCaml codebase without maintaining a separate JavaScript build pipeline.

**Live Docs & Interactive Sandbox:** https://cryogenicdeadfrost.github.io/quartz-pages/

```bash
opam pin add quartz git+https://github.com/cryogenicdeadfrost/quartz.git#v4.4.4.4 -y
```

---

## Why Quartz Exists

Most web projects in OCaml stall for one of three reasons:

1. You have to stitch together a dozen separate libraries for routing, HTML templating, forms, sessions, WebSockets, and CSS, or
2. You hit a wall when you need a third-party JavaScript widget (Stripe, Chart.js, Monaco) or a standard SQLite/Postgres database and end up writing brittle boilerplate bindings.
3. Cause I had waaaaay too much free time and I kinda like OCaml (screw you)
4. Now with `v4.4.4.4` you can literally make Windows Desktop apps, static `3.36 MB` containers, and full websites in one binary!!! (kinda — okay, actually for real now)

Quartz takes a practical approach:
- **Pure Core (`quartz.core`):** The reactive signal graph, HTML/CSS compiler, router, form validator, WCAG/APCA contrast math, cryptographic primitives (SHA-256, HMAC, PBKDF2), and SQL query/schema builder have **zero `Unix` or C dependencies**. They compile anywhere—native Linux/macOS/Windows servers, MirageOS unikernels, or serverless edge workers.

- **Native Server & Tooling (`quartz.unix`):** A multi-threaded HTTP/1.1 + WebSocket (RFC 6455) + Server-Sent Events server, crash-safe Write-Ahead Log (WAL), multi-backend database driver (`node:sqlite`, PostgreSQL, LibSQL/Turso Hrana HTTP, Redis RESP2), static site bundler, and a 6-stage accessibility/contrast auditor.

- **Universal JS/NPM Plug (`Npm_plug` & `Npm_server_plug`):** Instead of hand-porting 2.5 million npm packages to OCaml, Quartz mounts browser packages directly via native ESM importmaps (`esm.sh`) and calls server-side Node/Bun packages over a persistent NDJSON stdio worker pool.

---

## Quickstart

### 1. Build and Run the Test Suite

```bash
opam install . --deps-only -y
opam exec -- dune build @all
opam exec -- dune runtest --force
```

### 2. Run the Out-of-the-Box Starter Website

[`examples/starter_website.ml`](examples/starter_website.ml) is a complete, multi-page engineering website with a live SQLite/WAL release changelog, interactive throughput/cost sizing calculator, searchable documentation, and a 3D WebGL2/WebGPU sandbox.

```bash
# Run the 6-stage accessibility/WCAG auditor and export static HTML to dist_starter_site/
opam exec -- dune exec examples/starter_website.exe

# Or start the live multi-threaded HTTP/1.1 + WebSocket + SSE server on port 3000
opam exec -- dune exec examples/starter_website.exe -- serve 3000
```

### 3. Scaffold a New Project (Vite / Node Style Templates)

Quartz ships with 6 built-in project builders so you can start a fresh project with one command:

```bash
# List all available starter templates
opam exec -- dune exec quartz -- templates

# Create a new project from a template
opam exec -- dune exec quartz -- create fullstack-saas ./my-saas-app
```

| Template ID | Stack & Features |
| :--- | :--- |
| `minimal` | Reactive Signals, validated Form fields, SSR + keyed DOM patching |
| `fullstack-saas` | Parameterized SQL (`node:sqlite` / WAL), task CRUD dashboard, signed sessions |
| `static-blog` | Zero-JS-by-default blog & docs, `sitemap.xml`, `llms.txt`, GitHub Pages workflow |
| `realtime-collab` | RFC 6455 WebSocket rooms, PubSub topics, and live SSE event stream |
| `webgl-3d` | Declarative 3D meshes (`Torus`, `Sphere`, `Box`), WebGL2/WebGPU shaders, RK4 springs |
| `js-hybrid` | Client ESM widgets (`Npm_plug`) + server-side Node worker IPC (`Npm_server_plug`) |

### 4. Build a Website from Scratch (Zero Templates Needed)

You only need three small files to build a full-stack app using `open Quartz` directly:

```lisp
; dune-project
(lang dune 3.0)
(name my_site)

; bin/dune
(executable
 (name main)
 (libraries quartz unix threads))
```

```ocaml
(* bin/main.ml *)
open Quartz

let counter = use_signal 0

let home _params =
  div ~style:Style.[ p 32; max_w 720; mx_auto; flex_col; gap 16 ] [
    h1 ~style:Style.[ text_3xl; bold ] [ text "Built from Scratch in OCaml" ];
    rx (fun () -> p [ textf "Clicks: %d" !~counter ]);
    btn ~variant:Primary ~on_click:(fun () -> Signal.update counter succ) "+1";
  ]

let () =
  use_middleware (Middleware.security_headers ());
  use_middleware (Middleware.rate_cop ~max_burst:60.0 ~refill_per_sec:20.0 ());
  let api = Api_router.create () in
  Api_router.get api "/ping" (fun _ _ ->
    Middleware.json_res (Json.obj [ ("ok", Json.bool true); ("csprng", Json.string (Unix_adapters.csprng_backend ())) ]));
  mount_router ~prefix:"/api" api;
  let routes = [ route ~title:"Home" "/" home ] in
  run_browser ~host:"127.0.0.1" ~port:3000 ~title:"My Site" ~routes (fun () -> Router.router routes)
```

Run it as a web server (`dune exec bin/main.exe`), swap `run_browser` for `run_desktop` to launch an isolated desktop window on loopback, or run `quartz deploy docker .` to ship a `3.36 MB` `FROM scratch` container.

---

## Core Engineering Patterns

### Reactive Signals & Type-Safe Routing

```ocaml
open Quartz

let replicas = use_signal 3
let total_rps = use_memo (fun () -> !~replicas * 4500)

let home_page _params =
  div ~style:Style.[ p 24; flex_col; gap 12 ] [
    h1 ~style:Style.[ text_2xl; bold ] [ text "Cluster Control Plane" ];
    rx (fun () ->
      p [ textf "Replicas: %d | Capacity: %d req/s" !~replicas !~total_rps ]);
    btn ~variant:Primary
      ~on_click:(fun () -> Signal.update replicas (fun n -> n + 1))
      "+ Scale Up";
  ]

(* Compile-time typed GADT route: /cluster/:region/:shard_id *)
let routes = [
  route ~title:"Home" "/" home_page;
  Router.gadt_route ~title:"Shard"
    Router.Path.(s "cluster" @@ str @@ int nil)
    (fun region shard_id ->
      div [ textf "Region: %s | Shard #%d" region shard_id ]);
]

let () =
  run_browser ~port:8080 ~title:"Control Plane" ~routes (fun () -> Router.router routes)
```

### Reactive, Async & Express-Style Primitives

Quartz ships the everyday JavaScript/React/Solid/Express ergonomics natively in OCaml so you don't miss them when moving off Node:

- **Async & Cancellation:** Deferred `Promise` (`with_resolvers`, `try_`, `all`, `race`, `any`, `all_settled`, `let*`/`let+`), `Abort` (`AbortController`, `Abort.timeout`, `Abort.any`), `Timers` (`set_timeout`, `set_interval`, `debounce`, `throttle`, `queue_microtask`), and `Scope.with_scope` (LIFO resource cleanup).

- **UI & State Tools:** `Signal.map`/`filter`/`reduce`/`group_by`, `on_cleanup`, `use_persisted`, React-style `Context` (`create_context`/`provide_context`/`use_context`), `for_each`, `error_boundary`, `portal`, `lazy_load` (`IntersectionObserver`), `use_ref`, `query_selector`/`query_selector_all`, and custom DOM events.

- **ES2025/2026 & Node Utilities:** `Url` + `Search_params`, lazy `Iter` (`Seq`) pipelines, `Set_ops`, `Regex_util.escape`, `Temporal` (`Duration`/`Instant`/`Plain_date`), `Emitter`, `Path`, and `.env` loading via `Env` (with `PUBLIC_` / `VITE_` client-safe filtering).

- **Express/Vite Server & Build:** `api_put`/`api_patch`/`api_delete`/`api_options`, mounted `Api_router` sub-routers with `:param` matching, `Middleware.error_handler`, `/healthz` + `/readyz` probes, `SIGTERM`/`SIGINT` graceful shutdown, outbound `Fetch`, dev `~proxy`, CSS/JS minification, and content-hashed `Vite.Asset_manifest`.

```ocaml
open Quartz

let api_v1 = Api_router.create ()
let () =
  Api_router.use api_v1 (Middleware.error_handler ());
  Api_router.get api_v1 "/users/:id" (fun params _req ->
    let id = Option.value ~default:"" (List.assoc_opt "id" params) in
    Middleware.json_res (Json.obj [ ("id", Json.string id) ]));
  mount_router ~prefix:"/api/v1" api_v1;
  run_browser ~port:8080 ~proxy:[ ("/upstream", "http://127.0.0.1:4000") ] (fun () -> div [ text "Ready" ])
```

### Parameterized SQL & Multi-Backend Database Driver

`Quartz.Sql` compiles `?` and `$1..$n` placeholders across SQLite, PostgreSQL, and MySQL dialects with full SQL-injection protection. `Quartz.Db_driver` executes queries against Node 22's built-in `node:sqlite`, `better-sqlite3`, `pg` (PostgreSQL), LibSQL/Turso Hrana v2 HTTP pipelines, Redis RESP2 sockets, or the pure-OCaml crash-safe WAL engine.

```ocaml
open Quartz

let db = Db_driver.connect (Db_driver.Node_sqlite "production.db")

let () =
  ignore (Db_driver.migrate db [
    (1, "init_users",
     "CREATE TABLE IF NOT EXISTS users (id INTEGER PRIMARY KEY, email TEXT NOT NULL, role TEXT NOT NULL);");
  ]);
  ignore (Db_driver.exec db
    (Sql.q "INSERT INTO users (email, role) VALUES (?, ?)"
      [ Sql.Text "ada@ocaml.org"; Sql.Text "admin" ]));

  match Db_driver.query db (Sql.q "SELECT * FROM users WHERE role = ?" [ Sql.Text "admin" ]) with
  | Ok rows ->
    List.iter (fun r ->
      Printf.printf "Admin: %s\n" (Option.value (Sql.get_string "email" r) ~default:"")
    ) rows
  | Error err -> prerr_endline err
```

### Using NPM Libraries Without Writing FFI Ports

1. **Client-Side Browser Widgets (`Quartz.Npm_plug`):**
   ```ocaml
   let chart =
     Npm_plug.component
       ~pkg:"chart.js"
       ~version:"4.4.1"
       ~export_name:"Chart"
       ~framework:`Vanilla
       ~props:[ ("type", Json.string "line") ]
       ()
   ```
2. **Server-Side Node/Bun Worker Calls (`Quartz.Npm_server_plug`):**
   ```ocaml
   let digest =
     Npm_server_plug.eval_js
       ~expr_fn:"(args, req) => req('crypto').createHash('sha256').update(String(args)).digest('hex')"
       ~args_json:(Json.to_string (Json.string "payload"))
   ```
3. **Auto-Generating Typed OCaml Wrappers from TypeScript `.d.ts`:**
   ```bash
   opam exec -- dune exec quartz -- gen-plug stripe stripe.d.ts > stripe_plug.ml
   ```

### Desktop Apps, Mobile PWAs, Pure-OCaml Auth & Static `FROM scratch` Containers (`v4.4.4.4`)

Nowww!!! One OCaml codebase ships across browsers, desktop windows, phones, MirageOS unikernels, and `3.36 MB` `FROM scratch` containers — zero Electron, zero mandatory Node runtime, verified across OCaml `4.14` through `5.4`:

- **Native OS CSPRNG (`quartz.unix`):** Zero-dependency C bridge calling `BCryptGenRandom` on Windows, `arc4random_buf` on macOS/BSD, and `getrandom(2)` on Linux — backing every session ID, JWT secret, CSRF token, and PKCE verifier.
- **Native Desktop Launcher & Single-`.exe` Bundler (`Quartz.Desktop` / `quartz desktop --bundle`):** Locates Edge/Chrome/Brave by OS install paths (not assuming `PATH`), binds an ephemeral `127.0.0.1` port guarded by a per-launch CSPRNG token, polls TCP readiness, and launches an isolated `--user-data-dir` window that exits the server on close. Pack `public/` into an embedded OCaml module via `quartz desktop --bundle` for true single-`.exe` apps.
- **Process-Supervising Live Reload (`quartz dev --watch`):** Watches `lib/`, `bin/`, and `public/`, rebuilds via `dune build`, cleanly restarts the child server process on `.ml`/`.mli` edits, and triggers instant browser reloads on static asset edits.
- **Desktop & Mobile Packaging (`quartz deploy desktop` / `mobile`):** Emits verified Windows WebView2 (`.csproj` + `.cs`), macOS `WKWebView` Swift (dynamic free port + `/healthz` poll), and Tauri v2 hosts, plus offline mobile PWAs and Capacitor 6 Android/iOS bundles.
- **Pure-OCaml Auth (`Quartz.Auth`):** Zero-Unix PBKDF2-HMAC-SHA256 passwords (100k default iterations), RFC 7519 HS256 JWT (`exp`/`nbf`/`iss`/`aud`), RFC 7636 OAuth2 PKCE (`S256`), `set_auth_cookie`/`clear_auth_cookie`, and `Auth.require_jwt`.
- **Verified Static `FROM scratch` Containers & Real MirageOS TCP Unikernels:** `quartz deploy docker` links statically via `OCAMLPARAM="_,ccopt=-static"` on Alpine/musl (verified with `ldd` and booted in CI against `/healthz`), while `quartz deploy mirage` emits a complete MirageOS 4 TCP accept loop (`Stack.TCP.listen` -> `Mirage_adapter.handle_raw_http`) with crunched `Mirage_kv.RO` assets.

```ocaml
open Quartz

let secret = Env.require "JWT_SECRET"

let protected_api =
  let r = Api_router.create () in
  Api_router.use r (Auth.require_jwt ~secret ());
  Api_router.get r "/me" (fun _ req ->
    let sub = Option.value ~default:"" (Middleware.header_opt "x-quartz-sub" req) in
    Middleware.json_res (Json.obj [ ("user", Json.string sub) ]));
  r

(* Launch directly as a standalone Windows / macOS / Linux desktop window *)
let () =
  mount_router ~prefix:"/api" protected_api;
  run_desktop ~title:"Quartz Desktop" ~width:1200 ~height:800 (fun () ->
    div ~style:Style.[ p 24 ] [ h1 [ text "Zero-Electron OCaml Desktop" ] ])
```

---

## Deployment Targets

Generate production configs, desktop/mobile wrappers, and standalone Edge/Serverless bundles (`quartz_edge.bc.js`) with `quartz deploy <target> [out_dir]`:

```bash
opam exec -- dune exec quartz -- dev 8080 --watch        # Process-supervising live reload (rebuilds + restarts)
opam exec -- dune exec quartz -- desktop                 # Instant zero-Electron native desktop window
opam exec -- dune exec quartz -- desktop --bundle        # Pack public/ into embedded_assets.ml for single-.exe apps
opam exec -- dune exec quartz -- deploy desktop ./desk   # Windows WebView2 (.csproj/.cs) + macOS WKWebView + Tauri v2
opam exec -- dune exec quartz -- deploy mobile ./mobile  # Offline Mobile PWA + Capacitor 6 (Android / iOS)
opam exec -- dune exec quartz -- deploy docker .         # True static musl -> FROM scratch container + fly.toml
opam exec -- dune exec quartz -- deploy mirage ./mirage  # MirageOS 4 Solo5 Unikernel (real TCP loop + crunch KV_RO)
opam exec -- dune exec quartz -- deploy pages .          # GitHub Pages (.github/workflows/pages.yml)
opam exec -- dune exec quartz -- deploy ci .             # GitHub Actions CI (.github/workflows/ci.yml)
opam exec -- dune exec quartz -- deploy caddy .          # Caddyfile for automatic HTTP/2, HTTP/3 & Let's Encrypt TLS
opam exec -- dune exec quartz -- deploy cloudflare ./cf  # Cloudflare Worker (wrangler.toml + worker.js + quartz_edge.bc.js)
opam exec -- dune exec quartz -- deploy vercel ./vc      # Vercel Build Output API v3 (Edge / Node / Native)
opam exec -- dune exec quartz -- deploy deno ./deno      # Deno Deploy (deno.json + main.ts + quartz_edge.bc.js)
opam exec -- dune exec quartz -- deploy bun ./bun        # Bun.serve + bun:sqlite (server.ts + quartz_edge.bc.js)
opam exec -- dune exec quartz -- deploy lambda ./sam     # AWS Lambda Custom Runtime (template.yaml)
```

---

## License

MIT License. See [LICENSE](LICENSE) for details. Cause ain't noone paying us to do ts
