(** Native cross-platform desktop launcher and single-binary asset bundler ([Quartz.Desktop]). *)

type platform = [ `Windows | `Macos | `Linux ]

val detect_platform : unit -> platform
(** Detect host operating system. *)

val pick_ephemeral_port : unit -> int
(** Reserve and return an available loopback TCP port on [127.0.0.1]. *)

val wait_for_port : ?timeout_s:float -> int -> bool
(** Poll [127.0.0.1:port] until it accepts TCP connections or [timeout_s] elapses. *)

val default_profile_dir : title:string -> string
(** Return a sanitized per-app temporary profile directory path. *)

val detect_browser_binary : platform:platform -> unit -> string option
(** Locate installed Edge/Chrome/Chromium/Brave executable by OS install paths. *)

val build_launch_argv :
  platform:platform ->
  ?browser_path:string ->
  url:string ->
  ?width:int ->
  ?height:int ->
  ?profile_dir:string ->
  unit ->
  string array
(** Build direct [execv]-ready argument vector for launching an isolated app window. *)

val build_launch_command :
  platform:platform ->
  ?browser_path:string ->
  url:string ->
  ?width:int ->
  ?height:int ->
  ?profile_dir:string ->
  unit ->
  string
(** Build shell command preview for launching an isolated app window. *)

val loopback_token_guard : token:string -> unit -> Quartz_core.Middleware.t
(** Guard loopback endpoints with a per-launch cryptographic token and [HttpOnly; SameSite=Strict] cookie. *)

val bundle_embedded_assets : src_dir:string -> out_ml:string -> unit -> int * int
(** Pack all files under [src_dir] into a pure OCaml [assets : (string * string) list] module
    for zero-dependency single-binary desktop apps. Returns [(file_count, total_bytes)]. *)

val run :
  ?title:string ->
  ?width:int ->
  ?height:int ->
  ?port:int ->
  ?public_dir:string ->
  ?embedded_assets:(string * string) list ->
  ?routes:Quartz_core.Router.route_def list ->
  ?open_window:bool ->
  ?exit_on_close:bool ->
  (unit -> Quartz_core.Dom.node) ->
  unit
(** Launch the Quartz server on loopback, wait for TCP readiness, open an isolated
    OS app window, and shut down cleanly when the window closes. *)
