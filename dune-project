(lang dune 3.0)
(name quartz)
(version 4.4.4.4)

(generate_opam_files true)

(authors "Abhradeep Basak <abhradeepbasak07@gmail.com>")
(maintainers "Abhradeep Basak <abhradeepbasak07@gmail.com>")
(homepage "https://github.com/cryogenicdeadfrost/quartz")
(bug_reports "https://github.com/cryogenicdeadfrost/quartz/issues")
(source (github cryogenicdeadfrost/quartz))
(license MIT)

(package
 (name quartz)
 (synopsis "Full-stack reactive UI, WCAG styling, middleware server, and custom renderer engine in pure OCaml")
 (description "Quartz brings React/Svelte ergonomics, Tailwind-style type-safe CSS with WCAG 2.1/APCA contrast math, Express/NestJS-style middleware, pure-OCaml auth, native desktop & mobile targets, and multi-target custom renderers (LiveView HTML, Static SSG, Flexbox TUI, Canvas2D, Markdown, JSON Scenegraph) to OCaml with zero mandatory third-party opam dependencies.")
 (depends
  (ocaml (>= 4.14.0))))
