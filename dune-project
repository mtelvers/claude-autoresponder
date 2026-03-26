(lang dune 3.0)

(name claude_autoresponder)

(generate_opam_files true)

(source (github mtelvers/claude-autoresponder))
(authors "Mark Elvers <mark.elvers@tunbury.org>")
(maintainers "Mark Elvers <mark.elvers@tunbury.org>")
(license MIT)

(package
 (name claude_autoresponder)
 (synopsis "Email autoresponder backed by Claude Code")
 (depends
  (ocaml (>= 5.1))
  (eio (>= 1.0))
  (eio_main (>= 1.0))
  (imapd (>= 0.1))
  (digestif (>= 1.1))
  (uuidm (>= 0.9))
  (yojson (>= 2.0))
  (cmdliner (>= 1.2))
  (logs (>= 0.7))
  (fmt (>= 0.9))))
