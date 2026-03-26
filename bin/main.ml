let setup_logging style_renderer level =
  Fmt_tty.setup_std_outputs ?style_renderer ();
  Logs.set_level level;
  Logs.set_reporter (Logs_fmt.reporter ())

let run config_path =
  let config = Claude_autoresponder.Config.load config_path in
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run (fun env ->
    Claude_autoresponder.Autoresponder.run ~env ~config)

open Cmdliner

let config_path =
  let doc = "Path to configuration JSON file." in
  Arg.(required & pos 0 (some file) None & info [] ~docv:"CONFIG" ~doc)

let setup_logging_term =
  Term.(const setup_logging $ Fmt_cli.style_renderer () $ Logs_cli.level ())

let cmd =
  let doc = "Email autoresponder backed by Claude Code" in
  let info = Cmd.info "claude-autoresponder" ~doc in
  Cmd.v info
    Term.(
      const (fun () config_path -> run config_path)
      $ setup_logging_term
      $ config_path)

let () = exit (Cmd.eval cmd)
