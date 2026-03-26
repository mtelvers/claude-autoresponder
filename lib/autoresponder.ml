(** Main loop: poll IMAP, process with Claude, send replies via SMTP. *)

let is_sender_allowed config sender =
  List.exists
    (fun allowed -> String.lowercase_ascii allowed = sender)
    config.Config.allowed_senders

let max_prompt_length = 100_000

let strip_email_noise body =
  let lines = String.split_on_char '\n' body in
  let rec take acc = function
    | [] -> List.rev acc
    (* Stop at quoted reply *)
    | line :: _ when String.length line > 0 && line.[0] = '>' -> List.rev acc
    (* Stop at email signature separator *)
    | "--" :: _ -> List.rev acc
    (* Skip session token lines *)
    | line :: rest
      when Session.extract_session_id line |> Option.is_some ->
      take acc rest
    | line :: rest -> take (line :: acc) rest
  in
  let cleaned = String.trim (String.concat "\n" (take [] lines)) in
  if String.length cleaned > max_prompt_length then
    String.sub cleaned 0 max_prompt_length
  else cleaned

let process_message ~sw ~net ~config ~store (msg : Mailbox.incoming) =
  Logs.info (fun m ->
    m "Processing email from %s: %s" msg.from msg.subject);
  if not (is_sender_allowed config msg.from) then (
    Logs.warn (fun m -> m "Sender %s not in allowlist, ignoring" msg.from);
    None)
  else if config.Config.require_smime
          && not (Smime.is_sender_trusted
                    ~trusted_certs:config.trusted_certs
                    ~sender:msg.from msg.raw)
  then (
    Logs.warn (fun m ->
      m "S/MIME verification failed for %s, ignoring" msg.from);
    None)
  else
    let body = strip_email_noise msg.body in
    let search_text = msg.subject ^ " " ^ msg.body in
    let session_token = Session.extract_session_id search_text in
    Logs.info (fun m ->
      m "Session token extraction: %s (from subject+body, %d chars)"
        (match session_token with Some t -> t | None -> "<none>")
        (String.length search_text));
    let session, prompt =
      match session_token with
      | Some token ->
        let verified =
          Session.verify_token_with_store store
            ~sender:msg.from token
        in
        Logs.info (fun m ->
          m "Token verify (sender=%s): %b" msg.from verified);
        if verified then
          match Session.find store token with
          | Some session ->
            Logs.info (fun m ->
              m "Resuming session %s, claude_session_id=%s" token
                (match session.claude_session_id with
                 | Some id -> id
                 | None -> "<none>"));
            (session, body)
          | None ->
            Logs.warn (fun m ->
              m "Valid token but session expired: %s" token);
            (Session.create store ~sender:msg.from ~subject:msg.subject,
             body)
        else (
          Logs.warn (fun m -> m "Token verification failed for: %s" token);
          (Session.create store ~sender:msg.from ~subject:msg.subject,
           body))
      | None ->
        Logs.info (fun m -> m "No session token found, creating new session");
        (Session.create store ~sender:msg.from ~subject:msg.subject,
         body)
    in
    let claude_session_id = session.claude_session_id in
    Logs.info (fun m ->
      m "Calling Claude with session_id=%s"
        (match claude_session_id with Some id -> id | None -> "<none>"));
    let result = Claude.run ~config ?session_id:claude_session_id prompt in
    Logs.info (fun m ->
      m "Claude returned session_id=%s"
        (match result.session_id with Some id -> id | None -> "<none>"));
    (match result.session_id with
     | Some id -> Session.set_claude_session_id store session.token id
     | None ->
       Logs.warn (fun m -> m "No session_id in Claude response"));
    Logs.info (fun m ->
      m "Claude response: %d chars, cost=$%.4f"
        (String.length result.response)
        result.cost_usd);
    match
      Email.send_reply ~sw ~net ~config ~to_addr:msg.from
        ~subject:msg.subject ~body:result.response
        ~in_reply_to:msg.message_id ~session_token:session.token
    with
    | Ok () -> Some session.token
    | Error e ->
      Logs.err (fun m -> m "Failed to send reply to %s: %s" msg.from e);
      None

let run ~env ~config =
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let store =
    Session.load ~path:config.Config.session_file
      ~secret:config.hmac_secret
      ~session_ttl_s:config.session_ttl_s
  in
  if not config.Config.require_smime then
    Logs.warn (fun m ->
      m "S/MIME verification DISABLED - sender authentication relies on From: header only");
  Logs.info (fun m ->
    m "Starting autoresponder, polling %s@%s every %.0fs"
      config.Config.imap.username config.imap.host
      config.imap.poll_interval_s);
  let max_backoff = 300.0 in
  let rec poll failures =
    let failures =
      Eio.Switch.run (fun sw ->
        match Mailbox.poll_once ~sw ~net ~config with
        | exception exn ->
          Logs.err (fun m ->
            m "Poll error: %s" (Printexc.to_string exn));
          failures + 1
        | [] -> 0
        | msgs ->
          List.iter
            (fun msg ->
              match process_message ~sw ~net ~config ~store msg with
              | exception exn ->
                Logs.err (fun m ->
                  m "Processing error for UID %d: %s" msg.uid
                    (Printexc.to_string exn))
              | _ -> ())
            msgs;
          0)
    in
    Session.cleanup store;
    let delay =
      if failures > 0 then
        let d =
          config.imap.poll_interval_s
          *. (2.0 ** Float.of_int (min failures 10))
        in
        Logs.info (fun m ->
          m "Backing off %.0fs after %d consecutive failures"
            (Float.min d max_backoff) failures);
        Float.min d max_backoff
      else config.imap.poll_interval_s
    in
    Eio.Time.sleep clock delay;
    poll failures
  in
  poll 0
