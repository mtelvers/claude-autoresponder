(** Compose and send reply emails via SMTP submission. *)

let compose ~from ~to_addr ~subject ~body ~in_reply_to ~session_token =
  let body_with_session = Session.inject_session_id ~token:session_token body in
  let subject =
    if String.length subject >= 4
       && String.lowercase_ascii (String.sub subject 0 4) = "re: "
    then subject
    else "Re: " ^ subject
  in
  let reply_headers =
    if in_reply_to <> "" then
      [ "In-Reply-To: " ^ in_reply_to; "References: " ^ in_reply_to ]
    else []
  in
  let headers =
    [ "From: " ^ from;
      "To: " ^ to_addr;
      "Subject: " ^ subject ]
    @ reply_headers
    @ [ "Content-Type: text/plain; charset=utf-8";
        "MIME-Version: 1.0" ]
  in
  String.concat "\r\n" headers ^ "\r\n\r\n" ^ body_with_session

let send_reply ~sw ~net ~(config : Config.t) ~to_addr ~subject ~body
    ~in_reply_to ~session_token =
  let ( let* ) = Result.bind in
  let raw =
    compose ~from:config.reply_from ~to_addr ~subject ~body ~in_reply_to
      ~session_token
  in
  let smtp =
    Smtp_client.connect ~sw ~net ~host:config.smtp.host ~port:config.smtp.port
  in
  Fun.protect ~finally:(fun () -> Smtp_client.quit smtp) (fun () ->
    Smtp_client.ehlo smtp "localhost";
    let* () =
      Smtp_client.auth_login smtp ~username:config.smtp.username
        ~password:config.smtp.password
    in
    let* () =
      Smtp_client.send_mail smtp ~from:config.reply_from
        ~to_addrs:[ to_addr ] ~data:raw
    in
    Logs.info (fun m -> m "Reply sent to %s" to_addr);
    Ok ())
