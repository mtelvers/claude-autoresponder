(** Monitors a remote IMAP mailbox for new unseen messages. *)

type incoming = {
  uid : int;
  from : string;
  subject : string;
  body : string;
  message_id : string;
  raw : string;
}

let address_to_email (addr : Imap_types.address) =
  match (addr.mailbox, addr.host) with
  | Some m, Some h -> Some (String.lowercase_ascii (m ^ "@" ^ h))
  | Some m, None -> Some (String.lowercase_ascii m)
  | _ -> None

let parse_message raw =
  let envelope = Imap_envelope.parse_envelope raw in
  let _headers, body = Imap_envelope.split_headers_body raw in
  let from =
    match List.find_map address_to_email envelope.from with
    | Some a -> a
    | None -> "unknown"
  in
  let subject = Option.value ~default:"(no subject)" envelope.subject in
  let message_id = Option.value ~default:"" envelope.message_id in
  (* For plain text messages, body is sufficient.
     For MIME multipart, try to extract text/plain part. *)
  let text_body =
    match Imap_envelope.extract_binary_part raw "1" with
    | Some decoded -> String.trim decoded
    | None -> String.trim body
  in
  (from, subject, text_body, message_id)

let poll_once ~sw ~net ~(config : Config.t) =
  let imap =
    Imap_client.connect ~sw ~net ~host:config.imap.host
      ~port:config.imap.port
  in
  let ( let* ) = Result.bind in
  Fun.protect ~finally:(fun () -> Imap_client.logout imap) (fun () ->
    let result =
      let* () = Imap_client.login imap ~username:config.imap.username
                  ~password:config.imap.password in
      let* count = Imap_client.select imap config.imap.mailbox in
      Logs.debug (fun m -> m "Mailbox has %d messages" count);
      let* uids = Imap_client.search_unseen imap in
      Ok uids
    in
    match result with
    | Error e ->
      Logs.err (fun m -> m "IMAP error: %s" e); []
    | Ok [] -> []
    | Ok uids ->
      Logs.info (fun m ->
        m "Found %d unseen message(s)" (List.length uids));
      List.filter_map
        (fun uid ->
          match Imap_client.fetch_raw imap uid with
          | Error e ->
            Logs.err (fun m -> m "IMAP fetch %d failed: %s" uid e);
            None
          | Ok raw ->
            let from, subject, body, message_id = parse_message raw in
            (* Mark as seen *)
            (match Imap_client.store_seen imap uid with
             | Ok () -> ()
             | Error e ->
               Logs.warn (fun m ->
                 m "Failed to mark UID %d as seen: %s" uid e));
            Some { uid; from; subject; body; message_id; raw })
        uids)
