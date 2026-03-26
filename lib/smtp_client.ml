(** Minimal SMTP submission client over implicit TLS (port 465) using Eio.

    Supports AUTH LOGIN for authentication. *)

type t = {
  flow : Tls_eio.t;
  reader : Eio.Buf_read.t;
}

(* -- Low-level I/O ------------------------------------------------- *)

let read_line t =
  let line = Net_util.read_line t.reader in
  Logs.debug (fun m -> m "SMTP S: %s" line);
  line

let send t line =
  Logs.debug (fun m -> m "SMTP C: %s" line);
  Eio.Flow.copy_string (line ^ "\r\n") (t.flow :> _ Eio.Flow.sink)

let read_response t =
  let rec loop () =
    let line = read_line t in
    if String.length line >= 4 && line.[3] = '-' then loop ()
    else
      let code =
        if String.length line >= 3 then
          int_of_string_opt (String.sub line 0 3)
        else None
      in
      (code, line)
  in
  loop ()

let expect t expected_code =
  let code, line = read_response t in
  match code with
  | Some c when c = expected_code -> Ok line
  | Some c ->
    Error (Printf.sprintf "Expected %d, got %d: %s" expected_code c line)
  | None -> Error (Printf.sprintf "Unparseable response: %s" line)

(* -- Public API ---------------------------------------------------- *)

let connect ~sw ~net ~host ~port =
  let tls_flow = Net_util.tls_connect ~sw ~net ~host ~port in
  let reader =
    Eio.Buf_read.of_flow ~max_size:(10 * 1024 * 1024)
      (tls_flow :> _ Eio.Flow.source)
  in
  let t = { flow = tls_flow; reader } in
  let _ = read_response t in
  t

let ehlo t hostname =
  send t (Printf.sprintf "EHLO %s" hostname);
  let rec drain () =
    let line = read_line t in
    if String.length line >= 4 && line.[3] = '-' then drain ()
    else ()
  in
  drain ()

let auth_login t ~username ~password =
  let ( let* ) = Result.bind in
  send t "AUTH LOGIN";
  let* _ = expect t 334 in
  send t (Base64.encode_exn username);
  let* _ = expect t 334 in
  send t (Base64.encode_exn password);
  let* _ = expect t 235 in
  Ok ()

let send_mail t ~from ~to_addrs ~data =
  let ( let* ) = Result.bind in
  send t (Printf.sprintf "MAIL FROM:<%s>" from);
  let* _ = expect t 250 in
  let rec rcpt = function
    | [] -> Ok ()
    | addr :: rest ->
      send t (Printf.sprintf "RCPT TO:<%s>" addr);
      let* _ = expect t 250 in
      rcpt rest
  in
  let* () = rcpt to_addrs in
  send t "DATA";
  let* _ = expect t 354 in
  let lines = String.split_on_char '\n' data in
  List.iter
    (fun line ->
      let line =
        if String.length line > 0 && line.[0] = '.' then "." ^ line
        else line
      in
      let line =
        if String.length line > 0
           && line.[String.length line - 1] = '\r'
        then String.sub line 0 (String.length line - 1)
        else line
      in
      send t line)
    lines;
  send t ".";
  let* _ = expect t 250 in
  Ok ()

let quit t =
  send t "QUIT";
  let _ = read_response t in
  ()
