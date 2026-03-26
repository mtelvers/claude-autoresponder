(** Shared networking helpers for IMAP and SMTP clients. *)

let tls_connect ~sw ~net ~host ~port =
  let addr =
    let addrs =
      Eio.Net.getaddrinfo_stream net host ~service:(string_of_int port)
    in
    match addrs with
    | [] -> failwith (Printf.sprintf "Cannot resolve %s:%d" host port)
    | addr :: _ -> addr
  in
  let tcp_flow = Eio.Net.connect ~sw net addr in
  let authenticator =
    match Ca_certs.authenticator () with
    | Ok a -> a
    | Error (`Msg msg) -> failwith ("CA certs error: " ^ msg)
  in
  let tls_config =
    match
      Tls.Config.client ~authenticator
        ~peer_name:
          (Domain_name.of_string_exn host |> Domain_name.host_exn)
        ()
    with
    | Ok c -> c
    | Error (`Msg msg) -> failwith ("TLS config error: " ^ msg)
  in
  Tls_eio.client_of_flow tls_config tcp_flow

let read_line (reader : Eio.Buf_read.t) =
  Eio.Buf_read.line reader

let read_all fd =
  let ic = Unix.in_channel_of_descr fd in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
    let buf = Buffer.create 256 in
    let rec loop () =
      match input_line ic with
      | line ->
        Buffer.add_string buf line;
        Buffer.add_char buf '\n';
        loop ()
      | exception End_of_file ->
        Buffer.contents buf
    in
    loop ())
