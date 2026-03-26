(** Minimal IMAP client over TLS using Eio.

    Implements just enough of the protocol for polling:
    LOGIN, SELECT, SEARCH UNSEEN, FETCH, STORE +FLAGS, LOGOUT. *)

type t = {
  flow : Tls_eio.t;
  reader : Eio.Buf_read.t;
  mutable tag_counter : int;
}

(* -- Low-level I/O ------------------------------------------------- *)

let next_tag t =
  t.tag_counter <- t.tag_counter + 1;
  Printf.sprintf "A%04d" t.tag_counter

let mask_login_password line =
  (* Mask password in "TAG LOGIN user pass" lines *)
  match String.split_on_char ' ' line with
  | tag :: "LOGIN" :: user :: _ ->
    Printf.sprintf "%s LOGIN %s ****" tag user
  | _ -> line

let send t line =
  Logs.debug (fun m -> m "C: %s" (mask_login_password line));
  Eio.Flow.copy_string (line ^ "\r\n") (t.flow :> _ Eio.Flow.sink)

let read_line t =
  let line = Net_util.read_line t.reader in
  Logs.debug (fun m -> m "S: %s" line);
  line

(* Read a literal {NNN}\r\n followed by NNN bytes *)
let read_literal t n =
  let data = Eio.Buf_read.take n t.reader in
  data

(* -- Command helpers ----------------------------------------------- *)

type response_status = Ok_resp | No_resp | Bad_resp

let send_command t fmt =
  let tag = next_tag t in
  Printf.ksprintf
    (fun cmd ->
      send t (tag ^ " " ^ cmd);
      (* Collect untagged responses until we see our tag *)
      let rec loop acc =
        let line = read_line t in
        if String.length line > String.length tag + 1
           && String.sub line 0 (String.length tag) = tag
        then
          let rest =
            String.sub line (String.length tag + 1)
              (String.length line - String.length tag - 1)
          in
          let status =
            if String.length rest >= 2 && String.sub rest 0 2 = "OK" then
              Ok_resp
            else if String.length rest >= 2 && String.sub rest 0 2 = "NO"
            then No_resp
            else Bad_resp
          in
          (status, List.rev acc)
        else loop (line :: acc)
      in
      loop [])
    fmt

(* -- Public API ---------------------------------------------------- *)

let connect ~sw ~net ~host ~port =
  let tls_flow = Net_util.tls_connect ~sw ~net ~host ~port in
  let reader =
    Eio.Buf_read.of_flow ~max_size:(10 * 1024 * 1024)
      (tls_flow :> _ Eio.Flow.source)
  in
  let t = { flow = tls_flow; reader; tag_counter = 0 } in
  (* Read server greeting *)
  let _greeting = read_line t in
  t

let login t ~username ~password =
  let status, _ = send_command t "LOGIN %s %s" username password in
  match status with
  | Ok_resp -> Ok ()
  | _ -> Error "LOGIN failed"

let select t mailbox =
  let status, lines = send_command t "SELECT %s" mailbox in
  match status with
  | Ok_resp ->
    let exists =
      List.fold_left
        (fun acc line ->
          match String.split_on_char ' ' line with
          | "*" :: n :: "EXISTS" :: _ ->
            (match int_of_string_opt n with Some v -> v | None -> acc)
          | _ -> acc)
        0 lines
    in
    Ok exists
  | _ -> Error "SELECT failed"

let search_unseen t =
  let status, lines = send_command t "UID SEARCH UNSEEN" in
  match status with
  | Ok_resp ->
    let uids =
      List.fold_left
        (fun acc line ->
          (* Parse "* SEARCH 1 2 3 ..." *)
          if String.length line > 8 && String.sub line 0 8 = "* SEARCH"
          then
            let rest = String.sub line 9 (String.length line - 9) in
            let parts = String.split_on_char ' ' rest in
            List.fold_left
              (fun acc s ->
                match int_of_string_opt (String.trim s) with
                | Some uid -> uid :: acc
                | None -> acc)
              acc parts
          else acc)
        [] lines
    in
    Ok (List.rev uids)
  | _ -> Error "SEARCH failed"

(* Parse a literal size from a line ending with {NNN} *)
let parse_literal_size line =
  match String.rindex_opt line '{' with
  | None -> None
  | Some i ->
    let rest = String.sub line (i + 1) (String.length line - i - 1) in
    (match String.index_opt rest '}' with
     | None -> None
     | Some j ->
       let num_str = String.sub rest 0 j in
       int_of_string_opt num_str)

let fetch_raw t uid =
  let tag = next_tag t in
  send t (Printf.sprintf "%s UID FETCH %d BODY.PEEK[]" tag uid);
  let raw = Buffer.create 4096 in
  let rec loop () =
    let line = read_line t in
    if String.length line > String.length tag + 1
       && String.sub line 0 (String.length tag) = tag
    then
      let rest =
        String.sub line (String.length tag + 1)
          (String.length line - String.length tag - 1)
      in
      if String.length rest >= 2 && String.sub rest 0 2 = "OK" then
        Ok (Buffer.contents raw)
      else Error "FETCH failed"
    else (
      (* Check for literal *)
      (match parse_literal_size line with
       | Some n ->
         let data = read_literal t n in
         Buffer.add_string raw data;
         (* Read the closing ")" line *)
         let _closing = read_line t in
         ()
       | None -> ());
      loop ())
  in
  loop ()

let store_seen t uid =
  let status, _ =
    send_command t "UID STORE %d +FLAGS (\\Seen)" uid
  in
  match status with Ok_resp -> Ok () | _ -> Error "STORE failed"

let logout t =
  let _ = send_command t "LOGOUT" in
  ()
