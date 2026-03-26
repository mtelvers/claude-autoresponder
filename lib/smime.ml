(** S/MIME signature verification via openssl cms -verify. *)

type result =
  | Verified of { signer_email : string }
  | Not_signed
  | Verification_failed of string

let run_process args =
  let stdout_r, stdout_w = Unix.pipe ~cloexec:true () in
  let stderr_r, stderr_w = Unix.pipe ~cloexec:true () in
  let devnull = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
  let pid =
    Unix.create_process (Array.get args 0) args devnull stdout_w stderr_w
  in
  Unix.close devnull;
  Unix.close stdout_w;
  Unix.close stderr_w;
  let stdout = Net_util.read_all stdout_r in
  let stderr = Net_util.read_all stderr_r in
  let _, status = Unix.waitpid [] pid in
  let exit_code =
    match status with Unix.WEXITED n -> n | _ -> 1
  in
  (exit_code, stdout, stderr)

let find_substring ~needle haystack =
  let nlen = String.length needle in
  let hlen = String.length haystack in
  let rec check i =
    if i + nlen > hlen then None
    else if String.sub haystack i nlen = needle then Some i
    else check (i + 1)
  in
  check 0

let extract_email_after_prefix ~prefix line =
  match find_substring ~needle:prefix line with
  | None -> None
  | Some i ->
    let after =
      String.sub line (i + String.length prefix)
        (String.length line - i - String.length prefix)
    in
    let value =
      match String.index_opt after ',' with
      | Some j -> String.sub after 0 j
      | None -> after
    in
    let v = String.trim value in
    if v <> "" then Some v else None

let extract_signer msg_file =
  let _, stdout, _ =
    run_process
      [| "openssl"; "cms"; "-cmsout"; "-print";
         "-in"; msg_file; "-inform"; "SMIME" |]
  in
  let lines = String.split_on_char '\n' stdout in
  List.find_map
    (fun line ->
      let lc = String.lowercase_ascii (String.trim line) in
      (* openssl prints "emailAddress=addr, CN=..." or "emailAddress: addr" *)
      match extract_email_after_prefix ~prefix:"emailaddress=" lc with
      | Some _ as result -> result
      | None -> extract_email_after_prefix ~prefix:"emailaddress:" lc)
    lines
  |> Option.value ~default:""

let contains ~needle haystack =
  find_substring ~needle haystack |> Option.is_some

let is_smime_signed raw_message =
  let lc = String.lowercase_ascii raw_message in
  contains ~needle:"pkcs7-signature" lc
  || (contains ~needle:"pkcs7-mime" lc && contains ~needle:"signed-data" lc)

let verify_raw_message ~trusted_certs raw_message =
  Eio_unix.run_in_systhread (fun () ->
    if not (is_smime_signed raw_message) then
      Not_signed
    else
      let msg_file = Filename.temp_file "smime_msg_" ".eml" in
      Fun.protect
        ~finally:(fun () -> try Sys.remove msg_file with _ -> ())
        (fun () ->
          let oc = open_out_bin msg_file in
          output_string oc raw_message;
          close_out oc;
          let cert_args =
            List.concat_map
              (fun cert -> [ "-certfile"; cert; "-CAfile"; cert ])
              trusted_certs
          in
          let args =
            Array.of_list
              ([ "openssl"; "cms"; "-verify";
                 "-in"; msg_file;
                 "-inform"; "SMIME";
                 "-purpose"; "any";
                 "-partial_chain" ]
               @ cert_args)
          in
          let exit_code, _, stderr = run_process args in
          match exit_code with
          | 0 ->
            let signer_email = extract_signer msg_file in
            Logs.info (fun m ->
              m "S/MIME signature verified, signer: %s"
                (if signer_email = "" then "<unknown>" else signer_email));
            Verified { signer_email }
          | _ ->
            let msg = String.trim stderr in
            Logs.warn (fun m -> m "S/MIME verification failed: %s" msg);
            Verification_failed msg))

let is_sender_trusted ~trusted_certs ~sender raw_message =
  match verify_raw_message ~trusted_certs raw_message with
  | Verified { signer_email } ->
    let match_ =
      String.lowercase_ascii signer_email = String.lowercase_ascii sender
    in
    if not match_ then
      Logs.warn (fun m ->
        m "S/MIME signer '%s' does not match From: '%s'" signer_email sender);
    match_
  | Not_signed ->
    Logs.warn (fun m -> m "Message from %s is not S/MIME signed" sender);
    false
  | Verification_failed msg ->
    Logs.warn (fun m ->
      m "S/MIME verification failed for %s: %s" sender msg);
    false
