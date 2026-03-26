type t = {
  token : string;
  claude_session_id : string option;
  sender : string;
  subject : string;
  created_at : float;
}

type store = {
  sessions : (string, t) Hashtbl.t;
  path : string;
  secret : string;
  session_ttl_s : float;
  rng : Random.State.t;
}

let hmac_sign ~secret data =
  let key = Digestif.SHA256.hmac_string ~key:secret data in
  Digestif.SHA256.to_hex key

let generate_token ~rng ~secret ~sender =
  let uuid = Uuidm.v4_gen rng () in
  let uuid_str = Uuidm.to_string uuid in
  let hmac = hmac_sign ~secret (uuid_str ^ sender) in
  uuid_str ^ "." ^ hmac

let verify_token ~secret ~sender token =
  match String.split_on_char '.' token with
  | [ uuid; provided_hmac ] ->
    let expected = hmac_sign ~secret (uuid ^ sender) in
    (match
       ( Digestif.SHA256.consistent_of_hex_opt expected,
         Digestif.SHA256.consistent_of_hex_opt provided_hmac )
     with
     | Some a, Some b -> Digestif.SHA256.equal a b
     | _ -> false)
  | _ -> false

let verify_token_with_store store ~sender token =
  verify_token ~secret:store.secret ~sender token

(* -- Persistence --------------------------------------------------- *)

let session_to_json (s : t) : Yojson.Basic.t =
  `Assoc
    [
      ("token", `String s.token);
      ( "claude_session_id",
        match s.claude_session_id with
        | Some id -> `String id
        | None -> `Null );
      ("sender", `String s.sender);
      ("subject", `String s.subject);
      ("created_at", `Float s.created_at);
    ]

let session_of_json (json : Yojson.Basic.t) : t =
  let open Yojson.Basic.Util in
  {
    token = json |> member "token" |> to_string;
    claude_session_id =
      (match json |> member "claude_session_id" with
       | `Null -> None
       | j -> Some (to_string j));
    sender = json |> member "sender" |> to_string;
    subject = json |> member "subject" |> to_string;
    created_at = json |> member "created_at" |> to_float;
  }

let save store =
  if store.path <> "" then (
    let entries =
      Hashtbl.fold (fun _ s acc -> session_to_json s :: acc) store.sessions []
    in
    let json = `List entries in
    let data = Yojson.Basic.pretty_to_string json in
    let oc = open_out store.path in
    output_string oc data;
    close_out oc;
    Logs.debug (fun m ->
      m "Saved %d sessions to %s" (Hashtbl.length store.sessions) store.path))

let load ~path ~secret ~session_ttl_s =
  let sessions = Hashtbl.create 16 in
  if Sys.file_exists path then (
    let json = Yojson.Basic.from_file path in
    let entries = Yojson.Basic.Util.to_list json in
    List.iter
      (fun j ->
        let s = session_of_json j in
        Hashtbl.replace sessions s.token s)
      entries;
    Logs.info (fun m ->
      m "Loaded %d sessions from %s" (Hashtbl.length sessions) path))
  else
    Logs.info (fun m -> m "No session file at %s, starting fresh" path);
  { sessions; path; secret; session_ttl_s; rng = Random.State.make_self_init () }

(* -- Session operations -------------------------------------------- *)

let create store ~sender ~subject =
  let token = generate_token ~rng:store.rng ~secret:store.secret ~sender in
  let session =
    {
      token;
      claude_session_id = None;
      sender;
      subject;
      created_at = Unix.gettimeofday ();
    }
  in
  Hashtbl.replace store.sessions token session;
  save store;
  session

let find store token =
  match Hashtbl.find_opt store.sessions token with
  | Some s ->
    let age = Unix.gettimeofday () -. s.created_at in
    if age > store.session_ttl_s then (
      Logs.info (fun m ->
        m "Session %s expired (age=%.0fs, ttl=%.0fs)" token age
          store.session_ttl_s);
      Hashtbl.remove store.sessions token;
      save store;
      None)
    else Some s
  | None -> None

let set_claude_session_id store token id =
  match Hashtbl.find_opt store.sessions token with
  | Some s ->
    Hashtbl.replace store.sessions token { s with claude_session_id = Some id };
    save store
  | None -> ()

let cleanup store =
  let now = Unix.gettimeofday () in
  let to_remove =
    Hashtbl.fold
      (fun token s acc ->
        if now -. s.created_at > store.session_ttl_s then token :: acc
        else acc)
      store.sessions []
  in
  if to_remove <> [] then (
    List.iter (Hashtbl.remove store.sessions) to_remove;
    Logs.info (fun m -> m "Cleaned up %d expired sessions" (List.length to_remove));
    save store)

(* -- Session token markers in emails ------------------------------- *)

let session_prefix = "[Session: "
let inject_session_id ~token body =
  Printf.sprintf "%s\n\n--\n%s%s]" body session_prefix token

let extract_session_id text =
  match String.split_on_char '[' text with
  | [] -> None
  | parts ->
    List.find_map
      (fun part ->
        let candidate = "[" ^ part in
        let prefix_len = String.length session_prefix in
        if String.length candidate >= prefix_len
           && String.sub candidate 0 prefix_len = session_prefix
        then
          let rest =
            String.sub candidate prefix_len
              (String.length candidate - prefix_len)
          in
          match String.index_opt rest ']' with
          | Some i when i > 0 -> Some (String.sub rest 0 i)
          | _ -> None
        else None)
      parts
