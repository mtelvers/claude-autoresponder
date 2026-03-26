type imap = {
  host : string;
  port : int;
  username : string;
  password : string;
  mailbox : string;
  poll_interval_s : float;
}

type smtp = {
  host : string;
  port : int;
  username : string;
  password : string;
}

type claude = {
  docker_image : string;
  work_dir : string;
  claude_dir : string;
  docker_args : string list;
  extra_args : string list;
}

type t = {
  imap : imap;
  smtp : smtp;
  claude : claude;
  hmac_secret : string;
  allowed_senders : string list;
  reply_from : string;
  session_file : string;
  trusted_certs : string list;
  require_smime : bool;
  session_ttl_s : float;
}

let opt_string json field ~default =
  try Yojson.Basic.Util.(json |> member field |> to_string)
  with Yojson.Basic.Util.Type_error _ | Not_found -> default

let opt_int json field ~default =
  try Yojson.Basic.Util.(json |> member field |> to_int)
  with Yojson.Basic.Util.Type_error _ | Not_found -> default

let opt_float json field ~default =
  try Yojson.Basic.Util.(json |> member field |> to_float)
  with Yojson.Basic.Util.Type_error _ | Not_found -> default

let opt_bool json field ~default =
  try Yojson.Basic.Util.(json |> member field |> to_bool)
  with Yojson.Basic.Util.Type_error _ | Not_found -> default

let opt_string_list json field =
  try Yojson.Basic.Util.(json |> member field |> to_list |> List.map to_string)
  with Yojson.Basic.Util.Type_error _ | Not_found -> []

let of_json json =
  let open Yojson.Basic.Util in
  let imap_j = json |> member "imap" in
  let smtp_j = json |> member "smtp" in
  let claude_j = json |> member "claude" in
  let imap =
    {
      host = imap_j |> member "host" |> to_string;
      port = opt_int imap_j "port" ~default:993;
      username = imap_j |> member "username" |> to_string;
      password = imap_j |> member "password" |> to_string;
      mailbox = opt_string imap_j "mailbox" ~default:"INBOX";
      poll_interval_s = opt_float imap_j "poll_interval_s" ~default:30.0;
    }
  in
  let smtp =
    {
      host = smtp_j |> member "host" |> to_string;
      port = opt_int smtp_j "port" ~default:465;
      username = smtp_j |> member "username" |> to_string;
      password = smtp_j |> member "password" |> to_string;
    }
  in
  let claude =
    {
      docker_image = opt_string claude_j "docker_image" ~default:"bot";
      work_dir = opt_string claude_j "work_dir" ~default:".";
      claude_dir =
        opt_string claude_j "claude_dir"
          ~default:(Filename.concat (Sys.getenv "HOME") ".claude");
      docker_args = opt_string_list claude_j "docker_args";
      extra_args = opt_string_list claude_j "extra_args";
    }
  in
  {
    imap;
    smtp;
    claude;
    hmac_secret = json |> member "hmac_secret" |> to_string;
    allowed_senders = json |> member "allowed_senders" |> to_list |> List.map to_string;
    reply_from = json |> member "reply_from" |> to_string;
    session_file = opt_string json "session_file" ~default:"sessions.json";
    trusted_certs = opt_string_list json "trusted_certs";
    require_smime = opt_bool json "require_smime" ~default:true;
    session_ttl_s = opt_float json "session_ttl_s" ~default:86400.0;
  }

let load path =
  let json = Yojson.Basic.from_file path in
  of_json json
