(** Application configuration loaded from JSON. *)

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

val load : string -> t
(** [load path] reads and parses a JSON config file. *)
