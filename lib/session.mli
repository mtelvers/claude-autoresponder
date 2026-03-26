(** Session management with HMAC-signed tokens and persistent storage. *)

type t = {
  token : string;
  claude_session_id : string option;
  sender : string;
  subject : string;
  created_at : float;
}

type store
(** Opaque session store. *)

val verify_token : secret:string -> sender:string -> string -> bool
(** [verify_token ~secret ~sender token] checks the HMAC signature. *)

val verify_token_with_store : store -> sender:string -> string -> bool
(** [verify_token_with_store store ~sender token] checks the HMAC signature
    using the store's secret. *)

val load : path:string -> secret:string -> session_ttl_s:float -> store
(** [load ~path ~secret ~session_ttl_s] loads sessions from disk and returns a store. *)

val create : store -> sender:string -> subject:string -> t
(** [create store ~sender ~subject] creates a new session and persists it. *)

val find : store -> string -> t option
(** [find store token] looks up a session, returning [None] if expired or missing. *)

val set_claude_session_id : store -> string -> string -> unit
(** [set_claude_session_id store token id] updates the Claude session ID. *)

val cleanup : store -> unit
(** [cleanup store] removes expired sessions. *)

val inject_session_id : token:string -> string -> string
(** [inject_session_id ~token body] appends a session marker to the email body. *)

val extract_session_id : string -> string option
(** [extract_session_id text] extracts a session token from text. *)
