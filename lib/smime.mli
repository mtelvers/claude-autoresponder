(** S/MIME signature verification via openssl cms. *)

type result =
  | Verified of { signer_email : string }
  | Not_signed
  | Verification_failed of string

val verify_raw_message : trusted_certs:string list -> string -> result
(** [verify_raw_message ~trusted_certs raw_message] verifies the S/MIME signature. *)

val is_sender_trusted : trusted_certs:string list -> sender:string -> string -> bool
(** [is_sender_trusted ~trusted_certs ~sender raw_message] checks that the
    message is validly signed and the signer matches [sender]. *)
