(** Minimal IMAP client over TLS using Eio. *)

type t
(** An IMAP connection. *)

val connect :
  sw:Eio.Switch.t ->
  net:_ Eio.Net.t ->
  host:string ->
  port:int ->
  t

val login : t -> username:string -> password:string -> (unit, string) result
val select : t -> string -> (int, string) result
val search_unseen : t -> (int list, string) result
val fetch_raw : t -> int -> (string, string) result
val store_seen : t -> int -> (unit, string) result
val logout : t -> unit
