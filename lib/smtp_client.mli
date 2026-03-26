(** Minimal SMTP submission client over implicit TLS. *)

type t
(** An SMTP connection. *)

val connect :
  sw:Eio.Switch.t ->
  net:_ Eio.Net.t ->
  host:string ->
  port:int ->
  t

val ehlo : t -> string -> unit
val auth_login : t -> username:string -> password:string -> (unit, string) result
val send_mail : t -> from:string -> to_addrs:string list -> data:string -> (unit, string) result
val quit : t -> unit
