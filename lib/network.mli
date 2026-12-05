(** Networked implementation of two-player Battleship. *)

type player_type =
  | Server
  | Client

val sockaddr_of_ip_port : string -> int -> Unix.sockaddr
(** [sockaddr_of_ip_Port ip port] is a socket address at [port] of IPv4 or IPv6
    address [ip] (i.e. [ip:port]). *)

val server : Unix.sockaddr -> unit Lwt.t
(** [server addr] hosts a server at [addr]. *)

val client : Unix.sockaddr -> unit Lwt.t
(** [client addr] connects to a server hosted at [addr]. *)

val run_two_player : ?host_ip:string -> player_type -> unit
(** [run_two_player ?host_ip player] runs the two player game as [Server] or
    [Client] with [host_ip]. *)
