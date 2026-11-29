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

val run_two_player : player_type -> unit
(** [run_two_player player] runs the two player game as [Server] or [Client].
    NOTE: probably need an argument for the address later on. *)

(* Model for networking: One player starts 2-player mode with “host”/“server”
   CLI flag with a port at which it is discoverable. Then, a second player can
   also start 2-player mode with “guest”/“client” CLI flag with the IP:port of
   the host process to join the game. Joining the game establishes a full-duplex
   TCP connection.

   Both players must make manual ship placements (using
   [Cli.read_ship_placements] ??). The guest’s ship placements will be
   serialized into text format and sent to the host. With both players’ ship
   placements, the host is responsible for the initialization of game state
   (since it relies on RNG so game state should only be generated once). The
   full game state is then serialized into text format and sent back to the
   guest. At this point, both host and guest have identical copies of the full
   game state on their ends.

   Then, turn-based gameplay can begin: On each turn, the player whose turn it
   is will enter an action into stdin (using [Game.prompt_attack]??). It should
   be verified that it is a valid action. Then, on the player’s own end, the
   game state is mutated accordingly, and information displayed about the result
   of the action. Then, the player is waiting for a response from the opponent.
   Then, only a description of the action should be sent over the network
   connection to the opponent. (Note: I think this should avoid any race
   conditions because the action is only communicated to the opponent AFTER the
   player becomes ready to receive a response from the opponent) The opponent
   receives the action taken by the player whose turn it is, mutate their game
   state accordingly, display information about the result of the action. Then,
   it becomes the opponent’s turn.

   When a player is waiting for a response from their opponent, some kind of
   “waiting text” should be displayed on their interface. Furthermore, any text
   entered into stdin should be ignored. Receiving the opponent’s action
   resolves a promise which triggers mutation of the game state, display of
   information about the result of the action, and changing the turn.*)
