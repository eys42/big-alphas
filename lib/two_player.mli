(** Rules and state for networked two-player Battleship, seen from one player's
    side of the connection. Both players hold a full copy of both boards, so the
    same sequence of actions applied on each side keeps the two copies
    identical. *)

(** Which player did something, from the point of view of this process. *)
type side =
  | Me
  | Opponent

(** What a player does on their turn, and what is sent over the connection. *)
type action =
  | Fire of int * int  (** Strike the given row and column. *)
  | Nuke_at of int * int
      (** Spend a nuke on the 3x3 area centered on the given row and column. *)
  | Radar_at of int * int
      (** Spend a radar on the 3x3 area centered on the given row and column. *)
  | Leave  (** Leave the game. Only ever sent, never applied. *)

(** What an attack did. *)
type outcome =
  | Struck of Board.cell  (** The result of a single strike. *)
  | Blasted of ((int * int) * Board.cell) list
      (** The cells a nuke struck, with the result for each. *)
  | Scanned of ((int * int) * Board.cell) list
      (** The cells a radar revealed, with what each held. *)

type t
(** The state of one player's copy of a game: both boards, whose turn it is, the
    winner if any, and each player's nukes and radars. *)

val create : starts:bool -> Board.t -> Board.t -> t
(** [create ~starts my_board opponent_board] is a new game where [my_board]
    holds this player's ships and [opponent_board] holds the opponent's, both in
    their initial state. [starts] is whether this player has the first turn, and
    both players start with no nukes and no radars. *)

val my_board : t -> Board.t
(** [my_board game] is this player's own board. *)

val opponent_board : t -> Board.t
(** [opponent_board game] is the opponent's board. *)

val turn : t -> side
(** [turn game] is whose turn it is. After the game ends, it stays on the
    winner. *)

val winner : t -> side option
(** [winner game] is [Some Me] if all of the opponent's ships have sunk,
    [Some Opponent] if all of this player's have, and [None] otherwise. *)

val nukes : t -> side -> int
(** [nukes game side] is how many nukes [side] holds. *)

val radars : t -> side -> int
(** [radars game side] is how many radars [side] holds. *)

val apply : t -> side -> action -> outcome
(** [apply game attacker action] carries out [action] by [attacker]: [Me]
    strikes the opponent's board and [Opponent] strikes this player's board.
    Opening a nuke chest gives [attacker] a nuke, and a nuke attack spends one.
    Opening a radar chest gives [attacker] a radar, and a radar scan spends one:
    it reveals the area as {!Board.radar} does, without striking it. It then
    records a winner or passes the turn.

    Raises [Invalid_argument], without changing [game], if the game has ended,
    it is not [attacker]'s turn, a strike is out of bounds or repeats an earlier
    one, [attacker] has no nuke, every cell of a nuke's area has already been
    struck, a nuke's center is out of bounds, [attacker] has no radar, every
    cell of a radar's area has already been struck or revealed, a radar's center
    is out of bounds, or [action] is [Leave]. *)

val encode : action -> string
(** [encode action] is [action] as one line of text, without a newline. *)

val decode : string -> action option
(** [decode line] is [Some action] if [line] is a line produced by {!encode},
    and [None] otherwise. *)

val describe_cell : Board.cell -> string
(** [describe_cell cell] is a short message for the result of one strike. *)

val describe : string -> action -> outcome -> string
(** [describe who action outcome] is the message to show for [who] carrying out
    [action] with result [outcome]. It may span several lines, with no trailing
    newline. Raises [Invalid_argument] if [outcome] is not the kind of result
    [action] gives. *)
