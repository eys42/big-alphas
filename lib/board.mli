(** Representation of and operations on the game world.*)

type direction =
  | North
  | East
  | South
  | West

val string_of_direction : direction -> string
(** [string_of_direction dir] is the lowercase string representing [dir]. *)

val direction_of_string_opt : string -> direction option
(** [direction_of_string_opt str] case-insensitively parses [str] as
    [Some direction] or [None] if not a valid direction. *)

(** [Ship] module for creation and representation of ships in the game. *)
module Ship : sig
  type s

  val create : ?is_golden:bool -> int * int -> direction -> int -> s
  (** [create anchor ?is_golden anchor direction length] creates a new ship with
      the given anchor, orientation, and length. Optional labeled argument
      [is_golden] indicates whether the ship is golden. *)

  val is_golden : s -> bool
  (** Whether a ship is golden. *)

  val json_string_of_ship_list : s list -> string
  (** [json_string_of_ship_list ships] is the JSON string representation of
      [ships]. *)

  val ship_list_of_json_string_opt : string -> s list option
  (** [ship_list_of_json_string_opt str] parses [str] as a JSON string
      representation of [Some ships], or [None] if invalid. *)
end

val assign_golden_ship : Random.State.t -> int -> Ship.s list -> Ship.s list
(** Randomly designate one ship of the given length as golden. *)

type t

type powerup =
  | Nuke
  | Radar
  | Collected (* treasure has already been collected *)

type cell =
  | Empty (* empty cell that has not been revealed *)
  | Hidden (* cell that has not been revealed to the opponent *)
  | Revealed of Ship.s option
    (* cell revealed by radar, carries [None] if empty and [Some ship] if
       occupied *)
  | Occupied of Ship.s * bool
    (* cell occupied by ship, not revealed or hit. boolean indicates whether it
       has been hit *)
  | Sunk of Ship.s * bool
    (* cell occupied by a sunk ship. boolean indicates whether it was the golden
       ship. *)
  | Miss (* cell that has been fired upon but is empty *)
  | Treasure_chest of powerup * bool
(* cell containing a powerup. boolean indicates whether it has been revealed *)

val dim : t -> int
(** [dim board] returns the dimension of the [board]. *)

val init : int -> Ship.s list -> int -> t
(** [init dim ships seed] creates a new [dim]x[dim] game board with the
    specified [ships] and random [seed]. Places one treasure chest containing a
    nuke and one containing a radar. Requires [dim] > 0 and that ships are in
    bounds. NOTE: treasure chest placement is only deterministic with the same
    set of ships. *)

val cell_at_own : t -> int -> int -> cell
(** [cell_at_own board x y] returns the cell at position [(x, y)] on the
    player's own board. Requires [0 <= x < dim board] and [0 <= y < dim board].
*)

val cell_at_opponent : t -> int -> int -> cell
(** [cell_at_opponent board x y] returns the cell at position [(x, y)] on the
    opponent's board, which can be one of
    [Hidden; Hit; Miss; Sunk; Treasure_chest]. Requires [0 <= x < dim board] and
    [0 <= y < dim board]. *)

val strike : t -> int -> int -> cell
(** [strike board x y] strikes the cell at position [(x, y)] on the opponent's
    board. Returns [Miss] if it's empty, [Hit] if the cell contains a ship,
    [Sunk ship] if the ship is sunk, and [Treasure_chest powerup] if the cell
    contains a treasure chest. Requires [0 <= x < dim board] and
    [0 <= y < dim board]. *)

val golden_ship_sunk : t -> bool
(** True only after the entire golden ship has been sunk. *)

val reveal : t -> int -> int -> cell
(** [reveal board x y] reveals the cell at position [(x, y)] on the opponent's
    board. Returns [Revealed None] if it's empty, [Revealed (Some ship)] if the
    cell contains a ship that has not been hit, and [Treasure_chest powerup] if
    the cell contains a treasure chest. Raises [Invalid_argument], without
    changing [board], if the cell has already been revealed or struck (a hit, a
    miss, a sunk ship, or a collected chest). Requires [0 <= x < dim board] and
    [0 <= y < dim board]. *)

val nuke : t -> int -> int -> ((int * int) * cell) list
(** [nuke board x y] blasts the 3x3 area centered on [(x, y)] on the opponent's
    board. It is the same as calling {!strike} on each of the nine cells in
    row-major order, except that cells outside the board and cells that were
    already struck (a hit, a miss, a sunk ship, or a collected chest) are
    skipped. The result lists each cell that was struck with what {!strike}
    returned for it, in the order they were struck. It is [[]] and [board] is
    unchanged if every cell in the area has already been struck. Raises
    [Invalid_argument] if [(x, y)] itself is out of bounds. *)

val radar : t -> int -> int -> ((int * int) * cell) list
(** [radar board x y] scans the 3x3 area centered on [(x, y)] on the opponent's
    board. It is the same as calling {!reveal} on each of the nine cells in
    row-major order, except that cells outside the board and cells that were
    already struck or revealed are skipped, so scanning never changes a hit,
    miss, or sunk ship. The result lists each cell that was revealed with what
    {!reveal} returned for it, in the order they were revealed. It is [[]] and
    [board] is unchanged if every cell in the area has already been struck or
    revealed. Raises [Invalid_argument] if [(x, y)] itself is out of bounds. *)

val json_string_of_board : t -> Ship.s list -> string
(** [json_string_of_board board ships] is the JSON string representation of
    [board] with [ships]. Can only be used on the initial state of a board. *)

val board_of_json_string_opt : string -> t option
(** [board_of_json_string_opt str] parses [str] as a JSON string representation
    of [Some board], or [None] if invalid. Can only be used on the initial state
    of a board. *)
