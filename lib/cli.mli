(** Command-line configuration for Battleship. *)

(** Represents the multiplayer connection mode. *)
type multiplayer_mode =
  | Host  (** Start a multiplayer game as the server. *)
  | Join of string
      (** Connect to a multiplayer game using the host's IP address. *)

type settings = {
  players : int;  (** The number of human players, either [1] or [2]. *)
  difficulty : string;
      (** The computer difficulty: ["easy"], ["medium"], or ["hard"]. Ignored
          when [players] is [2]. *)
  multiplayer_mode : multiplayer_mode option;
      (** [None] for single-player, [Some Host] for hosting, or [Some (Join ip)]
          for joining a network game. *)
}
(** Settings for single-player and multiplayer gameplay. *)

val parse_args : unit -> settings
(** [parse_args ()] parses and validates the command-line settings, including
    multiplayer connection options. *)

(** Represents the possible commands entered by a player during the game. *)
type command =
  | Attack of int * int  (** Attack the given row and column. *)
  | Show_board  (** Display the current boards. *)
  | Help  (** Display the available commands. *)
  | Quit  (** Exit the game. *)
  | Invalid of string
      (** An invalid command with an explanatory error message. *)
  | Nuke of int * int  (** Use a nuke at the given row and column. *)
  | Radar of int * int  (** Use a radar at the given row and column. *)

val parse_command : string -> command
(** [parse_command input] converts a string into a game command. Supports
    coordinate attacks, nukes, radars, board display, help, and quitting.
    Coordinates are entered as row, then column. Does not modify the game state.
*)

val print_help : unit -> unit
(** [print_help ()] displays the available commands and their usage. *)

val print_multiplayer_help : unit -> unit
(** [print_multiplayer_help ()] displays multiplayer instructions and the
    available gameplay commands. *)

val read_command : unit -> command
(** [read_command ()] reads a line of input from the player and returns the
    corresponding command. Returns [Quit] if the input stream ends. *)

val ship_cells : int -> int -> Board.direction -> int -> (int * int) list
(** [ship_cells row col direction length] returns the (row, column) coordinates
    occupied by a ship with the given starting position, direction, and length.
*)

val valid_placement : bool array array -> int -> (int * int) list -> bool
(** [valid_placement occupied size cells] checks whether a ship fits within the
    board without overlapping previously placed ships. *)

val print_waiting : unit -> unit
(** [print_waiting ()] informs the player that they are waiting for their
    opponent's move. *)

val read_ship_placements : int -> int list -> Board.Ship.s list option
(** [read_ship_placements size lengths] interactively places ships of the
    specified lengths using row, column, and direction. Returns the ships or
    [None] if the player quits or input ends. *)
