(* Functions for displaying Battleship boards in the terminal. *)

val print_board : Board.t -> bool -> unit
(** [print_board board own] prints [board] with row and column coordinates. If
    [own] is [true], displays the player's own board, including unhit ships and
    treasure chests. Otherwise, displays only information visible to the
    opponent. Does not modify [board]. *)

val print_multiplayer_boards : Board.t -> Board.t -> unit
(** [print_multiplayer_boards own_board opponent_board] displays both boards
    while hiding the opponent's unhit ships. *)

val print_turn_status : bool -> unit
(** [print_turn_status is_own_turn] displays whether it is the player's turn or
    the opponent's turn. *)
