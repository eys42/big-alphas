(** Game rules and turn management for single-player Battleship.

    Nuke, radar, and golden-ship rules are active. *)

type player =
  | Human
  | Computer

type t
(** The state of one game (includes the two boards, the computer strategy, the
    current turn, and the winner if any). *)

val create :
  ?seed:int -> ?human_ships:Board.Ship.s list -> Strategy.difficulty -> t
(** [create ?seed ?human_ships difficulty] initializes a single-player game,
    with the human playing first. [difficulty] determines the computer's ship
    placement and attack strategy. The default board is 10x10 with ships of
    lengths 5, 4, 3, 3, and 2. [seed] allows reproducible initialization.

    Exactly one ship is randomly marked golden per player, with the same ship
    length on both sides. The golden ship is visible on its owner's board;
    sinking all of its segments wins immediately, even if other ships remain.
    Players can't choose which ship becomes golden.

    Treasure chests are present. Striking a nuke chest gives that player a nuke
    (see {!nukes}), and striking a radar chest gives a radar (see {!radars}).

    NOTE (by carissa) Human ships r automatically placed unless [human_ships] is
    supplied. [run] now gets manual placements from the CLI. *)

val human_board : t -> Board.t
(** [human_board game] returns the human's board*)

val opponent_board : t -> Board.t
(** [opponent_board game] returns the computer's board (for now in single player
    mode)*)

val current_player : t -> player
(** [current_player game] returns whose turn it is. After the game ends, it
    stays on the winning player. *)

val winner : t -> player option
(** [winner game] is [Some Human] if the human sinks all computer ships or
    sinks the computer's golden ship, [Some Computer] if the computer sinks all
    human ships or sinks the human's golden ship, and [None] otherwise. *)

val human_strike : t -> int -> int -> Board.cell
(** [human_strike game row col] attacks the computer at [(row, col)] and returns
    the result. It also updates the turn or winner accordingly.

    Raises [Invalid_argument] for invalid/repeated attacks, wrong turns, or
    finished games. *)

val machine_strike : t -> (int * int) * Board.cell
(** [machine_strike game] performs a computer attack and returns its coordinates
    and result. Updates the turn or winner accordingly.

    Raises [Invalid_argument] if it is not the computer's turn or the game has
    ended. *)

val nukes : t -> player -> int
(** [nukes game player] is how many nukes [player] holds. Both players start
    with none. *)

val human_nuke : t -> int -> int -> ((int * int) * Board.cell) list
(** [human_nuke game row col] spends one of the human's nukes on the 3x3 area
    centered on [(row, col)] of the computer's board, as {!Board.nuke} does, and
    returns what it struck. The blast takes the human's turn. Any nukes and
    radars found in the area are added to the human's.

    Raises [Invalid_argument], without changing the game, if the human has no
    nuke, [(row, col)] is out of bounds, every cell of the area has already been
    struck, it is not the human's turn, or the game has ended. *)

val radars : t -> player -> int
(** [radars game player] is how many radars [player] holds. Both players start
    with none. *)

val human_radar : t -> int -> int -> ((int * int) * Board.cell) list
(** [human_radar game row col] spends one of the human's radars on the 3x3 area
    centered on [(row, col)] of the computer's board, as {!Board.radar} does,
    and returns what it revealed. The scan takes the human's turn. It reveals
    chests but does not collect them, so no power-ups are gained.

    Raises [Invalid_argument], without changing the game, if the human has no
    radar, [(row, col)] is out of bounds, every cell of the area has already
    been struck or revealed, it is not the human's turn, or the game has ended.
*)

(** What the computer did on its turn. *)
type machine_move =
  | Shot of (int * int) * Board.cell
      (** A single shot at the given coordinates, and its result. *)
  | Blast of (int * int) * ((int * int) * Board.cell) list
      (** A nuke centered at the given coordinates, and what it struck. *)
  | Scan of (int * int) * ((int * int) * Board.cell) list
      (** A radar centered at the given coordinates, and what it revealed, which
          is empty if the area was already fully revealed. *)

val machine_turn : t -> machine_move
(** [machine_turn game] plays the computer's turn. If it holds a nuke and its
    strategy picks an area for it (see {!Strategy.choose_nuke}), it uses the
    nuke on the human's board. Otherwise, if it holds a radar and its strategy
    picks an area for it (see {!Strategy.choose_radar}), it uses the radar on
    the human's board. Otherwise it fires one shot as {!machine_strike} does. A
    radar may land on an area that is already fully revealed; it is still spent,
    and the [Scan] result is empty. Updates the turn or winner accordingly.

    Raises [Invalid_argument] if it is not the computer's turn or the game has
    ended. *)

val run : Cli.settings -> unit
(** [run settings] starts a Battleship game according to the given settings.

    In single-player mode, the human plays against the computer and places their
    ships through the CLI.

    In two-player mode, the game starts a networked multiplayer session as
    either host or client, based on [settings.multiplayer_mode]. *)
