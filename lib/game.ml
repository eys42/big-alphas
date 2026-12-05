(** Game rules and turn management for single-player Battleship. 

  Nuke, radar, and golden-ship rules are active.*)

type player =
  | Human
  | Computer

type t = {
  human_board : Board.t;
  computer_board : Board.t;
  machine : Strategy.t;
  mutable turn : player;
  mutable winner : player option;
  mutable human_nukes : int;
  mutable computer_nukes : int;
  mutable human_radars : int;
  mutable computer_radars : int;
}

(* Provisional board settings. *)
let board_size = 10
let ship_lengths = [ 5; 4; 3; 3; 2 ]

let create ?seed ?human_ships difficulty =
  (* A random number generator for ship placement, treasure chests, and the
     computer's strategy *)
  let rng =
    match seed with
    | Some value -> Random.State.make [| value |]
    | None -> Random.State.make_self_init ()
  in

  let human_ships =
    match human_ships with
    | Some ships -> ships
    | None -> Strategy.place_ships Strategy.Easy rng board_size ship_lengths
  in
  let computer_ships =
    Strategy.place_ships difficulty rng board_size ship_lengths
  in

  (* Both sides get a randomly selected golden ship of the same length. *)
  let golden_length =
    List.nth ship_lengths (Random.State.int rng (List.length ship_lengths))
  in
  let human_ships = Board.assign_golden_ship rng golden_length human_ships in
  let computer_ships =
    Board.assign_golden_ship rng golden_length computer_ships
  in

  (*Initialize the boards*)
  let human_board = Board.init board_size human_ships (Random.State.bits rng) in
  let computer_board =
    Board.init board_size computer_ships (Random.State.bits rng)
  in
  {
    human_board;
    computer_board;
    machine = Strategy.create difficulty rng;
    turn = Human;
    winner = None;
    human_nukes = 0;
    computer_nukes = 0;
    human_radars = 0;
    computer_radars = 0;
  }

let human_board game = game.human_board
let opponent_board game = game.computer_board
let current_player game = game.turn
let winner game = game.winner

(** [has_afloat_ship board] is whether the board contains at least one cell
    belonging to a ship that has not been sunk. A previously hit but not yet
    sunk ship is still afloat. *)
let has_afloat_ship board =
  let size = Board.dim board in
  let rec search row col =
    if row >= size then false
    else if col >= size then search (row + 1) 0
    else
      match Board.cell_at_own board row col with
      | Board.Occupied _ | Board.Revealed (Some _) -> true
      | _ -> search row (col + 1)
  in
  search 0 0

(** Prevent attacks out of turn or after the game has ended. *)
let require_turn game player =
  if game.winner <> None then invalid_arg "Game has already ended";
  if game.turn <> player then invalid_arg "It is not this player's turn"

(** Complete an attack: either record a winner or hand over the turn. *)
let finish_turn game attacker target_board =
  if Board.golden_ship_sunk target_board || not (has_afloat_ship target_board)
  then game.winner <- Some attacker
  else
    game.turn <-
      (match attacker with
      | Human -> Computer
      | Computer -> Human)

let nukes game = function
  | Human -> game.human_nukes
  | Computer -> game.computer_nukes

(** [nukes_found cells] is how many of [cells] are nuke chests that were just
    opened. *)
let nukes_found cells =
  List.length
    (List.filter
       (function
         | Board.Treasure_chest (Board.Nuke, _) -> true
         | _ -> false)
       cells)

(** [add_nukes game player n] gives [player] [n] more nukes. *)
let add_nukes game player n =
  match player with
  | Human -> game.human_nukes <- game.human_nukes + n
  | Computer -> game.computer_nukes <- game.computer_nukes + n

let radars game = function
  | Human -> game.human_radars
  | Computer -> game.computer_radars

(** [radars_found cells] is how many of [cells] are radar chests that were just
    opened. *)
let radars_found cells =
  List.length
    (List.filter
       (function
         | Board.Treasure_chest (Board.Radar, _) -> true
         | _ -> false)
       cells)

(** [add_radars game player n] gives [player] [n] more radars. *)
let add_radars game player n =
  match player with
  | Human -> game.human_radars <- game.human_radars + n
  | Computer -> game.computer_radars <- game.computer_radars + n

let human_strike game row col =
  require_turn game Human;
  if not (Strategy.strikeable game.computer_board row col) then
    invalid_arg "Invalid or previously attacked coordinate";
  let result = Board.strike game.computer_board row col in
  add_nukes game Human (nukes_found [ result ]);
  add_radars game Human (radars_found [ result ]);
  finish_turn game Human game.computer_board;
  result

let machine_strike game =
  require_turn game Computer;
  let row, col = Strategy.choose_shot game.machine game.human_board in
  let result = Board.strike game.human_board row col in
  add_nukes game Computer (nukes_found [ result ]);
  add_radars game Computer (radars_found [ result ]);
  finish_turn game Computer game.human_board;
  ((row, col), result)

(** [blast game attacker target_board row col] spends one of [attacker]'s nukes
    on the 3x3 area centered on [(row, col)] of [target_board], gives [attacker]
    any nukes and radars found in the area, and ends the turn. Requires that
    [attacker] has a nuke. Raises [Invalid_argument], without changing the game,
    if [(row, col)] is out of bounds or the whole area has already been struck.
*)
let blast game attacker target_board row col =
  let results = Board.nuke target_board row col in
  if results = [] then invalid_arg "Nothing left to nuke in that area";
  add_nukes game attacker (nukes_found (List.map snd results) - 1);
  add_radars game attacker (radars_found (List.map snd results));
  finish_turn game attacker target_board;
  results

let human_nuke game row col =
  require_turn game Human;
  if game.human_nukes < 1 then invalid_arg "No nukes available";
  blast game Human game.computer_board row col

(** [scan ~refuse_empty game attacker target_board row col] spends one of
    [attacker]'s radars on the 3x3 area centered on [(row, col)] of
    [target_board], revealing what is there, and ends the turn. Requires that
    [attacker] has a radar and that [(row, col)] is in bounds. If the area has
    nothing left to reveal, it raises [Invalid_argument] without changing the
    game when [refuse_empty] is [true], and otherwise spends the radar anyway.
*)
let scan ~refuse_empty game attacker target_board row col =
  let results = Board.radar target_board row col in
  if refuse_empty && results = [] then
    invalid_arg "Nothing left to reveal in that area";
  add_radars game attacker (-1);
  finish_turn game attacker target_board;
  results

let human_radar game row col =
  require_turn game Human;
  if game.human_radars < 1 then invalid_arg "No radars available";
  scan ~refuse_empty:true game Human game.computer_board row col

type machine_move =
  | Shot of (int * int) * Board.cell
  | Blast of (int * int) * ((int * int) * Board.cell) list
  | Scan of (int * int) * ((int * int) * Board.cell) list

let machine_turn game =
  require_turn game Computer;
  let target =
    if game.computer_nukes > 0 then
      Strategy.choose_nuke game.machine game.human_board
    else None
  in
  match target with
  | Some (row, col) ->
      Blast ((row, col), blast game Computer game.human_board row col)
  | None -> (
      let radar_target =
        if game.computer_radars > 0 then
          Strategy.choose_radar game.machine game.human_board
        else None
      in
      match radar_target with
      | Some (row, col) ->
          Scan
            ( (row, col),
              scan ~refuse_empty:false game Computer game.human_board row col )
      | None ->
          let shot, result = machine_strike game in
          Shot (shot, result))

(** Convert the result of one attack to a message for the CLI.

    NOTE (by Carissa): move to Display.ml???*)
let describe_attack = function
  | Board.Miss -> "Miss!"
  | Board.Occupied (_, true) -> "Hit!"
  | Board.Sunk (_, true) -> "Golden ship sunk!"
  | Board.Sunk _ -> "Ship sunk!"
  | Board.Treasure_chest (Board.Nuke, _) -> "Found a nuke chest!"
  | Board.Treasure_chest (Board.Radar, _) -> "Found a radar chest!"
  | _ -> "Attack completed."

(** What the player asked to do on their turn.

    NOTE (by Carissa): move to Cli.ml??? represents what the user requested
    rather than the result of a game action. *)
type action =
  | Fire of int * int
  | Nuke_at of int * int
  | Radar_at of int * int

(** Display both the human and computer boards.

    NOTE (by Carissa): move to Display.ml??? Unless can delete this because it's
    just a wrapper around Display.print_board *)
let show_boards game =
  print_endline "\nYour board:";
  Display.print_board game.human_board true;
  print_endline "\nComputer's board (ships hidden until hit):";
  Display.print_board game.computer_board false

(** [prompt_attack game] reads an attack in row/column order, [nuke ROW COL] to
    spend a nuke, or [radar ROW COL] to spend a radar. Uses CLI for normal
    commands and help. [None] means the user typed q/quit or closed standard
    input.

    NOTE (by Carissa): lowkey a lot of this falls under to cli.ml *)
let rec prompt_attack game =
  let board = game.computer_board in
  let nukes = game.human_nukes in
  if nukes > 0 then
    Printf.printf "\nYou have %d nuke(s); type 'nuke ROW COL' to use one." nukes;
  let radars = game.human_radars in
  if radars > 0 then
    Printf.printf "\nYou have %d radar(s); type 'radar ROW COL' to use one."
      radars;
  Printf.printf "\nPick where to strike! Enter ROW COL (0-%d), or h for help: "
    (Board.dim board - 1);
  flush stdout;
  match read_line () with
  | exception End_of_file -> None
  | input -> (
      match Cli.parse_command input with
      | Cli.Attack (row, col) when Strategy.strikeable board row col ->
          Some (Fire (row, col))
      | Cli.Attack _ ->
          print_endline "Invalid or previously attacked coordinate.";
          prompt_attack game
      | Cli.Nuke _ when nukes = 0 ->
          print_endline "You have no nukes.";
          prompt_attack game
      | Cli.Nuke (row, col)
        when row < 0 || col < 0
             || row >= Board.dim board
             || col >= Board.dim board ->
          print_endline "Nuke coordinates out of bounds.";
          prompt_attack game
      | Cli.Nuke (row, col) -> Some (Nuke_at (row, col))
      | Cli.Radar _ when radars = 0 ->
          print_endline "You have no radars.";
          prompt_attack game
      | Cli.Radar (row, col)
        when row < 0 || col < 0
             || row >= Board.dim board
             || col >= Board.dim board ->
          print_endline "Radar coordinates out of bounds.";
          prompt_attack game
      | Cli.Radar (row, col) -> Some (Radar_at (row, col))
      | Cli.Show_board ->
          show_boards game;
          prompt_attack game
      | Cli.Help ->
          Cli.print_help ();
          prompt_attack game
      | Cli.Quit -> None
      | Cli.Invalid message ->
          print_endline message;
          prompt_attack game)

(** [describe_blast results] is one line per cell that a nuke struck. NOTE (by
    Carissa): move to Display.ml???*)
let describe_blast results =
  List.iter
    (fun ((row, col), cell) ->
      Printf.printf "  (%d, %d): %s\n" row col (describe_attack cell))
    results

(** [describe_reveal cell] is a short message for what a radar revealed in one
    cell. *)
let describe_reveal = function
  | Board.Revealed None -> "Empty."
  | Board.Revealed (Some _) -> "Ship!"
  | Board.Treasure_chest (Board.Nuke, _) -> "Nuke chest!"
  | Board.Treasure_chest (Board.Radar, _) -> "Radar chest!"
  | _ -> "Revealed."

(** [describe_scan results] is one line per cell that a radar revealed, or a
    single line saying nothing new was revealed. *)
let describe_scan results =
  if results = [] then print_endline "  Nothing new was revealed."
  else
    List.iter
      (fun ((row, col), cell) ->
        Printf.printf "  (%d, %d): %s\n" row col (describe_reveal cell))
      results

(** Game loop for single-player Battleship. One loop iteration processes a turn;
    recursion stops after victory or q. *)
let rec play game =
  match game.winner with
  | Some Human ->
      show_boards game;
      if Board.golden_ship_sunk game.computer_board then
        print_endline "\nYou win! You sank the computer's golden ship!"
      else print_endline "\nYou win! All computer ships have been sunk."
  | Some Computer ->
      show_boards game;
      if Board.golden_ship_sunk game.human_board then
        print_endline "\nComputer wins! Your golden ship was sunk!"
      else print_endline "\nComputer wins! All your ships have been sunk."
  | None -> (
      match game.turn with
      | Human -> (
          show_boards game;
          match prompt_attack game with
          | None -> print_endline "Game exited."
          | Some (Fire (row, col)) ->
              let result = human_strike game row col in
              Printf.printf "You attacked (%d, %d): %s\n" row col
                (describe_attack result);
              play game
          | Some (Nuke_at (row, col)) ->
              (match human_nuke game row col with
              | results ->
                  Printf.printf "You nuked the area around (%d, %d):\n" row col;
                  describe_blast results
              | exception Invalid_argument msg -> print_endline msg);
              play game
          | Some (Radar_at (row, col)) ->
              (match human_radar game row col with
              | results ->
                  Printf.printf "You scanned the area around (%d, %d):\n" row
                    col;
                  describe_scan results
              | exception Invalid_argument msg -> print_endline msg);
              play game)
      | Computer -> (
          match machine_turn game with
          | Shot ((row, col), result) ->
              Printf.printf "Computer attacked (%d, %d): %s\n" row col
                (describe_attack result);
              play game
          | Blast ((row, col), results) ->
              Printf.printf "Computer nuked the area around (%d, %d):\n" row col;
              describe_blast results;
              play game
          | Scan ((row, col), results) ->
              Printf.printf "Computer scanned the area around (%d, %d):\n" row
                col;
              describe_scan results;
              play game))

let run (settings : Cli.settings) =
  match settings.players with
  | 1 -> (
      match Strategy.difficulty_of_string settings.difficulty with
      | Some difficulty -> (
          print_endline "Welcome to Battleship!";
          print_endline
            "Place your ships first. Strike a nuke or radar chest to win that \
             power-up. Your golden ship is marked 🌟. Both golden ships \
             have the same length. Sink the entire enemy golden ship \
             to win!";
          match Cli.read_ship_placements board_size ship_lengths with
          | Some ships -> play (create ~human_ships:ships difficulty)
          | None -> print_endline "Game exited.")
      | None -> invalid_arg "Invalid computer difficulty")
  | 2 -> (
      match settings.multiplayer_mode with
      | Some Cli.Host -> Network.run_two_player Network.Server
      | Some (Cli.Join host_ip) ->
          Network.run_two_player ~host_ip Network.Client
      | None -> invalid_arg "Two-player mode requires --host or --join IP")
  | _ -> invalid_arg "Number of players must be 1 or 2"
