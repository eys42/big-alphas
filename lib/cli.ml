(* Parses and validates command-line arguments for the number of players,
   machine difficulty, and takes input keys from user to do game updates for
   each turn. *)

open BatOptParse

type multiplayer_mode =
  | Host
  | Join of string

type settings = {
  players : int;
  difficulty : string;
  multiplayer_mode : multiplayer_mode option;
}

(** [parse_args ()] reads and validates the command-line arguments, including
    multiplayer host and join options. *)
let parse_args () =
  let parser =
    OptParser.make
      ~usage:"%prog --players NUMBER [--difficulty LEVEL] [--host | --join IP]"
      ~description:"Play Battleship with power-ups and golden ships." ()
  in

  let players = StdOpt.str_option ~metavar:"NUMBER" () in
  let difficulty = StdOpt.str_option ~metavar:"LEVEL" () in
  let host = StdOpt.store_true () in
  let join = StdOpt.str_option ~metavar:"IP" () in

  OptParser.add parser ~long_name:"players"
    ~help:"number of human players: 1 or 2" players;

  OptParser.add parser ~long_name:"difficulty"
    ~help:"machine difficulty: easy, medium, or hard" difficulty;

  OptParser.add parser ~long_name:"host" ~help:"host a two-player network game"
    host;

  OptParser.add parser ~long_name:"join"
    ~help:"join a two-player game using the host's IP address" join;

  let fail message =
    OptParser.error parser message;
    exit 1
  in

  let positional = OptParser.parse_argv parser in
  if positional <> [] then fail "Unexpected positional arguments";

  let players_value =
    match Opt.opt players with
    | Some "1" -> 1
    | Some "2" -> 2
    | Some _ -> fail "--players must be 1 or 2"
    | None -> fail "Missing --players NUMBER"
  in

  let difficulty_value =
    match Opt.opt difficulty with
    | Some "easy" -> "easy"
    | Some "medium" -> "medium"
    | Some "hard" -> "hard"
    | Some _ -> fail "--difficulty must be easy, medium, or hard"
    | None when players_value = 2 -> "easy"
    | None -> fail "Missing --difficulty LEVEL"
  in

  let multiplayer_mode =
    match (Opt.get host, Opt.opt join) with
    | true, Some _ -> fail "Cannot use --host and --join together"
    | true, None -> Some Host
    | false, Some ip when String.trim ip <> "" -> Some (Join ip)
    | false, Some _ -> fail "--join requires a valid host IP"
    | false, None -> None
  in

  (match (players_value, multiplayer_mode) with
  | 1, Some _ -> fail "Multiplayer options require --players 2"
  | 2, None -> fail "Two-player mode requires --host or --join IP"
  | _ -> ());

  { players = players_value; difficulty = difficulty_value; multiplayer_mode }

(** Represents the possible commands entered by a player. *)
type command =
  | Attack of int * int
  | Show_board
  | Help
  | Quit
  | Invalid of string
  | Nuke of int * int
  | Radar of int * int

(** [parse_command input] interprets the player's command. *)
let parse_command input =
  let words =
    String.lowercase_ascii (String.trim input)
    |> String.split_on_char ' '
    |> List.filter (fun word -> word <> "")
  in

  let parse_coordinates row col =
    match (int_of_string_opt row, int_of_string_opt col) with
    | Some r, Some c -> Attack (r, c)
    | _ -> Invalid "Coordinates must be integers (e.g., 3 5)."
  in

  match words with
  | [ "q" ] | [ "quit" ] -> Quit
  | [ "h" ] | [ "help" ] | [ "?" ] -> Help
  | [ "b" ] | [ "board" ] -> Show_board
  | [ "nuke"; row; col ] -> (
      match (int_of_string_opt row, int_of_string_opt col) with
      | Some r, Some c -> Nuke (r, c)
      | _ -> Invalid "Invalid nuke coordinates.")
  | "nuke" :: _ -> Invalid "Use: nuke ROW COL"
  | [ "radar"; row; col ] -> (
      match (int_of_string_opt row, int_of_string_opt col) with
      | Some r, Some c -> Radar (r, c)
      | _ -> Invalid "Invalid radar coordinates.")
  | "radar" :: _ -> Invalid "Use: radar ROW COL"
  | [ row; col ] -> parse_coordinates row col
  | [ "s"; row; col ] | [ "strike"; row; col ] -> parse_coordinates row col
  | _ -> Invalid "Invalid command. Enter h for help."

(** [print_help ()] displays the available commands during gameplay. *)
let print_help () =
  print_endline "\nBattleship Commands:";
  print_endline "  ROW COL    Attack a coordinate (e.g., 3 5)";
  print_endline "  s ROW COL  Attack a coordinate (e.g., s 3 5)";
  print_endline "  b             Display the boards";
  print_endline "  h             Display available commands";
  print_endline "  q             Quit the game";
  print_endline "  nuke ROW COL  Use a nuke power-up";
  print_endline "  radar ROW COL Use a radar power-up"

(** [print_multiplayer_help ()] displays commands and instructions specific to
    networked multiplayer. *)
let print_multiplayer_help () =
  print_endline "\n========== MULTIPLAYER ==========";
  print_endline "You are playing against another human player.";
  print_endline "Your ships are hidden from your opponent.";
  print_endline "Players take turns attacking each other's boards.";
  print_endline "You can only attack when it is your turn.";
  print_help ()

(** [read_command ()] reads the player's input and returns the corresponding
    command. If the input stream closes, the game quits. *)
let read_command () =
  print_string "\nEnter ROW COL, or h for help: ";
  flush stdout;
  match read_line () with
  | input -> parse_command input
  | exception End_of_file -> Quit

(** [ship_cells row col direction length] returns the coordinates occupied by a
    ship, starting at [(row, col)]. *)
let ship_cells row col direction length =
  List.init length (fun i ->
      match direction with
      | Board.North -> (row - i, col)
      | Board.East -> (row, col + i)
      | Board.South -> (row + i, col)
      | Board.West -> (row, col - i))

(** [valid_placement occupied size cells] checks whether all ship cells are
    within the board and do not overlap previously placed ships. *)
let valid_placement occupied size cells =
  List.for_all
    (fun (row, col) ->
      col >= 0 && col < size && row >= 0 && row < size
      && not occupied.(row).(col))
    cells

(** [print_waiting ()] tells the player that the game is waiting for an action
    from the network opponent. *)
let print_waiting () =
  print_endline "\nWaiting for opponent...";
  print_endline "You cannot make a move until it is your turn."

(** [read_ship_placements size lengths] prompts the player to place each ship
    manually. Invalid placements are rejected and retried. Returns [None] if the
    player quits. *)
let read_ship_placements size lengths =
  let occupied = Array.make_matrix size size false in

  print_endline "\nManual ship placement";
  Printf.printf "Board coordinates range from 0 to %d.\n" (size - 1);
  print_endline "Enter: ROW COLUMN DIRECTION";
  print_endline "Directions: n (north), e (east), s (south), w (west)";
  print_endline
    "Example: 3 5 e. This places a ship at row 3, column 5, facing East.";
  print_endline "Enter q to quit.";

  let rec place remaining placed =
    match remaining with
    | [] ->
        print_endline "\nAll ships placed successfully!";
        Some (List.rev placed)
    | length :: rest -> (
        Printf.printf "\nPlace ship of length %d: " length;
        flush stdout;

        let input =
          match read_line () with
          | line -> Some line
          | exception End_of_file -> None
        in

        match input with
        | None -> None
        | Some input -> (
            let words =
              String.lowercase_ascii (String.trim input)
              |> String.split_on_char ' '
              |> List.filter (fun word -> word <> "")
            in

            match words with
            | [ "q" ] | [ "quit" ] -> None
            | [ row; col; direction ] -> (
                match
                  ( int_of_string_opt row,
                    int_of_string_opt col,
                    Board.direction_of_string_opt direction )
                with
                | Some row, Some col, Some d ->
                    let cells = ship_cells row col d length in
                    if valid_placement occupied size cells then (
                      List.iter
                        (fun (row, col) -> occupied.(row).(col) <- true)
                        cells;

                      let ship = Board.Ship.create (row, col) d length in

                      print_endline "Ship placed successfully!";
                      place rest (ship :: placed))
                    else (
                      print_endline
                        "Invalid placement: ship is out of bounds or overlaps \
                         another ship.";
                      place remaining placed)
                | _ ->
                    print_endline
                      "Invalid input. Use ROW COLUMN DIRECTION (e.g., 3 5 e).";
                    place remaining placed)
            | _ ->
                print_endline
                  "Invalid input. Use ROW COLUMN DIRECTION (e.g., 3 5 e).";
                place remaining placed))
  in

  place lengths []
