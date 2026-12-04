open OUnit2
open Big_alphas

(** [capture_output f] captures anything printed to stdout by [f]. *)
let capture_output f =
  let filename = Filename.temp_file "display_test" ".txt" in
  let original_stdout = Unix.dup Unix.stdout in
  let output_fd =
    Unix.openfile filename [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600
  in
  flush stdout;
  Unix.dup2 output_fd Unix.stdout;
  Unix.close output_fd;
  (try
     f ();
     flush stdout;
     Unix.dup2 original_stdout Unix.stdout;
     Unix.close original_stdout
   with e ->
     flush stdout;
     Unix.dup2 original_stdout Unix.stdout;
     Unix.close original_stdout;
     raise e);
  let input = open_in filename in
  let result = really_input_string input (in_channel_length input) in
  close_in input;
  Sys.remove filename;
  result

(** [contains output symbol] checks whether [symbol] appears in [output]. *)
let contains output symbol =
  try
    ignore (Str.search_forward (Str.regexp_string symbol) output 0);
    true
  with Not_found -> false

(** [count_occurrences output symbol] counts occurrences of [symbol]. *)
let count_occurrences output symbol =
  let rec count position total =
    try
      let index =
        Str.search_forward (Str.regexp_string symbol) output position
      in
      count (index + String.length symbol) (total + 1)
    with Not_found -> total
  in
  count 0 0

(** [make_board ()] creates a small board with one ship. *)
let make_board () =
  let ship = Board.Ship.create (0, 0) Board.East 2 in
  (Board.init 5 [ ship ] 17, ship)

(** Tests for board display. *)

let test_prints_coordinates _ =
  let board = Board.init 3 [] 17 in
  let output = capture_output (fun () -> Display.print_board board true) in
  assert_bool "should print column coordinates" (String.length output > 0);
  assert_bool "should print row coordinates" (contains output "0")

let test_own_board_shows_unhit_ship _ =
  let board, _ = make_board () in
  let output = capture_output (fun () -> Display.print_board board true) in
  assert_bool "own board should show ship emoji" (contains output "🚢")

let test_west_ship_displays_on_same_row _ =
  let ship = Board.Ship.create (1, 1) Board.West 2 in
  let board = Board.init 5 [ ship ] 17 in
  let output = capture_output (fun () -> Display.print_board board true) in
  let rows = String.split_on_char '\n' output in
  let row = List.nth rows 2 in
  assert_equal 2 (count_occurrences row "🚢")

let test_opponent_board_hides_unhit_ship _ =
  let board, _ = make_board () in
  let output = capture_output (fun () -> Display.print_board board false) in
  assert_bool "opponent board should hide unhit ships"
    (not (contains output "🚢"))

let test_hit_ship _ =
  let board, _ = make_board () in
  ignore (Board.strike board 0 0);
  let output = capture_output (fun () -> Display.print_board board true) in
  assert_bool "hit ship should display fire emoji" (contains output "🔥")

let test_miss _ =
  let board = Board.init 5 [] 17 in
  let rec find row col =
    match Board.cell_at_own board row col with
    | Board.Empty -> (row, col)
    | _ when col < 4 -> find row (col + 1)
    | _ -> find (row + 1) 0
  in
  let row, col = find 0 0 in
  ignore (Board.strike board row col);
  let output = capture_output (fun () -> Display.print_board board false) in
  assert_bool "miss should display cross emoji" (contains output "❌")

let test_revealed_empty_cell _ =
  let board = Board.init 5 [] 17 in
  let rec find row col =
    match Board.cell_at_own board row col with
    | Board.Empty -> (row, col)
    | _ when col < 4 -> find row (col + 1)
    | _ -> find (row + 1) 0
  in
  let row, col = find 0 0 in
  ignore (Board.reveal board row col);
  let output = capture_output (fun () -> Display.print_board board false) in
  assert_bool "revealed empty cell should display radar emoji"
    (contains output "🔍")

let test_sunk_regular_ship _ =
  let ship = Board.Ship.create (0, 0) Board.East 2 in
  let board = Board.init 5 [ ship ] 17 in
  ignore (Board.strike board 0 0);
  ignore (Board.strike board 0 1);
  let output = capture_output (fun () -> Display.print_board board true) in
  assert_bool "sunk regular ship should display skull emoji"
    (contains output "💀")

let test_sunk_golden_ship _ =
  let ship = Board.Ship.create ~is_golden:true (0, 0) Board.East 2 in
  let board = Board.init 5 [ ship ] 17 in
  ignore (Board.strike board 0 0);
  ignore (Board.strike board 0 1);
  let output = capture_output (fun () -> Display.print_board board true) in
  assert_bool "sunk golden ship should display trophy emoji"
    (contains output "🏆")

let test_collected_treasure _ =
  let board = Board.init 5 [] 17 in
  let rec find row col =
    match Board.cell_at_own board row col with
    | Board.Treasure_chest _ -> (row, col)
    | _ when col < 4 -> find row (col + 1)
    | _ -> find (row + 1) 0
  in
  let row, col = find 0 0 in
  ignore (Board.strike board row col);
  let output = capture_output (fun () -> Display.print_board board true) in
  assert_bool "collected treasure should display check emoji"
    (contains output "✅")

let test_empty_cells_display_dots _ =
  let board = Board.init 3 [] 17 in
  let output = capture_output (fun () -> Display.print_board board false) in
  assert_bool "hidden cells should display dots" (String.contains output '.');
  assert_bool "water emoji should no longer appear" (not (contains output "🌊"))

let test_display_uses_ansi_colors _ =
  let board, _ = make_board () in
  let output = capture_output (fun () -> Display.print_board board true) in
  assert_bool "board should contain ANSI color codes" (contains output "\027[");
  assert_bool "ANSI colors should be reset" (contains output "\027[0m")

let display_tests =
  "Display.print_board"
  >::: [
         "prints coordinates" >:: test_prints_coordinates;
         "own board shows unhit ship" >:: test_own_board_shows_unhit_ship;
         "west ship displays on same row"
         >:: test_west_ship_displays_on_same_row;
         "opponent board hides unhit ship"
         >:: test_opponent_board_hides_unhit_ship;
         "hit ship" >:: test_hit_ship;
         "miss" >:: test_miss;
         "revealed empty cell" >:: test_revealed_empty_cell;
         "sunk regular ship" >:: test_sunk_regular_ship;
         "sunk golden ship" >:: test_sunk_golden_ship;
         "collected treasure" >:: test_collected_treasure;
         "empty cells display dots" >:: test_empty_cells_display_dots;
         "ANSI terminal colors" >:: test_display_uses_ansi_colors;
       ]

(** Tests for CLI gameplay command parsing. *)

let test_attack_command _ =
  assert_equal (Cli.Attack (3, 5)) (Cli.parse_command "3 5");
  assert_equal (Cli.Attack (3, 5)) (Cli.parse_command "s 3 5");
  assert_equal (Cli.Attack (3, 5)) (Cli.parse_command "strike 3 5")

let test_board_command _ =
  assert_equal Cli.Show_board (Cli.parse_command "b");
  assert_equal Cli.Show_board (Cli.parse_command "board")

let test_help_command _ =
  assert_equal Cli.Help (Cli.parse_command "h");
  assert_equal Cli.Help (Cli.parse_command "help");
  assert_equal Cli.Help (Cli.parse_command "?")

let test_quit_command _ =
  assert_equal Cli.Quit (Cli.parse_command "q");
  assert_equal Cli.Quit (Cli.parse_command "quit")

let test_invalid_command _ =
  match Cli.parse_command "hello" with
  | Cli.Invalid _ -> ()
  | _ -> assert_failure "Expected invalid command"

let test_invalid_coordinates _ =
  match Cli.parse_command "abc 5" with
  | Cli.Invalid _ -> ()
  | _ -> assert_failure "Expected invalid coordinates"

let test_command_whitespace _ =
  assert_equal (Cli.Attack (3, 5)) (Cli.parse_command "  3   5  ")

(** Tests for ship placement. *)

let test_ship_cells_east _ =
  let expected = [ (2, 3); (2, 4); (2, 5); (2, 6) ] in
  assert_equal expected (Cli.ship_cells 2 3 Board.East 4)

let test_ship_cells_west _ =
  let expected = [ (5, 3); (5, 2); (5, 1) ] in
  assert_equal expected (Cli.ship_cells 5 3 Board.West 3)

let test_ship_cells_north _ =
  let expected = [ (2, 5); (1, 5); (0, 5) ] in
  assert_equal expected (Cli.ship_cells 2 5 Board.North 3)

let test_ship_cells_south _ =
  let expected = [ (2, 3); (3, 3); (4, 3) ] in
  assert_equal expected (Cli.ship_cells 2 3 Board.South 3)

let test_valid_placement _ =
  let occupied = Array.make_matrix 10 10 false in
  let cells = Cli.ship_cells 2 3 Board.East 4 in
  assert_bool "ship should fit on board" (Cli.valid_placement occupied 10 cells)

let test_out_of_bounds_placement _ =
  let occupied = Array.make_matrix 10 10 false in
  let cells = Cli.ship_cells 3 8 Board.East 4 in
  assert_bool "ship should not extend beyond board"
    (not (Cli.valid_placement occupied 10 cells))

let test_negative_coordinates _ =
  let occupied = Array.make_matrix 10 10 false in
  let cells = Cli.ship_cells 0 0 Board.West 3 in
  assert_bool "ship should not have negative coordinates"
    (not (Cli.valid_placement occupied 10 cells))

let test_overlapping_placement _ =
  let occupied = Array.make_matrix 10 10 false in
  occupied.(3).(3) <- true;
  let cells = Cli.ship_cells 3 2 Board.East 4 in
  assert_bool "ships should not overlap"
    (not (Cli.valid_placement occupied 10 cells))

let test_adjacent_placement _ =
  let occupied = Array.make_matrix 10 10 false in
  occupied.(3).(3) <- true;
  let cells = Cli.ship_cells 3 4 Board.East 3 in
  assert_bool "adjacent ships should be allowed"
    (Cli.valid_placement occupied 10 cells)

let test_ship_at_boundary _ =
  let occupied = Array.make_matrix 10 10 false in
  let cells = Cli.ship_cells 9 7 Board.East 3 in
  assert_bool "ship ending at board boundary should be valid"
    (Cli.valid_placement occupied 10 cells)

(** Tests for multiplayer CLI settings and commands. *)

let test_multiplayer_mode _ =
  let host = Cli.Host in
  let join = Cli.Join "127.0.0.1" in
  assert_equal (Some Cli.Host) (Some host);
  assert_equal (Some (Cli.Join "127.0.0.1")) (Some join)

let test_nuke_command _ =
  assert_equal (Cli.Nuke (3, 5)) (Cli.parse_command "nuke 3 5");
  assert_equal (Cli.Nuke (0, 0)) (Cli.parse_command "NUKE 0 0")

let test_invalid_nuke_command _ =
  match Cli.parse_command "nuke x 5" with
  | Cli.Invalid _ -> ()
  | _ -> assert_failure "Expected invalid nuke coordinates"

let test_incomplete_nuke_command _ =
  match Cli.parse_command "nuke 3" with
  | Cli.Invalid _ -> ()
  | _ -> assert_failure "Expected invalid incomplete nuke command"

let test_invalid_nuke_arguments _ =
  let inputs = [ "nuke"; "nuke 3"; "nuke x 5"; "nuke 3 5 7" ] in
  List.iter
    (fun input ->
      match Cli.parse_command input with
      | Cli.Invalid _ -> ()
      | _ -> assert_failure ("Expected invalid command: " ^ input))
    inputs

let test_uppercase_commands _ =
  assert_equal Cli.Quit (Cli.parse_command "QUIT");
  assert_equal Cli.Help (Cli.parse_command "HELP");
  assert_equal Cli.Show_board (Cli.parse_command "BOARD");
  assert_equal (Cli.Attack (3, 5)) (Cli.parse_command "STRIKE 3 5")

let test_multiplayer_help _ =
  let output = capture_output Cli.print_multiplayer_help in
  assert_bool "should mention multiplayer" (contains output "MULTIPLAYER");
  assert_bool "should include nuke instructions"
    (contains output "nuke ROW COL");
  assert_bool "should include attack instructions" (contains output "ROW COL")

let test_multiplayer_waiting _ =
  let output = capture_output Cli.print_waiting in
  assert_bool "should display waiting message"
    (contains output "Waiting for opponent")

let test_help_lists_commands _ =
  let output = capture_output Cli.print_help in
  let commands = [ "ROW COL"; "s ROW COL"; "nuke ROW COL" ] in
  List.iter
    (fun command ->
      assert_bool ("help should contain: " ^ command) (contains output command))
    commands

let cli_tests =
  "CLI"
  >::: [
         "attack command" >:: test_attack_command;
         "board command" >:: test_board_command;
         "help command" >:: test_help_command;
         "quit command" >:: test_quit_command;
         "invalid command" >:: test_invalid_command;
         "invalid coordinates" >:: test_invalid_coordinates;
         "command whitespace" >:: test_command_whitespace;
         "ship cells east" >:: test_ship_cells_east;
         "ship cells west" >:: test_ship_cells_west;
         "ship cells north" >:: test_ship_cells_north;
         "ship cells south" >:: test_ship_cells_south;
         "valid placement" >:: test_valid_placement;
         "out of bounds" >:: test_out_of_bounds_placement;
         "negative coordinates" >:: test_negative_coordinates;
         "overlapping placement" >:: test_overlapping_placement;
         "adjacent placement" >:: test_adjacent_placement;
         "ship at boundary" >:: test_ship_at_boundary;
         "multiplayer mode" >:: test_multiplayer_mode;
         "nuke command" >:: test_nuke_command;
         "invalid nuke command" >:: test_invalid_nuke_command;
         "incomplete nuke command" >:: test_incomplete_nuke_command;
         "invalid nuke arguments" >:: test_invalid_nuke_arguments;
         "uppercase commands" >:: test_uppercase_commands;
         "multiplayer help" >:: test_multiplayer_help;
         "multiplayer waiting" >:: test_multiplayer_waiting;
         "help lists commands" >:: test_help_lists_commands;
       ]

(** Tests for multiplayer board visibility. *)

let test_multiplayer_board_visibility _ =
  let own_board, _ = make_board () in
  let opponent_board, _ = make_board () in
  let output =
    capture_output (fun () ->
        Display.print_multiplayer_boards own_board opponent_board)
  in
  let marker = "======== OPPONENT BOARD ========" in
  let marker_pos =
    try Str.search_forward (Str.regexp_string marker) output 0
    with Not_found -> assert_failure "Opponent board heading missing"
  in
  let own_output = String.sub output 0 marker_pos in
  let opponent_output =
    String.sub output marker_pos (String.length output - marker_pos)
  in
  assert_bool "own board should show ships" (contains own_output "🚢");
  assert_bool "opponent board should hide unhit ships"
    (not (contains opponent_output "🚢"))

let test_multiplayer_hit_visible _ =
  let own_board, _ = make_board () in
  let opponent_board, _ = make_board () in
  ignore (Board.strike opponent_board 0 0);
  let output =
    capture_output (fun () ->
        Display.print_multiplayer_boards own_board opponent_board)
  in
  let marker = "======== OPPONENT BOARD ========" in
  let marker_pos =
    try Str.search_forward (Str.regexp_string marker) output 0
    with Not_found -> assert_failure "Opponent board heading missing"
  in
  let opponent_output =
    String.sub output marker_pos (String.length output - marker_pos)
  in
  assert_bool "opponent hit should display fire emoji"
    (contains opponent_output "🔥")

(** Tests for multiplayer turn messages. *)

let test_own_turn_status _ =
  let output = capture_output (fun () -> Display.print_turn_status true) in
  assert_bool "should indicate player's turn" (contains output "Your turn")

let test_opponent_turn_status _ =
  let output = capture_output (fun () -> Display.print_turn_status false) in
  assert_bool "should indicate waiting for opponent" (contains output "Waiting")

(** Tests for multiplayer privacy and display behavior. *)

let test_opponent_golden_ship_hidden _ =
  let ship = Board.Ship.create ~is_golden:true (0, 0) Board.East 2 in
  let board = Board.init 5 [ ship ] 17 in
  let output = capture_output (fun () -> Display.print_board board false) in
  assert_bool "opponent's golden ship should remain hidden"
    ((not (contains output "🚢")) && not (contains output "🏆"))

let test_opponent_treasure_hidden _ =
  let board = Board.init 5 [] 17 in
  let output = capture_output (fun () -> Display.print_board board false) in
  assert_bool "uncollected treasure should remain hidden"
    (not (contains output "🎁"))

let test_display_does_not_change_board _ =
  let board, _ = make_board () in
  let before = Board.cell_at_own board 0 0 in
  ignore (capture_output (fun () -> Display.print_board board false));
  let after = Board.cell_at_own board 0 0 in
  assert_equal before after

let multiplayer_tests =
  "Multiplayer CLI and Display"
  >::: [
         "board visibility" >:: test_multiplayer_board_visibility;
         "opponent hit visible" >:: test_multiplayer_hit_visible;
         "own turn status" >:: test_own_turn_status;
         "opponent turn status" >:: test_opponent_turn_status;
         "golden ship hidden" >:: test_opponent_golden_ship_hidden;
         "treasure hidden" >:: test_opponent_treasure_hidden;
         "display does not modify board" >:: test_display_does_not_change_board;
       ]

let () =
  run_test_tt_main
    ("Battleship Tests" >::: [ display_tests; cli_tests; multiplayer_tests ])
