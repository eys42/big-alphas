(* Displays Battleship boards in the terminal with colors and emojis. *)

(** ANSI terminal colors. *)
let reset = "\027[0m"

let blue = "\027[34m"
let cyan = "\027[36m"
let green = "\027[32m"
let yellow = "\027[33m"
let red = "\027[31m"
let magenta = "\027[35m"
let bold = "\027[1m"

(** [colorize color text] wraps text in an ANSI color code. *)
let colorize color text = color ^ text ^ reset

(** [cell_symbol cell own] returns the visual representation of a cell. Symbols
    visible to the opponent never reveal hidden ships. *)
let cell_symbol cell own =
  match cell with
  | Board.Empty | Board.Hidden -> (colorize blue ".", false)
  | Board.Miss -> (colorize cyan "❌", true)
  | Board.Occupied (_, true) -> (colorize red "🔥", true)
  | Board.Occupied (ship, false) ->
      if own && Board.Ship.is_golden ship then (colorize yellow "🌟", true)
      else if own then (colorize green "🚢", true)
      else (colorize blue ".", false)
  | Board.Revealed None -> (colorize cyan "🔍", true)
  | Board.Revealed (Some ship) ->
      if own && Board.Ship.is_golden ship then (colorize yellow "🌟", true)
      else (colorize yellow "🚢", true)
  | Board.Sunk (_, true) -> (colorize magenta "🏆", true)
  | Board.Sunk (_, false) -> (colorize red "💀", true)
  | Board.Treasure_chest (Board.Collected, _) -> (colorize green "✅", true)
  | Board.Treasure_chest (_, revealed) ->
      if own || revealed then (colorize yellow "🎁", true)
      else (colorize blue ".", false)

(** [print_board board own] displays the board with row and column coordinates.
    Own ships are visible, while the opponent's hidden ships remain hidden. Does
    not modify the board. *)
let print_board board own =
  let size = Board.dim board in

  Printf.printf "    ";
  for col = 0 to size - 1 do
    Printf.printf "%3d" col
  done;
  print_newline ();

  for row = 0 to size - 1 do
    Printf.printf "%3d " row;

    for col = 0 to size - 1 do
      let cell =
        if own then Board.cell_at_own board row col
        else Board.cell_at_opponent board row col
      in

      let symbol, is_emoji = cell_symbol cell own in

      if is_emoji then Printf.printf " %s" symbol
      else Printf.printf "  %s" symbol
    done;

    print_newline ()
  done

(** [print_multiplayer_boards own_board opponent_board] displays both boards
    while hiding the opponent's unhit ships. *)
let print_multiplayer_boards own_board opponent_board =
  print_endline (colorize (bold ^ green) "\n========== YOUR BOARD ==========");
  print_board own_board true;

  print_endline (colorize (bold ^ red) "\n======== OPPONENT BOARD ========");
  print_board opponent_board false

(** [print_turn_status is_own_turn] displays whether the player should enter a
    command or wait for their opponent. *)
let print_turn_status is_own_turn =
  if is_own_turn then
    print_endline
      (colorize (bold ^ green) "\n🎯 Your turn! Choose where to attack.")
  else print_endline (colorize yellow "\n⏳ Waiting for your opponent's move...")
