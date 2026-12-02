(* Displays Battleship boards in the terminal to play the game *)

(** [print_board board own] prints [board] with row and column coordinates. If
    [own] is [true], displays the player's own board, including unhit ships and
    treasure chests. Otherwise, displays only information visible to the
    opponent. Does not modify [board]. *)
let print_board board own =
  let size = Board.dim board in
  Printf.printf "    ";
  for x = 0 to size - 1 do
    Printf.printf "%3d" x
  done;
  print_newline ();
  for y = 0 to size - 1 do
    Printf.printf "%3d " y;
    for x = 0 to size - 1 do
      let cell =
        if own then Board.cell_at_own board y x
        else Board.cell_at_opponent board y x
      in
      let symbol =
        match cell with
        | Board.Empty | Board.Hidden -> "."
        | Board.Miss -> "X"
        | Board.Occupied (_, true) -> "*"
        | Board.Occupied (_, false) -> if own then "S" else "."
        | Board.Revealed None -> "~"
        | Board.Revealed (Some _) -> "S"
        | Board.Sunk (_, true) -> "G"
        | Board.Sunk (_, false) -> "#"
        | Board.Treasure_chest (Board.Collected, _) -> "C"
        | Board.Treasure_chest (_, revealed) ->
            if own || revealed then "T" else "."
      in
      Printf.printf "%3s" symbol
    done;
    print_newline ()
  done

(** [print_multiplayer_boards own_board opponent_board] displays the player's
    ships while hiding the opponent's unhit ships. *)
let print_multiplayer_boards own_board opponent_board =
  print_endline "\n========== YOUR BOARD ==========";
  print_board own_board true;

  print_endline "\n======== OPPONENT BOARD ========";
  print_board opponent_board false

(** [print_turn_status is_own_turn] displays whether the player should enter a
    command or wait for their opponent. *)
let print_turn_status is_own_turn =
  if is_own_turn then print_endline "\nYour turn! Choose where to attack."
  else print_endline "\nWaiting for your opponent's move..."
