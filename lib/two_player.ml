(* Rules and state for networked two-player Battleship. *)

type side =
  | Me
  | Opponent

type action =
  | Fire of int * int
  | Nuke_at of int * int
  | Leave

type outcome =
  | Struck of Board.cell
  | Blasted of ((int * int) * Board.cell) list

type t = {
  mine : Board.t;
  theirs : Board.t;
  mutable turn : side;
  mutable winner : side option;
  mutable my_nukes : int;
  mutable opponent_nukes : int;
}

let create ~starts mine theirs =
  {
    mine;
    theirs;
    turn = (if starts then Me else Opponent);
    winner = None;
    my_nukes = 0;
    opponent_nukes = 0;
  }

let my_board game = game.mine
let opponent_board game = game.theirs
let turn game = game.turn
let winner game = game.winner

let nukes game = function
  | Me -> game.my_nukes
  | Opponent -> game.opponent_nukes

(** [add_nukes game side n] gives [side] [n] more nukes, or takes away [-n]. *)
let add_nukes game side n =
  match side with
  | Me -> game.my_nukes <- game.my_nukes + n
  | Opponent -> game.opponent_nukes <- game.opponent_nukes + n

let other = function
  | Me -> Opponent
  | Opponent -> Me

(** [attacker] strikes the board [target game attacker]. *)
let target game = function
  | Me -> game.theirs
  | Opponent -> game.mine

(** [has_afloat_ship board] indicates whether [board] still has a cell of a ship
    that has not sunk. A hit ship that has not sunk is still afloat. *)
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

(** [nukes_found cells] represents how many of [cells] are nuke chests that were
    just opened. *)
let nukes_found cells =
  List.length
    (List.filter
       (function
         | Board.Treasure_chest (Board.Nuke, _) -> true
         | _ -> false)
       cells)

let apply game attacker action =
  if game.winner <> None then invalid_arg "Game has already ended";
  if game.turn <> attacker then invalid_arg "It is not this player's turn";
  let board = target game attacker in
  (* Every check happens before the first change to a board or the game. *)
  let outcome, nukes_gained =
    match action with
    | Fire (row, col) ->
        if not (Strategy.strikeable board row col) then
          invalid_arg "Invalid or previously attacked coordinate";
        let cell = Board.strike board row col in
        (Struck cell, nukes_found [ cell ])
    | Nuke_at (row, col) ->
        if nukes game attacker < 1 then invalid_arg "No nukes available";
        let results = Board.nuke board row col in
        if results = [] then invalid_arg "Nothing left to nuke in that area";
        (Blasted results, nukes_found (List.map snd results) - 1)
    | Leave -> invalid_arg "Leaving the game is not an attack"
  in
  add_nukes game attacker nukes_gained;
  if has_afloat_ship board then game.turn <- other attacker
  else game.winner <- Some attacker;
  outcome

let encode = function
  | Fire (row, col) -> Printf.sprintf "ATTACK %d %d" row col
  | Nuke_at (row, col) -> Printf.sprintf "NUKE %d %d" row col
  | Leave -> "QUIT"

let decode line =
  let words =
    String.split_on_char ' ' (String.trim line)
    |> List.filter (fun word -> word <> "")
  in
  match words with
  | [ "ATTACK"; row; col ] -> (
      match (int_of_string_opt row, int_of_string_opt col) with
      | Some row, Some col -> Some (Fire (row, col))
      | _ -> None)
  | [ "NUKE"; row; col ] -> (
      match (int_of_string_opt row, int_of_string_opt col) with
      | Some row, Some col -> Some (Nuke_at (row, col))
      | _ -> None)
  | [ "QUIT" ] -> Some Leave
  | _ -> None

let describe_cell = function
  | Board.Miss -> "Miss!"
  | Board.Occupied (_, true) -> "Hit!"
  | Board.Sunk _ -> "Ship sunk!"
  | Board.Treasure_chest (Board.Nuke, _) -> "Found a nuke chest!"
  | Board.Treasure_chest (Board.Radar, _) -> "Found a radar chest!"
  | _ -> "Attack completed."

let describe who action outcome =
  match (action, outcome) with
  | Fire (row, col), Struck cell ->
      Printf.sprintf "%s attacked (%d, %d): %s" who row col (describe_cell cell)
  | Nuke_at (row, col), Blasted results ->
      let header =
        Printf.sprintf "%s nuked the area around (%d, %d):" who row col
      in
      let lines =
        List.map
          (fun ((r, c), cell) ->
            Printf.sprintf "  (%d, %d): %s" r c (describe_cell cell))
          results
      in
      String.concat "\n" (header :: lines)
  | _ -> invalid_arg "Action and outcome do not match"
