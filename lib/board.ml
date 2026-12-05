type direction =
  | North
  | East
  | South
  | West

let string_of_direction = function
  | North -> "north"
  | East -> "east"
  | South -> "south"
  | West -> "west"

let direction_of_string_opt str =
  match String.lowercase_ascii str with
  | "north" | "n" -> Some North
  | "east" | "e" -> Some East
  | "south" | "s" -> Some South
  | "west" | "w" -> Some West
  | _ -> None

(* Ship module reveals an abstract [Ship.s] type for representing ships, which
   is created by the [create] function. However, [include Ship] exposes the
   implementation in this file. *)
module Ship = struct
  type s = {
    anchor : int * int;
    orientation : direction;
    length : int;
    is_golden : bool;
  }

  let create ?(is_golden = false) anchor orientation length =
    if length < 1 then invalid_arg "Ship length must be positive";
    { anchor; orientation; length; is_golden }

  let is_golden ship = ship.is_golden

  let yojson_of_ship ship : Yojson.Safe.t =
    Yojson.Safe.(
      `Assoc
        [
          ("anchor_x", `Int (fst ship.anchor));
          ("anchor_y", `Int (snd ship.anchor));
          ("orientation", `String (string_of_direction ship.orientation));
          ("length", `Int ship.length);
          ("is_golden", `Bool ship.is_golden);
        ])

  let json_string_of_ship_list ships =
    Yojson.Safe.(`List (List.map yojson_of_ship ships) |> to_string)

  let ship_of_yojson obj =
    let open Yojson.Safe.Util in
    let assoc = to_assoc obj in
    {
      anchor =
        ( List.assoc "anchor_x" assoc |> to_int,
          List.assoc "anchor_y" assoc |> to_int );
      orientation =
        (match
           direction_of_string_opt (List.assoc "orientation" assoc |> to_string)
         with
        | Some dir -> dir
        | None -> failwith "unexpected ship orientation string");
      length = List.assoc "length" assoc |> to_int;
      is_golden = List.assoc "is_golden" assoc |> to_bool;
    }

  let ship_list_of_json_string_opt str =
    try
      Some
        Yojson.Safe.(from_string str |> Util.to_list |> List.map ship_of_yojson)
    with _ -> None
end

include Ship

(** Choose exactly one ship of the specified length. *)
let assign_golden_ship rng golden_length ships =
  let eligible =
    List.mapi (fun i ship -> (i, ship.length)) ships
    |> List.filter (fun (_, length) -> length = golden_length)
  in
  match eligible with
  | [] -> invalid_arg "No ship of the chosen golden length"
  | _ ->
      let chosen, _ =
        List.nth eligible (Random.State.int rng (List.length eligible))
      in
      List.mapi
        (fun i ship -> { ship with is_golden = (i = chosen) })
        ships

type powerup =
  | Nuke
  | Radar
  | Collected (* treasure has already been collected *)

type cell =
  | Empty (* empty cell that has not been revealed *)
  | Hidden (* cell that has not been revealed to the opponent *)
  | Revealed of s option
    (* cell revealed by radar, carries [None] if empty and [Some ship] if
       occupied *)
  | Occupied of s * bool
    (* cell occupied by ship, not revealed or hit. boolean indicates whether it
       has been hit *)
  | Sunk of s * bool
    (* cell occupied by a sunk ship. boolean indicates whether it was the golden
       ship. *)
  | Miss (* cell that has been fired upon but is empty *)
  | Treasure_chest of powerup * bool
(* cell containing a powerup. boolean indicates whether it has been revealed *)

type t = cell array array
(** RI: The board is a square matrix of cells. Cells contained internally must
    be one of [Empty; Revealed; Occupied; Sunk; Miss; Treasure_chest]. Variant
    [Hidden] is only used for displaying the board to the opponent. *)

(** [roll rng low high] generates a natural number between [low] and [high],
    inclusive, advancing [rng]. *)
let roll rng low high = low + Random.State.int rng (high + 1 - low)

let dim = Array.length

(** [in_bounds board x y] checks if the position [(x, y)] is within the bounds
    of [board]. *)
let in_bounds board x y =
  let dim = dim board in
  x >= 0 && x < dim && y >= 0 && y < dim

(** [traverse_ship board f ship] applies the function [f] to each cell occupied
    by [ship] on [board]. *)
let traverse_ship board f ship =
  let x, y = ship.anchor in
  let rec traverse_ship_rec x y length =
    match length with
    | 0 -> ()
    | _ ->
        if not (in_bounds board x y) then invalid_arg "Ship out of bounds";
        let () = f ship x y in
        let x_next, y_next =
          match ship.orientation with
          | North -> (x - 1, y)
          | East -> (x, y + 1)
          | South -> (x + 1, y)
          | West -> (x, y - 1)
        in
        traverse_ship_rec x_next y_next (length - 1)
  in
  traverse_ship_rec x y ship.length

(** [place_ship board ship] places [ship] on [board]. *)
let rec place_ship board =
  traverse_ship board (fun ship x y ->
      match board.(x).(y) with
      | Empty -> board.(x).(y) <- Occupied (ship, false)
      | _ -> invalid_arg "Ship placement overlaps with another ship")

(** [place_treasure_chest board rng powerup] places a treasure chest with the
    specified [powerup] on the [board], using [rng].*)
let place_treasure_chest board rng powerup =
  let dim = dim board in
  let rec find_empty_cell () =
    let x = roll rng 0 (dim - 1) in
    let y = roll rng 0 (dim - 1) in
    match board.(x).(y) with
    | Empty -> (x, y)
    | _ -> find_empty_cell ()
  in
  let x, y = find_empty_cell () in
  board.(x).(y) <- Treasure_chest (powerup, false)

let init (dim : int) (ships : s list) (seed : int) : t =
  if dim < 1 then invalid_arg "Dimension must be positive";
  let covered_area =
    List.fold_left (fun area ship -> area + ship.length) 0 ships
  in
  if covered_area > dim * dim / 3 || (dim * dim) - covered_area < 2 then
    invalid_arg "Ships cover more than 1/3 of the board";
  let board = Array.make_matrix dim dim Empty in
  List.iter (place_ship board) ships;
  let rng = Random.State.make [| seed |] in
  place_treasure_chest board rng Nuke;
  place_treasure_chest board rng Radar;
  board

let cell_at_own board x y =
  if not (in_bounds board x y) then invalid_arg "Coordinates out of bounds"
  else board.(x).(y)

let cell_at_opponent board x y =
  if not (in_bounds board x y) then invalid_arg "Coordinates out of bounds"
  else
    match board.(x).(y) with
    | Empty -> Hidden
    | Revealed _ as cell -> cell
    | Occupied (ship, hit) as cell -> if hit then cell else Hidden
    | Sunk (ship, is_golden) -> Sunk (ship, is_golden)
    | Miss -> Miss
    | Treasure_chest (p, revealed) -> (
        match p with
        | Collected -> Treasure_chest (Collected, true)
        | _ -> if revealed then Treasure_chest (p, true) else Hidden)
    | Hidden -> failwith "unexpected internal state"

(** [process_hit board ship x y] processes a hit on the given ship at the
    specified coordinates. *)
let process_hit board ship x y =
  board.(x).(y) <- Occupied (ship, true);
  let hits = ref 0 in
  traverse_ship board
    (fun ship x y -> if board.(x).(y) = Occupied (ship, true) then incr hits)
    ship;
  if !hits = ship.length then (
    traverse_ship board
      (fun ship x y -> board.(x).(y) <- Sunk (ship, ship.is_golden))
      ship;
    Sunk (ship, ship.is_golden))
  else Occupied (ship, true)

let golden_ship_sunk board =
  Array.exists
    (Array.exists (function Sunk (_, true) -> true | _ -> false))
    board

let strike board x y =
  if not (in_bounds board x y) then invalid_arg "Coordinates out of bounds";
  match board.(x).(y) with
  | Empty | Revealed None ->
      board.(x).(y) <- Miss;
      Miss
  | Occupied (ship, false) | Revealed (Some ship) ->
      board.(x).(y) <- Occupied (ship, true);
      process_hit board ship x y
  | Treasure_chest (p, _) -> (
      match p with
      | Collected -> invalid_arg "Can't hit a collected treasure chest"
      | _ ->
          board.(x).(y) <- Treasure_chest (Collected, true);
          Treasure_chest (p, true))
  | Occupied (_, true) | Sunk _ | Miss ->
      invalid_arg "Can't hit the same cell twice"
  | Hidden -> failwith "unexpected internal state"

let reveal board x y =
  if not (in_bounds board x y) then invalid_arg "Coordinates out of bounds";
  match board.(x).(y) with
  | Empty ->
      board.(x).(y) <- Revealed None;
      Revealed None
  | Occupied (ship, false) ->
      board.(x).(y) <- Revealed (Some ship);
      Revealed (Some ship)
  | Treasure_chest (p, false) ->
      board.(x).(y) <- Treasure_chest (p, true);
      Treasure_chest (p, true)
  | _ -> invalid_arg "Can't reveal a cell that has already been revealed"

(*ADDED BY KANAT FOR ETHAN'S CONVENIENCE: VERY MUCH SUBJECT TO CHANGE/DELETION
  IF HE WISHES.*)
let nuke board x y =
  if not (in_bounds board x y) then invalid_arg "Coordinates out of bounds";
  List.concat_map
    (fun dx -> List.map (fun dy -> (x + dx, y + dy)) [ -1; 0; 1 ])
    [ -1; 0; 1 ]
  |> List.filter (fun (nx, ny) -> in_bounds board nx ny)
  |> List.filter_map (fun (nx, ny) ->
      (* The cell is read when its turn comes: an earlier strike in this blast
         may have sunk the ship that covers it. *)
      match board.(nx).(ny) with
      | Occupied (_, true) | Sunk _ | Miss | Treasure_chest (Collected, _) ->
          None
      | _ -> Some ((nx, ny), strike board nx ny))

(** [radar board x y] reveals each cell of the 3x3 area centered on [(x, y)]
    that has been neither struck nor revealed, and returns the revealed cells
    with what {!reveal} returned for each, in row-major order. *)
let radar board x y =
  if not (in_bounds board x y) then invalid_arg "Coordinates out of bounds";
  List.concat_map
    (fun dx -> List.map (fun dy -> (x + dx, y + dy)) [ -1; 0; 1 ])
    [ -1; 0; 1 ]
  |> List.filter (fun (nx, ny) -> in_bounds board nx ny)
  |> List.filter_map (fun (nx, ny) ->
      match board.(nx).(ny) with
      | Empty | Occupied (_, false) | Treasure_chest ((Nuke | Radar), false) ->
          Some ((nx, ny), reveal board nx ny)
      | Occupied (_, true)
      | Sunk _ | Miss | Revealed _ | Hidden
      | Treasure_chest (_, true)
      | Treasure_chest (Collected, false) -> None)

let json_string_of_board board ships =
  (* the internal representation is just the list of ships and the locations of
     the powerups. other cells are necessarily [Empty], so the client can easily
     initialize the board from this information. *)
  let dim = dim board in
  let coords_list =
    List.init (dim * dim) (fun index -> (index / dim, index mod dim))
  in
  (* [find_cell p] is the first cell in [board] that satisfies predicate [p]. *)
  let find_cell p = List.find (fun (x, y) -> p board.(x).(y)) coords_list in
  let nuke_x, nuke_y =
    find_cell (fun cell -> cell = Treasure_chest (Nuke, false))
  in
  let radar_x, radar_y =
    find_cell (fun cell -> cell = Treasure_chest (Radar, false))
  in
  Yojson.Safe.(
    `Assoc
      [
        ("ships", `List (List.map Ship.yojson_of_ship ships));
        ("dim", `Int dim);
        ("nuke_x", `Int nuke_x);
        ("nuke_y", `Int nuke_y);
        ("radar_x", `Int radar_x);
        ("radar_y", `Int radar_y);
      ]
    |> to_string)

let board_of_json_string_opt str =
  let open Yojson.Safe in
  try
    let assoc = str |> from_string |> Util.to_assoc in
    let dim = List.assoc "dim" assoc |> Util.to_int in
    let ships =
      List.assoc "ships" assoc |> Util.to_list |> List.map ship_of_yojson
    in
    let nuke_x, nuke_y =
      ( List.assoc "nuke_x" assoc |> Util.to_int,
        List.assoc "nuke_y" assoc |> Util.to_int )
    in
    let radar_x, radar_y =
      ( List.assoc "radar_x" assoc |> Util.to_int,
        List.assoc "radar_y" assoc |> Util.to_int )
    in
    let board = Array.make_matrix dim dim Empty in
    List.iter (place_ship board) ships;
    board.(nuke_x).(nuke_y) <- Treasure_chest (Nuke, false);
    board.(radar_x).(radar_y) <- Treasure_chest (Radar, false);
    Some board
  with _ -> None
