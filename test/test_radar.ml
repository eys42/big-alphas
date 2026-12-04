(** test_radar.ml checks the radar power-up in [Board], [Strategy], [Game], and
    [Two_player]: scanning reveals without striking, radars are collected and
    spent like nukes, and the machine uses a radar right after collecting one.
    Each test builds its own boards and games, so no test can see another's
    changes. *)

open OUnit2
open Big_alphas

(** [rng seed] is a fresh random state made from [seed]. *)
let rng seed = Random.State.make [| seed |]

(** [cells dim] is every [(x, y)] of a [dim]x[dim] board, in row-major order. *)
let cells dim =
  List.concat (List.init dim (fun x -> List.init dim (fun y -> (x, y))))

(** [area (x, y)] is the 3x3 area centered on [(x, y)], in row-major order. *)
let area (x, y) =
  List.concat_map
    (fun dx -> List.map (fun dy -> (x + dx, y + dy)) [ -1; 0; 1 ])
    [ -1; 0; 1 ]

(** [ship_cells] are the cells of the only ship on {!one_ship} boards. *)
let ship_cells = [ (2, 2); (2, 3); (2, 4) ]

(** [one_ship seed] is a fresh 6x6 board whose only ship covers [ship_cells],
    with treasure chests placed using [seed]. *)
let one_ship seed = Board.init 6 [ Board.Ship.create (2, 2) Board.East 3 ] seed

(** [kind cell] is the name of [cell]'s constructor, with the chest contents and
    flags that matter for these tests, for comparisons and messages. *)
let kind = function
  | Board.Empty -> "Empty"
  | Board.Hidden -> "Hidden"
  | Board.Revealed None -> "Revealed None"
  | Board.Revealed (Some _) -> "Revealed ship"
  | Board.Occupied (_, hit) -> if hit then "Occupied hit" else "Occupied"
  | Board.Sunk _ -> "Sunk"
  | Board.Miss -> "Miss"
  | Board.Treasure_chest (Board.Nuke, r) ->
      "Nuke chest" ^ if r then " revealed" else ""
  | Board.Treasure_chest (Board.Radar, r) ->
      "Radar chest" ^ if r then " revealed" else ""
  | Board.Treasure_chest (Board.Collected, _) -> "Collected chest"

(** [own board p] is the kind of the cell at [p], as its owner sees it. *)
let own board (x, y) = kind (Board.cell_at_own board x y)

(** [pos_text p] is [p] written as ["(x,y)"], for failure messages. *)
let pos_text (x, y) = Printf.sprintf "(%d,%d)" x y

(** [positions_text ps] is the positions [ps] written out, for failure messages.
*)
let positions_text ps = String.concat " " (List.map pos_text ps)

(** [expected_reveal before] is what radar reveals for a cell that was [before]
    and had been neither struck nor revealed. *)
let expected_reveal = function
  | "Empty" -> "Revealed None"
  | "Occupied" -> "Revealed ship"
  | "Nuke chest" -> "Nuke chest revealed"
  | "Radar chest" -> "Radar chest revealed"
  | other -> "unexpected " ^ other

(** On a fresh board, radar reveals all nine cells of the area, in row-major
    order: ships as ships, empty cells as empty, and chests as revealed chests.
    The opponent then sees exactly those cells; cells outside the area stay
    hidden. *)
let test_radar_reveals _ =
  List.iter
    (fun seed ->
      let board = one_ship seed in
      let before = List.map (own board) (area (2, 3)) in
      let results = Board.radar board 2 3 in
      assert_equal ~msg:"cells revealed, in order" ~printer:positions_text
        (area (2, 3))
        (List.map fst results);
      List.iter2
        (fun (p, cell) was ->
          assert_equal ~msg:(pos_text p) ~printer:Fun.id (expected_reveal was)
            (kind cell);
          let x, y = p in
          assert_equal
            ~msg:("opponent sees " ^ pos_text p)
            ~printer:Fun.id (kind cell)
            (kind (Board.cell_at_opponent board x y)))
        results before;
      List.iter
        (fun ((x, y) as p) ->
          if not (List.mem p (area (2, 3))) then
            match Board.cell_at_opponent board x y with
            | Board.Hidden -> ()
            | c ->
                assert_failure (pos_text p ^ " outside the area shows " ^ kind c))
        (cells 6))
    (List.init 10 Fun.id)

(** [first_empty board ps] is the first of [ps] that is empty on [board]. *)
let first_empty board ps = List.find (fun p -> own board p = "Empty") ps

(** Radar skips struck cells and leaves them unchanged: a hit stays a hit and a
    miss stays a miss. The scanned ship still sinks once its other two cells are
    struck. *)
let test_radar_keeps_hits _ =
  List.iter
    (fun seed ->
      let board = one_ship seed in
      let miss = first_empty board (area (2, 3)) in
      ignore (Board.strike board 2 3);
      ignore (Board.strike board (fst miss) (snd miss));
      let results = Board.radar board 2 3 in
      let revealed = List.map fst results in
      assert_bool "hit not rescanned" (not (List.mem (2, 3) revealed));
      assert_bool "miss not rescanned" (not (List.mem miss revealed));
      assert_equal ~msg:"seven cells revealed" ~printer:string_of_int 7
        (List.length results);
      assert_equal ~msg:"hit stays a hit" ~printer:Fun.id "Occupied hit"
        (own board (2, 3));
      assert_equal ~msg:"miss stays a miss" ~printer:Fun.id "Miss"
        (own board miss);
      assert_equal ~msg:"first revealed cell becomes a hit" ~printer:Fun.id
        "Occupied hit"
        (kind (Board.strike board 2 2));
      assert_equal ~msg:"last cell sinks the ship" ~printer:Fun.id "Sunk"
        (kind (Board.strike board 2 4)))
    (List.init 10 Fun.id)

(** Near an edge, only the cells on the board are scanned. *)
let test_radar_edge _ =
  let board = one_ship 0 in
  assert_equal ~printer:positions_text
    [ (0, 0); (0, 1); (1, 0); (1, 1) ]
    (List.map fst (Board.radar board 0 0))

(** Scanning the same area again reveals nothing and changes nothing. *)
let test_radar_twice _ =
  let board = one_ship 3 in
  ignore (Board.radar board 2 3);
  let snapshot = List.map (own board) (cells 6) in
  assert_equal ~msg:"second scan" [] (Board.radar board 2 3);
  assert_equal ~msg:"board unchanged" snapshot (List.map (own board) (cells 6))

(** A center off the board is rejected. *)
let test_radar_out_of_bounds _ =
  assert_raises (Invalid_argument "Coordinates out of bounds") (fun () ->
      Board.radar (one_ship 0) 6 0)

(** [reveal] no longer turns a hit back into an unhit ship. *)
let test_reveal_refuses_hit _ =
  let board = one_ship 0 in
  ignore (Board.strike board 2 3);
  assert_raises
    (Invalid_argument "Can't reveal a cell that has already been revealed")
    (fun () -> Board.reveal board 2 3);
  assert_equal ~printer:Fun.id "Occupied hit" (own board (2, 3))

(** Striking a revealed empty cell is a miss. *)
let test_strike_revealed_empty _ =
  let board = one_ship 0 in
  let empty = first_empty board (area (2, 3)) in
  ignore (Board.radar board 2 3);
  assert_equal ~printer:Fun.id "Miss"
    (kind (Board.strike board (fst empty) (snd empty)))

(** Medium and Hard fire at radar-revealed ship cells before anything else, even
    after one of them has been hit. *)
let test_strategy_targets_revealed _ =
  List.iter
    (fun d ->
      List.iter
        (fun seed ->
          let board = one_ship 0 in
          ignore (Board.radar board 2 3);
          let m = Strategy.create d (rng seed) in
          let shot = Strategy.choose_shot m board in
          assert_bool ("first shot " ^ pos_text shot) (List.mem shot ship_cells);
          ignore (Board.strike board 2 2);
          let shot = Strategy.choose_shot m board in
          assert_bool
            ("second shot " ^ pos_text shot)
            (List.mem shot [ (2, 3); (2, 4) ]))
        (List.init 30 Fun.id))
    [ Strategy.Medium; Strategy.Hard ]

(** Easy ignores what radar revealed. *)
let test_easy_ignores_revealed _ =
  let shots =
    List.map
      (fun seed ->
        let board = one_ship 0 in
        ignore (Board.radar board 2 3);
        Strategy.choose_shot (Strategy.create Strategy.Easy (rng seed)) board)
      (List.init 30 Fun.id)
  in
  assert_bool "some shot away from the ship"
    (List.exists (fun p -> not (List.mem p ship_cells)) shots)

(** [choose_radar] picks exactly the area [choose_nuke] would, and Easy never
    uses a radar. *)
let test_choose_radar _ =
  List.iter
    (fun d ->
      List.iter
        (fun seed ->
          let board = one_ship 0 in
          List.iter
            (fun (x, y) -> ignore (Board.strike board x y))
            [ (0, 0); (5, 5); (2, 3) ];
          let nuke =
            Strategy.choose_nuke (Strategy.create d (rng seed)) board
          in
          let radar =
            Strategy.choose_radar (Strategy.create d (rng seed)) board
          in
          assert_equal ~msg:(Printf.sprintf "seed %d" seed) nuke radar;
          if d = Strategy.Easy then assert_equal ~msg:"easy" None radar)
        (List.init 20 Fun.id))
    [ Strategy.Easy; Strategy.Medium; Strategy.Hard ]

(** [chest board powerup] is the position of [powerup]'s unopened chest. *)
let chest board powerup =
  List.find
    (fun (x, y) ->
      Board.cell_at_own board x y = Board.Treasure_chest (powerup, false))
    (cells (Board.dim board))

(** [human_ships seed] is a valid placement of the standard fleet. *)
let human_ships seed =
  Strategy.place_ships Strategy.Easy (rng seed) 10 [ 5; 4; 3; 3; 2 ]

(** [area_with_hidden board] is a center whose 3x3 area lies on [board] with
    every cell still hidden from the opponent. *)
let area_with_hidden board =
  List.find
    (fun c ->
      List.for_all
        (fun (x, y) ->
          x >= 0 && x < 10 && y >= 0 && y < 10
          && Board.cell_at_opponent board x y = Board.Hidden)
        (area c))
    (cells 10)

(** The human collects a radar by striking its chest, then spends it: the scan
    reveals the area, uses the radar up, and ends the human's turn. *)
let test_game_human_radar _ =
  List.iter
    (fun seed ->
      let game =
        Game.create ~seed ~human_ships:(human_ships seed) Strategy.Medium
      in
      let target = Game.opponent_board game in
      assert_raises (Invalid_argument "No radars available") (fun () ->
          Game.human_radar game 5 5);
      let x, y = chest target Board.Radar in
      ignore (Game.human_strike game x y);
      assert_equal ~msg:"collected" ~printer:string_of_int 1
        (Game.radars game Game.Human);
      assert_raises (Invalid_argument "It is not this player's turn") (fun () ->
          Game.human_radar game 5 5);
      ignore (Game.machine_turn game);
      if Game.winner game = None then begin
        let cx, cy = area_with_hidden target in
        let results = Game.human_radar game cx cy in
        assert_equal ~msg:"nine cells revealed" ~printer:string_of_int 9
          (List.length results);
        List.iter
          (fun ((rx, ry), _) ->
            match Board.cell_at_opponent target rx ry with
            | Board.Revealed _ | Board.Treasure_chest (_, true) -> ()
            | c -> assert_failure ("not revealed: " ^ kind c))
          results;
        assert_equal ~msg:"radar spent" ~printer:string_of_int 0
          (Game.radars game Game.Human);
        assert_bool "turn passed" (Game.current_player game = Game.Computer)
      end)
    (List.init 10 Fun.id)

(** When the computer's radar lands on an area that is already fully revealed,
    the radar is spent with nothing revealed and the turn passes, instead of
    raising. The human is still refused, keeping their radar and turn. *)
let test_machine_empty_scan _ =
  let found = ref false in
  let seed = ref 0 in
  while (not !found) && !seed < 300 do
    let game = Game.create ~seed:!seed Strategy.Hard in
    let human = Strategy.create Strategy.Easy (rng (!seed + 1000)) in
    let dim = Board.dim (Game.human_board game) in
    (try
       while (not !found) && Game.winner game = None do
         match Game.current_player game with
         | Game.Human ->
             let r, c = Strategy.choose_shot human (Game.opponent_board game) in
             ignore (Game.human_strike game r c)
         | Game.Computer ->
             if
               Game.radars game Game.Computer > 0
               && Game.nukes game Game.Computer = 0
             then begin
               List.iter
                 (fun (x, y) ->
                   ignore (Board.radar (Game.human_board game) x y))
                 (cells dim);
               let before = Game.radars game Game.Computer in
               match Game.machine_turn game with
               | Game.Scan (_, results) ->
                   assert_equal ~msg:"nothing revealed" [] results;
                   assert_equal ~msg:"radar spent" (before - 1)
                     (Game.radars game Game.Computer);
                   if Game.winner game = None then
                     assert_equal ~msg:"turn passes" Game.Human
                       (Game.current_player game);
                   found := true
               | Game.Shot _ | Game.Blast _ -> ()
             end
             else ignore (Game.machine_turn game)
       done
     with Invalid_argument msg ->
       assert_failure (Printf.sprintf "seed %d raised %s" !seed msg));
    incr seed
  done;
  assert_bool "the computer never scanned a fully revealed area" !found;
  List.iter
    (fun seed ->
      let game =
        Game.create ~seed ~human_ships:(human_ships seed) Strategy.Medium
      in
      let target = Game.opponent_board game in
      let x, y = chest target Board.Radar in
      ignore (Game.human_strike game x y);
      ignore (Game.machine_turn game);
      if Game.winner game = None then begin
        List.iter
          (fun (rx, ry) -> ignore (Board.radar target rx ry))
          (cells (Board.dim target));
        assert_raises (Invalid_argument "Nothing left to reveal in that area")
          (fun () -> Game.human_radar game 5 5);
        assert_equal ~msg:"human keeps the radar" 1
          (Game.radars game Game.Human);
        assert_bool "still the human's turn"
          (Game.current_player game = Game.Human)
      end)
    (List.init 5 Fun.id)

(** [first_open board] is the first cell of [board] not yet struck. *)
let first_open board =
  List.find
    (fun (x, y) -> Strategy.strikeable board x y)
    (cells (Board.dim board))

(** Whole games against the machine. Before each machine turn: if it holds a
    nuke it never scans (nuke first); if it holds only a radar it never nukes,
    and a scan spends the radar. After a scan that revealed ships, its next shot
    hits one of them. Easy never uses a power-up. At least some Medium and Hard
    games include a scan. *)
let test_game_machine_radar _ =
  let scans = ref 0 in
  List.iter
    (fun d ->
      List.iter
        (fun seed ->
          let game = Game.create ~seed ~human_ships:(human_ships seed) d in
          let mine = Game.human_board game in
          let revealed_ships = ref [] in
          let rec loop turns =
            if Game.winner game = None && turns < 400 then begin
              (match Game.current_player game with
              | Game.Human ->
                  let x, y = first_open (Game.opponent_board game) in
                  ignore (Game.human_strike game x y)
              | Game.Computer -> (
                  let n = Game.nukes game Game.Computer
                  and r = Game.radars game Game.Computer in
                  let pending =
                    List.filter
                      (fun (x, y) -> Strategy.strikeable mine x y)
                      !revealed_ships
                  in
                  match Game.machine_turn game with
                  | Game.Scan (_, results) ->
                      incr scans;
                      assert_bool "easy never scans" (d <> Strategy.Easy);
                      assert_bool "nuke comes first" (n = 0);
                      assert_equal ~msg:"radar spent" ~printer:string_of_int
                        (r - 1)
                        (Game.radars game Game.Computer);
                      revealed_ships :=
                        List.filter_map
                          (fun (p, c) ->
                            match c with
                            | Board.Revealed (Some _) -> Some p
                            | _ -> None)
                          results
                  | Game.Blast _ ->
                      assert_bool "easy never nukes" (d <> Strategy.Easy);
                      assert_bool "held a nuke" (n > 0)
                  | Game.Shot (p, _) ->
                      if d <> Strategy.Easy && pending <> [] then
                        assert_bool
                          ("shot " ^ pos_text p ^ " at a revealed ship")
                          (List.mem p pending)));
              loop (turns + 1)
            end
          in
          loop 0)
        (List.init 15 Fun.id))
    [ Strategy.Easy; Strategy.Medium; Strategy.Hard ];
  assert_bool "some machine used a radar" (!scans > 0)

(** Radar actions survive encoding and decoding; malformed ones are rejected. *)
let test_encode_decode _ =
  assert_equal ~printer:Fun.id "RADAR 3 4"
    (Two_player.encode (Two_player.Radar_at (3, 4)));
  assert_equal
    (Some (Two_player.Radar_at (3, 4)))
    (Two_player.decode "RADAR 3 4");
  assert_equal None (Two_player.decode "RADAR x 4");
  assert_equal None (Two_player.decode "RADAR 3")

(** [two_player seed] is a pair of mirrored games: this player's view and the
    opponent's view of the same match, on separate but identical boards. *)
let two_player seed =
  let ships_a = human_ships seed and ships_b = human_ships (seed + 100) in
  let a =
    Two_player.create ~starts:true
      (Board.init 10 ships_a seed)
      (Board.init 10 ships_b seed)
  in
  let b =
    Two_player.create ~starts:false
      (Board.init 10 ships_b seed)
      (Board.init 10 ships_a seed)
  in
  (a, b)

(** [same_board msg b1 b2] asserts that [b1] and [b2] hold the same cells,
    naming [msg] in any failure. *)
let same_board msg b1 b2 =
  List.iter
    (fun (x, y) ->
      assert_equal ~msg ~printer:Fun.id
        (kind (Board.cell_at_own b1 x y))
        (kind (Board.cell_at_own b2 x y)))
    (cells 10)

(** In networked play, a radar is collected from its chest and spent on a scan,
    which ends the turn; applying the same actions to both players' copies keeps
    them identical. *)
let test_two_player_radar _ =
  List.iter
    (fun seed ->
      let a, b = two_player seed in
      assert_raises (Invalid_argument "No radars available") (fun () ->
          Two_player.apply a Two_player.Me (Two_player.Radar_at (5, 5)));
      let both me action =
        let oa = Two_player.apply a me action in
        let other =
          if me = Two_player.Me then Two_player.Opponent else Two_player.Me
        in
        ignore (Two_player.apply b other action);
        oa
      in
      let cx, cy = chest (Two_player.opponent_board a) Board.Radar in
      ignore (both Two_player.Me (Two_player.Fire (cx, cy)));
      assert_equal ~msg:"collected" ~printer:string_of_int 1
        (Two_player.radars a Two_player.Me);
      assert_equal ~msg:"opponent's copy agrees" ~printer:string_of_int 1
        (Two_player.radars b Two_player.Opponent);
      let ox, oy = first_open (Two_player.my_board a) in
      ignore (both Two_player.Opponent (Two_player.Fire (ox, oy)));
      let sx, sy = area_with_hidden (Two_player.opponent_board a) in
      (match both Two_player.Me (Two_player.Radar_at (sx, sy)) with
      | Two_player.Scanned results ->
          assert_equal ~msg:"nine cells revealed" ~printer:string_of_int 9
            (List.length results);
          let text =
            Two_player.describe "You"
              (Two_player.Radar_at (sx, sy))
              (Two_player.Scanned results)
          in
          assert_bool "describes a scan"
            (String.length text > 12 && String.sub text 0 12 = "You scanned ")
      | _ -> assert_failure "expected a scan");
      assert_equal ~msg:"radar spent" ~printer:string_of_int 0
        (Two_player.radars a Two_player.Me);
      assert_bool "turn passed" (Two_player.turn a = Two_player.Opponent);
      same_board "my board" (Two_player.my_board a)
        (Two_player.opponent_board b);
      same_board "their board"
        (Two_player.opponent_board a)
        (Two_player.my_board b))
    (List.init 10 Fun.id)

(** The [radar ROW COL] command parses, ignoring case and extra spaces, and
    malformed versions explain the expected form. *)
let test_cli _ =
  assert_equal (Cli.Radar (3, 4)) (Cli.parse_command "radar 3 4");
  assert_equal (Cli.Radar (3, 4)) (Cli.parse_command "  RADAR 3 4 ");
  assert_equal (Cli.Invalid "Invalid radar coordinates.")
    (Cli.parse_command "radar a 4");
  assert_equal (Cli.Invalid "Use: radar ROW COL") (Cli.parse_command "radar 3")

(** [tests] is every radar test. *)
let tests =
  "radar"
  >::: [
         "radar reveals an area" >:: test_radar_reveals;
         "radar keeps hits and misses" >:: test_radar_keeps_hits;
         "radar at an edge" >:: test_radar_edge;
         "radar twice" >:: test_radar_twice;
         "radar out of bounds" >:: test_radar_out_of_bounds;
         "reveal refuses a hit" >:: test_reveal_refuses_hit;
         "strike a revealed empty cell" >:: test_strike_revealed_empty;
         "medium and hard target revealed ships"
         >:: test_strategy_targets_revealed;
         "easy ignores revealed ships" >:: test_easy_ignores_revealed;
         "choose_radar matches choose_nuke" >:: test_choose_radar;
         "human collects and uses a radar" >:: test_game_human_radar;
         "machine uses radars" >:: test_game_machine_radar;
         "machine scans a revealed area" >:: test_machine_empty_scan;
         "encode and decode" >:: test_encode_decode;
         "two-player radar" >:: test_two_player_radar;
         "radar command" >:: test_cli;
       ]

let () = run_test_tt_main tests
