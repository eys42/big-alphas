(** Golden ship display and victory tests.
    Assumes the minimal golden ship implementation is installed. *)
open OUnit2
open Big_alphas

let make_board () =
  let ships =
    [ Board.Ship.create ~is_golden:true (2, 2) Board.East 3;
      Board.Ship.create (7, 7) Board.East 2 ]
  in
  Board.init 10 ships 42

(* Capture what Display.print_board actually prints, without changing
   the public Display interface. This requires [unix] in test/dune. *)
let printed_board board own =
  let read_fd, write_fd = Unix.pipe () in
  let saved_stdout = Unix.dup Unix.stdout in
  flush stdout;
  Unix.dup2 write_fd Unix.stdout;
  Unix.close write_fd;
  Fun.protect
    ~finally:(fun () ->
      flush stdout;
      Unix.dup2 saved_stdout Unix.stdout;
      Unix.close saved_stdout)
    (fun () -> Display.print_board board own);
  let output = Buffer.create 1024 in
  let chunk = Bytes.create 1024 in
  let rec read_all () =
    let n = Unix.read read_fd chunk 0 (Bytes.length chunk) in
    if n > 0 then (
      Buffer.add_subbytes output chunk 0 n;
      read_all ())
  in
  Fun.protect ~finally:(fun () -> Unix.close read_fd) read_all;
  Buffer.contents output

let contains text substring =
  let len = String.length substring in
  let rec search i =
    i + len <= String.length text
    && (String.sub text i len = substring || search (i + 1))
  in
  search 0

let assert_shows output symbol =
  assert_bool ("Expected board to show " ^ symbol) (contains output symbol)

let assert_hides output symbol =
  assert_bool ("Expected board to hide " ^ symbol)
    (not (contains output symbol))

let test_golden_visible_only_to_owner _ =
  let board = make_board () in
  let mine = printed_board board true in
  let theirs = printed_board board false in
  assert_shows mine "🌟";
  assert_shows mine "🚢";
  assert_hides theirs "🌟";
  assert_hides theirs "🚢";
  assert_hides theirs "🏆"

let test_partial_hit_does_not_reveal_gold _ =
  let board = make_board () in
  (match Board.strike board 2 2 with
  | Board.Occupied (ship, true) ->
      assert_bool "Hit ship should be golden" (Board.Ship.is_golden ship)
  | _ -> assert_failure "Expected a hit, not a sunk ship");
  assert_bool "Golden ship should not be sunk after one hit"
    (not (Board.golden_ship_sunk board));
  let theirs = printed_board board false in
  assert_shows theirs "🔥";
  assert_hides theirs "🌟";
  assert_hides theirs "🏆";
  assert_shows (printed_board board true) "🌟"

let test_radar_does_not_reveal_golden_status _ =
  let board = make_board () in
  (match Board.reveal board 2 3 with
  | Board.Revealed (Some _) -> ()
  | _ -> assert_failure "Expected radar to reveal a ship");
  let theirs = printed_board board false in
  assert_shows theirs "🚢";
  assert_hides theirs "🌟";
  assert_hides theirs "🏆";
  assert_bool "Radar must not sink a golden ship"
    (not (Board.golden_ship_sunk board))

let test_gold_revealed_when_entire_ship_sinks _ =
  let board = make_board () in
  ignore (Board.strike board 2 2);
  ignore (Board.strike board 2 3);
  assert_bool "Two of three hits should not sink it"
    (not (Board.golden_ship_sunk board));
  assert_hides (printed_board board false) "🏆";
  (match Board.strike board 2 4 with
  | Board.Sunk (_, true) -> ()
  | _ -> assert_failure "Third hit should sink the golden ship");
  assert_bool "Golden ship should now be sunk" (Board.golden_ship_sunk board);
  assert_shows (printed_board board true) "🏆";
  assert_shows (printed_board board false) "🏆";
  assert_hides (printed_board board false) "🌟"

let test_matching_golden_lengths _ =
  let game = Game.create ~seed:42 Strategy.Easy in
  let count_golden_segments board =
    let count = ref 0 in
    for row = 0 to Board.dim board - 1 do
      for col = 0 to Board.dim board - 1 do
        match Board.cell_at_own board row col with
        | Board.Occupied (ship, _) when Board.Ship.is_golden ship ->
            incr count
        | _ -> ()
      done
    done;
    !count
  in
  let human = count_golden_segments (Game.human_board game) in
  let computer = count_golden_segments (Game.opponent_board game) in
  assert_bool "A golden ship should be assigned" (human > 0);
  assert_equal ~msg:"Both golden ships must have the same length" human
    computer

let test_multiplayer_win_only_after_full_sinking _ =
  let mine = Board.init 10 [ Board.Ship.create (5, 0) Board.East 2 ] 1 in
  let theirs = make_board () in
  let game = Two_player.create ~starts:true mine theirs in
  ignore (Two_player.apply game Two_player.Me (Two_player.Fire (2, 2)));
  assert_equal None (Two_player.winner game);
  ignore (Two_player.apply game Two_player.Opponent (Two_player.Fire (0, 0)));
  ignore (Two_player.apply game Two_player.Me (Two_player.Fire (2, 3)));
  assert_equal None (Two_player.winner game);
  ignore (Two_player.apply game Two_player.Opponent (Two_player.Fire (0, 1)));
  (match Two_player.apply game Two_player.Me (Two_player.Fire (2, 4)) with
  | Two_player.Struck (Board.Sunk (_, true)) -> ()
  | _ -> assert_failure "Final golden hit should sink it");
  assert_equal (Some Two_player.Me) (Two_player.winner game);
  (match Board.cell_at_own theirs 7 7 with
  | Board.Occupied (_, false) -> ()
  | _ -> assert_failure "Non-golden ship should remain afloat")

let suite =
  "golden ship visibility and victory"
  >::: [ "owner sees golden ship; opponent does not"
         >:: test_golden_visible_only_to_owner;
         "partial hit displays only fire" >:: test_partial_hit_does_not_reveal_gold;
         "radar hides golden status" >:: test_radar_does_not_reveal_golden_status;
         "golden trophy only after full sinking"
         >:: test_gold_revealed_when_entire_ship_sinks;
         "both golden ships have matching lengths"
         >:: test_matching_golden_lengths;
         "multiplayer winner requires full sinking"
         >:: test_multiplayer_win_only_after_full_sinking ]

let () = run_test_tt_main suite
