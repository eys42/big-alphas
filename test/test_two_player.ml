open OUnit2
open Big_alphas

(** A 6x6 game where the host's single ship covers (0,0) and (0,1) and the
    guest's covers (3,3) and (4,3). *)
let size = 6

let ship_host = Board.Ship.create (0, 0) Board.East 2
let ship_guest = Board.Ship.create (3, 3) Board.South 2

(** [boards ()] is a fresh pair of identical-state boards, [(host, guest)]. *)
let boards () =
  (Board.init size [ ship_host ] 1, Board.init size [ ship_guest ] 2)

(** [make ()] is the two players' copies of one game as [(host, guest)]. Each
    copy has its own boards (as the two machines would). *)
let make () =
  let host_mine, host_theirs = boards () in
  let guest_theirs, guest_mine = boards () in
  ( Two_player.create ~starts:true host_mine host_theirs,
    Two_player.create ~starts:false guest_mine guest_theirs )

(** [host_move (host, guest) action] has the host take [action], and the guest
    receive it, checks that both copies agree on the result, and returns it. *)
let host_move (host, guest) action =
  let sent = Two_player.apply host Two_player.Me action in
  let received = Two_player.apply guest Two_player.Opponent action in
  assert_equal sent received;
  sent

(** [guest_move (host, guest) action] is [host_move] but with the roles
    reversed. *)
let guest_move (host, guest) action =
  let sent = Two_player.apply guest Two_player.Me action in
  let received = Two_player.apply host Two_player.Opponent action in
  assert_equal sent received;
  sent

(** [find_cell board pred] is the first [(row, col)] of [board] whose own-board
    cell satisfies [pred]. *)
let find_cell board pred =
  let n = Board.dim board in
  let rec go row col =
    if row >= n then failwith "no such cell"
    else if col >= n then go (row + 1) 0
    else if pred (Board.cell_at_own board row col) then (row, col)
    else go row (col + 1)
  in
  go 0 0

let is_hit = function
  | Two_player.Struck (Board.Occupied (_, true)) -> true
  | _ -> false

let is_sunk = function
  | Two_player.Struck (Board.Sunk _) -> true
  | _ -> false

let test_starting_state _ =
  let host, guest = make () in
  assert_equal Two_player.Me (Two_player.turn host);
  assert_equal Two_player.Opponent (Two_player.turn guest);
  assert_equal None (Two_player.winner host);
  assert_equal None (Two_player.winner guest);
  List.iter
    (fun game ->
      assert_equal 0 (Two_player.nukes game Two_player.Me);
      assert_equal 0 (Two_player.nukes game Two_player.Opponent))
    [ host; guest ]

(** A miss passes the turn on both sides. *)
let test_miss_passes_turn _ =
  let host, guest = make () in
  let row, col =
    find_cell (Two_player.opponent_board host) (fun cell -> cell = Board.Empty)
  in
  assert_equal (Two_player.Struck Board.Miss)
    (host_move (host, guest) (Two_player.Fire (row, col)));
  assert_equal Two_player.Opponent (Two_player.turn host);
  assert_equal Two_player.Me (Two_player.turn guest)

(** Players alternate, and sinking the last ship wins on both sides. *)
let test_hit_sink_win _ =
  let host, guest = make () in
  assert_bool "host hits"
    (is_hit (host_move (host, guest) (Two_player.Fire (3, 3))));
  assert_bool "guest hits"
    (is_hit (guest_move (host, guest) (Two_player.Fire (0, 0))));
  assert_equal None (Two_player.winner host);
  assert_bool "host sinks"
    (is_sunk (host_move (host, guest) (Two_player.Fire (4, 3))));
  assert_equal (Some Two_player.Me) (Two_player.winner host);
  assert_equal (Some Two_player.Opponent) (Two_player.winner guest);
  assert_raises (Invalid_argument "Game has already ended") (fun () ->
      Two_player.apply host Two_player.Me (Two_player.Fire (5, 5)))

(** Moves that are not allowed raise an [Invalid_argument] and leave the game
    unchanged. *)
let test_invalid_moves _ =
  let host, guest = make () in
  assert_raises (Invalid_argument "It is not this player's turn") (fun () ->
      Two_player.apply guest Two_player.Me (Two_player.Fire (0, 0)));
  assert_raises (Invalid_argument "It is not this player's turn") (fun () ->
      Two_player.apply host Two_player.Opponent (Two_player.Fire (0, 0)));
  List.iter
    (fun (row, col) ->
      assert_raises
        (Invalid_argument "Invalid or previously attacked coordinate")
        (fun () ->
          Two_player.apply host Two_player.Me (Two_player.Fire (row, col))))
    [ (-1, 0); (0, -1); (size, 0); (0, size) ];
  assert_raises (Invalid_argument "No nukes available") (fun () ->
      Two_player.apply host Two_player.Me (Two_player.Nuke_at (2, 2)));
  assert_raises (Invalid_argument "Leaving the game is not an attack")
    (fun () -> Two_player.apply host Two_player.Me Two_player.Leave);
  (* None of that changed anything. *)
  assert_equal Two_player.Me (Two_player.turn host);
  assert_bool "host can still hit"
    (is_hit (host_move (host, guest) (Two_player.Fire (3, 3))))

(** A cell that has been struck cannot be struck again. *)
let test_repeated_strike _ =
  let host, guest = make () in
  ignore (host_move (host, guest) (Two_player.Fire (3, 3)));
  ignore (guest_move (host, guest) (Two_player.Fire (0, 0)));
  assert_raises (Invalid_argument "Invalid or previously attacked coordinate")
    (fun () -> Two_player.apply host Two_player.Me (Two_player.Fire (3, 3)));
  assert_equal Two_player.Me (Two_player.turn host)

(** Opening the nuke chest gives a nuke on both sides. A nuke blasts a 3x3 area
    and is used up. *)
let test_nuke _ =
  let host, guest = make () in
  let row, col =
    find_cell (Two_player.opponent_board host) (fun cell ->
        cell = Board.Treasure_chest (Board.Nuke, false))
  in
  ignore (host_move (host, guest) (Two_player.Fire (row, col)));
  assert_equal 1 (Two_player.nukes host Two_player.Me);
  assert_equal 1 (Two_player.nukes guest Two_player.Opponent);
  ignore (guest_move (host, guest) (Two_player.Fire (0, 0)));
  (match host_move (host, guest) (Two_player.Nuke_at (2, 2)) with
  | Two_player.Blasted results ->
      (* nine cells, or eight if the opened chest was in the area *)
      assert_bool "blast struck the area" (List.length results >= 8)
  | Two_player.Struck _ | Two_player.Scanned _ ->
      assert_failure "expected a blast");
  assert_equal 0 (Two_player.nukes host Two_player.Me);
  assert_equal 0 (Two_player.nukes guest Two_player.Opponent);
  assert_equal Two_player.Opponent (Two_player.turn host)

(** A nuke whose center is off the board is refused and keeps the nuke. *)
let test_nuke_out_of_bounds _ =
  let host, guest = make () in
  let row, col =
    find_cell (Two_player.opponent_board host) (fun cell ->
        cell = Board.Treasure_chest (Board.Nuke, false))
  in
  ignore (host_move (host, guest) (Two_player.Fire (row, col)));
  ignore (guest_move (host, guest) (Two_player.Fire (0, 0)));
  assert_raises (Invalid_argument "Coordinates out of bounds") (fun () ->
      Two_player.apply host Two_player.Me (Two_player.Nuke_at (size, 0)));
  assert_equal 1 (Two_player.nukes host Two_player.Me);
  assert_equal Two_player.Me (Two_player.turn host)

let test_encode_decode _ =
  List.iter
    (fun action ->
      assert_equal (Some action) (Two_player.decode (Two_player.encode action)))
    [
      Two_player.Fire (3, 4);
      Two_player.Fire (0, 9);
      Two_player.Nuke_at (5, 5);
      Two_player.Leave;
    ];
  assert_equal "ATTACK 3 4" (Two_player.encode (Two_player.Fire (3, 4)));
  assert_equal "NUKE 1 2" (Two_player.encode (Two_player.Nuke_at (1, 2)));
  assert_equal "QUIT" (Two_player.encode Two_player.Leave)

let test_decode_rejects_garbage _ =
  List.iter
    (fun line -> assert_equal None (Two_player.decode line))
    [ ""; "ATTACK 1"; "ATTACK a b"; "NUKE 1 2 3"; "HELLO"; "attack 1 2" ]

let test_describe _ =
  assert_equal "You attacked (1, 2): Miss!"
    (Two_player.describe "You"
       (Two_player.Fire (1, 2))
       (Two_player.Struck Board.Miss));
  assert_equal "Opponent nuked the area around (1, 1):\n  (0, 0): Miss!"
    (Two_player.describe "Opponent"
       (Two_player.Nuke_at (1, 1))
       (Two_player.Blasted [ ((0, 0), Board.Miss) ]));
  assert_raises (Invalid_argument "Action and outcome do not match") (fun () ->
      Two_player.describe "You" (Two_player.Fire (1, 2)) (Two_player.Blasted []))

let suite =
  "Two_player"
  >::: [
         "starting state" >:: test_starting_state;
         "a miss passes the turn" >:: test_miss_passes_turn;
         "hit, sink, and win" >:: test_hit_sink_win;
         "invalid moves change nothing" >:: test_invalid_moves;
         "repeated strike" >:: test_repeated_strike;
         "nuke chest and blast" >:: test_nuke;
         "nuke out of bounds" >:: test_nuke_out_of_bounds;
         "encode and decode" >:: test_encode_decode;
         "decode rejects garbage" >:: test_decode_rejects_garbage;
         "describe" >:: test_describe;
       ]

let () = run_test_tt_main suite
