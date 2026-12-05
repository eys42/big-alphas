let sockaddr_of_ip_port ip port =
  Unix.ADDR_INET (Unix.inet_addr_of_string ip, port)

let accepted_status = "GAMEPLAY_ACCEPTED"
let rejected_status = "GAMEPLAY_REJECTED"

type player_type =
  | Server
  | Client

(* Provisional board settings: I copied these from game.ml but i think these
   should perhaps be exposed in game.mli??? - Ethan. Radar needs to be added as
   well - Kanat *)

let board_size = 10
let ship_lengths = [ 5; 4; 3; 3; 2 ]

let get_own_ship_placements () =
  match Cli.read_ship_placements board_size ship_lengths with
  | Some ships -> ships
  | None -> failwith "no ship placed"

(** [show_boards game] prints this player's board and what they know of the
    opponent's. *)
let show_boards game =
  Display.print_multiplayer_boards (Two_player.my_board game)
    (Two_player.opponent_board game);
  flush stdout

(** [say message] prints [message] and a newline right away. Gameplay prints
    through the standard library, as [Cli] and [Display] do, so that output from
    all three stays in order. *)
let say message =
  print_endline message;
  flush stdout

(** [discard_pending_input ()] discards anything the player typed while they
    were waiting for the opponent, so that it is not read as a move. It does
    nothing if the standard input is not a terminal. *)
let discard_pending_input () =
  try Unix.tcflush Unix.stdin Unix.TCIFLUSH with Unix.Unix_error _ -> ()

(** [play game opponent_in opponent_out] runs turn-based gameplay on [game]
    until it ends, a player leaves, or the connection fails. On the player's own
    turn it reads a command, applies it to [game], shows the result, and then
    sends the action to the opponent. On the opponent's turn it waits for their
    action, applies it, and shows the result. Anything typed while waiting is
    discarded. *)
let play game opponent_in opponent_out =
  let send action =
    let%lwt () = Lwt_io.write_line opponent_out (Two_player.encode action) in
    Lwt_io.flush opponent_out
  in
  let finish message =
    show_boards game;
    say message;
    Lwt.return_unit
  in
  say
    "🌟 marks your golden ship. Both golden ships have the same length. Sink \
     every segment of the opponent's golden ship to win!";
  let rec loop () =
    match Two_player.winner game with
    | Some Two_player.Me ->
        if Board.golden_ship_sunk (Two_player.opponent_board game) then
          finish "\nYou win! You sank your opponent's golden ship!"
        else finish "\nYou win! All of your opponent's ships have been sunk."
    | Some Two_player.Opponent ->
        if Board.golden_ship_sunk (Two_player.my_board game) then
          finish "\nYou lose! Your golden ship was sunk!"
        else finish "\nYou lose. All of your ships have been sunk."
    | None -> (
        match Two_player.turn game with
        | Two_player.Me -> my_turn ()
        | Two_player.Opponent -> their_turn ())
  and my_turn () =
    show_boards game;
    Display.print_turn_status true;
    let nukes = Two_player.nukes game Two_player.Me in
    if nukes > 0 then
      Printf.printf "You have %d nuke(s); type 'nuke ROW COL' to use one.\n"
        nukes;
    let radars = Two_player.radars game Two_player.Me in
    if radars > 0 then
      Printf.printf "You have %d radar(s); type 'radar ROW COL' to use one.\n"
        radars;
    flush stdout;
    prompt ()
  and prompt () =
    discard_pending_input ();
    match Cli.read_command () with
    | Cli.Attack (row, col) -> take (Two_player.Fire (row, col))
    | Cli.Nuke (row, col) -> take (Two_player.Nuke_at (row, col))
    | Cli.Radar (row, col) -> take (Two_player.Radar_at (row, col))
    | Cli.Show_board ->
        show_boards game;
        prompt ()
    | Cli.Help ->
        Cli.print_multiplayer_help ();
        flush stdout;
        prompt ()
    | Cli.Invalid message ->
        say message;
        prompt ()
    | Cli.Quit ->
        let%lwt () = send Two_player.Leave in
        say "\nYou left the game.";
        Lwt.return_unit
  and take action =
    match Two_player.apply game Two_player.Me action with
    | outcome ->
        say ("\n" ^ Two_player.describe "You" action outcome);
        let%lwt () = send action in
        loop ()
    | exception Invalid_argument message ->
        say message;
        prompt ()
  and their_turn () =
    show_boards game;
    Cli.print_waiting ();
    flush stdout;
    let%lwt line = Lwt_io.read_line_opt opponent_in in
    match Option.map Two_player.decode line with
    | None ->
        say "\nYour opponent disconnected.";
        Lwt.return_unit
    | Some (Some Two_player.Leave) ->
        say "\nYour opponent left the game.";
        Lwt.return_unit
    | Some (Some action) -> (
        match Two_player.apply game Two_player.Opponent action with
        | outcome ->
            say ("\n" ^ Two_player.describe "Opponent" action outcome);
            loop ()
        | exception Invalid_argument message ->
            say
              ("\nYour opponent sent an invalid move (" ^ message
             ^ "). Ending the game.");
            Lwt.return_unit)
    | Some None ->
        say
          "\n\
           Received an unrecognized message from your opponent. Ending the \
           game.";
        Lwt.return_unit
  in
  try%lwt loop () with
  | Unix.Unix_error _ | End_of_file | Lwt_io.Channel_closed _ ->
      say "\nThe connection to your opponent was lost.";
      Lwt.return_unit
  | exn -> Lwt.fail exn

(** [server_handle_client gameplay_started wake_finished client_addr (client_in,
     client_out)] handles any server connections to clients. The first client to
    connect plays the game. [wake_finished] is called once that game is over. *)
let server_handle_client gameplay_started wake_finished client_addr
    (client_in, client_out) =
  if !gameplay_started then
    let%lwt () = Lwt_io.write_line client_out rejected_status in
    let%lwt () = Lwt_io.flush_all () in
    Lwt.return ()
  else (
    gameplay_started := true;
    (try%lwt
       let%lwt () = Lwt_io.write_line client_out accepted_status in

       let%lwt () = Lwt_io.printl "An opponent joined your game!" in
       let%lwt () = Lwt_io.flush_all () in
       let own_ships = get_own_ship_placements () in
       let%lwt () =
         Lwt_io.printl "Waiting for your opponent to place their ships..."
       in
       let%lwt () = Lwt_io.flush_all () in
       let%lwt opponent_ships_json_string = Lwt_io.read_line client_in in
       let opponent_ships =
         match
           Board.Ship.ship_list_of_json_string_opt opponent_ships_json_string
         with
         | Some ships -> ships
         | None -> failwith "unexpected ship placements from opponent"
       in
       (* The host chooses one common golden ship length before creating the
          boards. Each side independently gets one golden ship of that length. *)
       let rng = Random.State.make [| Random.bits () |] in
       let golden_length =
         List.nth ship_lengths (Random.State.int rng (List.length ship_lengths))
       in
       let own_ships = Board.assign_golden_ship rng golden_length own_ships in
       let opponent_ships =
         Board.assign_golden_ship rng golden_length opponent_ships
       in
       (* The host creates both boards because placing treasure chests is random
          and must only happen once, then sends them to the guest so both
          players hold copies of the same game state. *)
       let own_board = Board.init board_size own_ships (Random.bits ()) in
       let opponent_board =
         Board.init board_size opponent_ships (Random.bits ())
       in
       let%lwt () =
         Lwt_io.write_line client_out
           (Board.json_string_of_board own_board own_ships)
       in
       let%lwt () =
         Lwt_io.write_line client_out
           (Board.json_string_of_board opponent_board opponent_ships)
       in
       let%lwt () = Lwt_io.flush client_out in
       let%lwt () = Lwt_io.flush_all () in
       play
         (Two_player.create ~starts:true own_board opponent_board)
         client_in client_out
     with
    | Unix.Unix_error _ | End_of_file | Lwt_io.Channel_closed _ ->
        say "\nThe connection to your opponent was lost.";
        Lwt.return ()
    | _ ->
        say "\nAn unexpected error occurred.";
        Lwt.return ())
      [%finally
        Lwt.wakeup_later wake_finished ();
        Lwt.return_unit])

let server addr =
  let gameplay_started = ref false in
  let finished, wake_finished = Lwt.wait () in
  let%lwt server =
    Lwt_io.establish_server_with_client_address addr
      (server_handle_client gameplay_started wake_finished)
  in
  let%lwt () = finished in
  Lwt_io.shutdown_server server

(** [client_handle_server (server_in, server_out)] handles a client's connection
    to the server. *)
let client_handle_server (server_in, server_out) =
  let%lwt status = Lwt_io.read_line_opt server_in in
  match status with
  | Some status when status = accepted_status -> (
      let%lwt () = Lwt_io.printl "Joined game!" in
      let%lwt () = Lwt_io.flush Lwt_io.stdout in
      let ships = get_own_ship_placements () in
      let%lwt () = Lwt_io.printl "Waiting for game to start..." in
      let%lwt () =
        Lwt_io.write_line server_out (Board.Ship.json_string_of_ship_list ships)
      in
      let%lwt () = Lwt_io.flush server_out in
      let%lwt () = Lwt_io.flush Lwt_io.stdout in
      (* The host replies with both boards: its own, then ours. *)
      let%lwt host_board_json = Lwt_io.read_line_opt server_in in
      let%lwt own_board_json = Lwt_io.read_line_opt server_in in
      match (host_board_json, own_board_json) with
      | Some host_json, Some own_json -> (
          match
            ( Board.board_of_json_string_opt host_json,
              Board.board_of_json_string_opt own_json )
          with
          | Some host_board, Some own_board ->
              play
                (Two_player.create ~starts:false own_board host_board)
                server_in server_out
          | _ -> Lwt.fail_with "unexpected game state from the host")
      | _ -> Lwt.fail_with "Server closed the connection.")
  | Some status when status = rejected_status ->
      say "This game is full.";
      Lwt.return ()
  | _ -> Lwt.fail_with "Server closed the connection."

let client addr = Lwt_io.with_connection addr client_handle_server

let run_two_player ?(host_ip = "127.0.0.1") player =
  (* Treasure chests are placed from a random seed. *)
  Random.self_init ();
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  (* NOTE: this is a placeholder address which hosts the server on user's own
     machine on port 5000. Will be modified once parsing of command-line
     arguments for host address is implemented. *)
  let port = 5000 in
  let p_main =
    try%lwt
      match player with
      | Server -> server (sockaddr_of_ip_port "127.0.0.1" port)
      | Client -> client (sockaddr_of_ip_port host_ip port)
    with
    | Unix.Unix_error _ ->
        say "\nThe connection to your opponent was lost.";
        Lwt.return ()
    | _ ->
        say "\nAn unexpected error occurred.";
        Lwt.return ()
  in
  try Lwt_main.run p_main
  with exn -> print_endline "\nAn unexpected error occurred."
