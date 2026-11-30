let sockaddr_of_ip_port ip port =
  Unix.ADDR_INET (Unix.inet_addr_of_string ip, port)

let accepted_status = "GAMEPLAY_ACCEPTED"
let rejected_status = "GAMEPLAY_REJECTED"

type player_type =
  | Server
  | Client

(* Provisional board settings: I copied these from game.ml but i think these
   should perhaps be exposed in game.mli??? - Ethan *)
let board_size = 10
let ship_lengths = [ 5; 4; 3; 3; 2 ]

let get_own_ship_placements () =
  match Cli.read_ship_placements board_size ship_lengths with
  | Some ships -> ships
  | None -> failwith "no ship placed"

(** [run ~starts opponent_in opponent_out] is a placeholder for 2-player
    gameplay with opponent in- and out-channels. The [~start] labeled bool
    argument indicates whether the current player will have the first turn.
    NOTE: maybe this belongs in game.ml??? - Ethan *)
let run ~starts opponent_in opponent_out = failwith "2-player not implemented"

(** [server_handle_client gameplay_started client_addr (client_in, client_out)]
    handles any server connections to clients. *)
let server_handle_client gameplay_started client_addr (client_in, client_out) =
  if !gameplay_started then
    let%lwt () = Lwt_io.write_line client_out rejected_status in
    Lwt.return ()
  else (
    gameplay_started := true;
    let%lwt () = Lwt_io.write_line client_out accepted_status in

    let%lwt () = Lwt_io.printl "An opponent joined your game!" in
    let%lwt () = Lwt_io.flush_all () in
    let own_ships = get_own_ship_placements () in
    let%lwt opponent_ships_json_string = Lwt_io.read_line client_in in
    let opponent_ships =
      match
        Board.Ship.ship_list_of_json_string_opt opponent_ships_json_string
      with
      | Some ships -> ships
      | None -> failwith "unexpected ship placements from opponent"
    in
    let%lwt () =
      Lwt_io.printf "own ships: %s\n"
        (Board.Ship.json_string_of_ship_list own_ships)
    in
    let%lwt () =
      Lwt_io.printf "opponent ships: %s\n"
        (Board.Ship.json_string_of_ship_list opponent_ships)
    in
    let%lwt () = Lwt_io.flush client_out in
    run ~starts:true client_in client_out)

let server addr =
  let gameplay_started = ref false in
  let%lwt server =
    Lwt_io.establish_server_with_client_address addr
      (server_handle_client gameplay_started)
  in
  let forever, _ = Lwt.wait () in
  forever

(** [client_handle_server (server_in, server_out)] handles a client's connection
    to the server. *)
let client_handle_server (server_in, server_out) =
  let%lwt status = Lwt_io.read_line_opt server_in in
  match status with
  | Some status when status = accepted_status ->
      let%lwt () = Lwt_io.printl "Joined game!" in
      let%lwt () = Lwt_io.flush Lwt_io.stdout in
      let ships = get_own_ship_placements () in
      let%lwt () = Lwt_io.printl "Waiting for game to start..." in
      let%lwt () =
        Lwt_io.write_line server_out (Board.Ship.json_string_of_ship_list ships)
      in
      let%lwt () = Lwt_io.flush server_out in
      let%lwt () = Lwt_io.flush Lwt_io.stdout in
      run ~starts:false server_in server_out
  | Some status when status = rejected_status -> Lwt_io.printl status
  | _ -> Lwt.fail_with "Server closed the connection."

let client addr = Lwt_io.with_connection addr client_handle_server

let run_two_player player =
  (* NOTE: this is a placeholder address which hosts the server on user's own
     machine on port 5000. Will be modified once parsing of command-line
     arguments for host address is implemented. *)
  let addr = sockaddr_of_ip_port "127.0.0.1" 5000 in
  let p_main =
    match player with
    | Server -> server addr
    | Client -> client addr
  in
  Lwt_main.run p_main
