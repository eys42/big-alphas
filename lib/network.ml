let sockaddr_of_ip_port ip port =
  Unix.ADDR_INET (Unix.inet_addr_of_string ip, port)

let accepted_status = "GAMEPLAY_ACCEPTED"
let rejected_status = "GAMEPLAY_REJECTED"

type player_type =
  | Server
  | Client

let run ~starts opponent_in opponent_out = failwith "not implemented"

let server_handle_client gameplay_started client_addr (client_in, client_out) =
  if !gameplay_started then
    let%lwt () = Lwt_io.write_line client_out rejected_status in
    Lwt.return ()
  else (
    gameplay_started := true;
    let%lwt () = Lwt_io.write_line client_out accepted_status in
    let%lwt () = Lwt_io.printl "An opponent joined your game!" in
    run ~starts:true client_in client_out)

let server addr =
  let gameplay_started = ref false in
  let%lwt server =
    Lwt_io.establish_server_with_client_address addr
      (server_handle_client gameplay_started)
  in
  let forever, _ = Lwt.wait () in
  forever

let client_handle_server (server_in, server_out) =
  let%lwt status = Lwt_io.read_line_opt server_in in
  match status with
  | Some status when status = accepted_status ->
      let%lwt () = Lwt_io.printl "Joined game!" in
      run ~starts:false server_in server_out
  | Some status when status = rejected_status -> Lwt_io.printl status
  | _ -> Lwt.fail_with "Server closed the connection."

let client addr = Lwt_io.with_connection addr client_handle_server

(** [establish_two_player player] starts a server if [player = Server] and
    connects to a server if [player = Client]. NOTE: probably need an argument
    for the address later on. *)
let establish_two_player player =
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
