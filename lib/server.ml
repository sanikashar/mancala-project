open Lwt
open Lwt_io
open Board

type game_state = {
  board : Board.t;
  current_player : int;
  mutable player1_conn : (Lwt_io.input_channel * Lwt_io.output_channel) option;
  mutable player2_conn : (Lwt_io.input_channel * Lwt_io.output_channel) option;
  mode : string;
  marbles : int;
}

let string_of_sockaddr = function
  | Unix.ADDR_UNIX s -> "UNIX:" ^ s
  | Unix.ADDR_INET (addr, port) ->
      Printf.sprintf "%s:%d" (Unix.string_of_inet_addr addr) port

(* Initialize an empty game state *)
let create_game_state mode marbles =
  {
    board = Board.initialize_board marbles mode;
    current_player = 1;
    player1_conn = None;
    player2_conn = None;
    mode;
    marbles;
  }

let game = ref None

(* Serialize board state to send to clients *)
let serialize_game_state gs player =
  (* Serialize the board state by extracting pit contents *)
  let serialize_pit i =
    Printf.sprintf "%d:%d" i (Board.marbles_at_pos i gs.board)
  in
  let pits = List.init 14 (fun i -> i) in
  let pits_data = String.concat "," (List.map serialize_pit pits) in

  (* Include mode information *)
  Printf.sprintf "GAMESTATE|%d|%d|%s|%s" player gs.current_player pits_data
    gs.mode

let send_to_player player_num message =
  match !game with
  | None -> Lwt.return_unit
  | Some gs -> (
      let conn_opt =
        if player_num = 1 then gs.player1_conn else gs.player2_conn
      in
      match conn_opt with
      | None -> Lwt.return_unit
      | Some (_, output) ->
          let%lwt () = Lwt_io.write_line output message in
          Lwt_io.flush output)

(* Broadcast a message to both players *)
let broadcast_message message =
  let%lwt () = send_to_player 1 message in
  send_to_player 2 message

(* Process a move from a player *)
let process_move pit player_num =
  match !game with
  | None -> Lwt.return_unit
  | Some gs -> (
      if gs.current_player <> player_num then
        send_to_player player_num "ERROR|Not your turn"
      else
        try
          Lwt_io.printl "Board state before move:" >>= fun () ->
          let () = Board.draw gs.board player_num in

          let board_pos = if player_num = 1 then pit - 1 else 13 - pit in

          if Board.marbles_at_pos board_pos gs.board <= 0 then
            send_to_player player_num "ERROR|Selected pit is empty"
          else
            let extra_turn = Board.move_marbles gs.board board_pos player_num in

            let%lwt () = Lwt_io.printl "Board state after move:" in
            let () = Board.draw gs.board player_num in

            let next_player =
              if extra_turn then player_num else if player_num = 1 then 2 else 1
            in

            match Board.winner gs.board next_player with
            | None ->
                game := Some { gs with current_player = next_player };
                let%lwt () = send_to_player 1 (serialize_game_state gs 1) in
                let%lwt () = send_to_player 2 (serialize_game_state gs 2) in
                let%lwt () =
                  if extra_turn then
                    send_to_player player_num "INFO|You get another turn!"
                  else Lwt.return_unit
                in
                Lwt.return_unit
            | Some winner ->
                let result_msg =
                  if winner = 3 then "GAMEOVER|TIE|The game ended in a tie!"
                  else
                    Printf.sprintf "GAMEOVER|%d|Player %d wins!" winner winner
                in
                broadcast_message result_msg
        with Invalid_argument msg -> send_to_player player_num ("ERROR|" ^ msg))

(* Handle client messages *)
let rec handle_client_messages player_num input output =
  try%lwt
    let%lwt line = Lwt_io.read_line input in
    let tokens = String.split_on_char '|' line in

    match tokens with
    | "MOVE" :: pit_str :: _ ->
        let pit = int_of_string pit_str in
        let%lwt () = process_move pit player_num in
        handle_client_messages player_num input output
    | _ ->
        let%lwt () = send_to_player player_num "ERROR|Invalid command" in
        handle_client_messages player_num input output
  with
  | End_of_file ->
      let%lwt () =
        broadcast_message
          (Printf.sprintf "INFO|Player %d disconnected" player_num)
      in
      Lwt.return_unit
  | exn ->
      let%lwt () =
        broadcast_message
          (Printf.sprintf "ERROR|Error from Player %d: %s" player_num
             (Printexc.to_string exn))
      in
      Lwt.return_unit

(* Handle a new client connection *)
let handle_client player_num addr (input, output) =
  match !game with
  | None -> Lwt_io.printl "Error: No game initialized but client connected"
  | Some gs ->
      if player_num = 1 then gs.player1_conn <- Some (input, output)
      else gs.player2_conn <- Some (input, output);

      let%lwt () =
        Lwt_io.write_line output
          (Printf.sprintf "WELCOME|%d|You are Player %d" player_num player_num)
      in
      let%lwt () = Lwt_io.flush output in

      if gs.player1_conn <> None && gs.player2_conn <> None then begin
        let%lwt () = broadcast_message "INFO|Game starting!" in
        let%lwt () = send_to_player 1 (serialize_game_state gs 1) in
        let%lwt () = send_to_player 2 (serialize_game_state gs 2) in

        let%lwt () = Lwt_io.printl "Initial board state:" in
        let () = Board.draw gs.board 0 in

        Lwt.return_unit
      end
      else Lwt.return_unit

let rec wait_for_players server_socket player_count =
  let%lwt client_sock, client_addr = Lwt_unix.accept server_socket in
  let player_num = player_count + 1 in

  let%lwt () =
    Lwt_io.printl
      (Printf.sprintf "Player %d connected from %s" player_num
         (string_of_sockaddr client_addr))
  in

  let input, output =
    let fd = Lwt_unix.unix_file_descr client_sock in
    ( Lwt_io.of_unix_fd ~mode:Lwt_io.input fd,
      Lwt_io.of_unix_fd ~mode:Lwt_io.output fd )
  in

  let%lwt () = handle_client player_num client_addr (input, output) in

  let _ = handle_client_messages player_num input output in

  if player_num < 2 then wait_for_players server_socket player_num
  else Lwt.return_unit

(* Initialize and run the server *)
let run_server port mode marbles =
  (* Create the initial game state *)
  game := Some (create_game_state mode marbles);

  let server_sock = Lwt_unix.(socket PF_INET SOCK_STREAM 0) in
  Lwt_unix.setsockopt server_sock Lwt_unix.SO_REUSEADDR true;

  let server_addr = Unix.(ADDR_INET (inet_addr_any, port)) in
  let%lwt () = Lwt_unix.bind server_sock server_addr in
  Lwt_unix.listen server_sock 2;

  let%lwt () =
    Lwt_io.printl (Printf.sprintf "Mancala server started on port %d" port)
  in
  let%lwt () = Lwt_io.printl "Waiting for 2 players to connect..." in

  let%lwt () = wait_for_players server_sock 0 in

  fst (Lwt.wait ())

let start_server port mode marbles = Lwt_main.run (run_server port mode marbles)
