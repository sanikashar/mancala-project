open Board

(* Reference to the current board state *)
let current_board = ref None

(* Parse board state from server message and convert to Board.apply_board_state
   format *)
let parse_board_state board_data =
  let pit_strings = String.split_on_char ',' board_data in
  List.fold_left
    (fun acc pit_str ->
      match String.split_on_char ':' pit_str with
      | [ pos_str; count_str ] ->
          (int_of_string pos_str, int_of_string count_str) :: acc
      | _ -> acc)
    [] pit_strings

(* Parse and handle server message *)
let handle_server_msg msg in_chan out_chan =
  (* Split by pipe delimiter *)
  let tokens = String.split_on_char '|' msg in

  match tokens with
  | "WELCOME" :: player_num_str :: _ ->
      Lwt_io.printf "Connected as Player %s\n" player_num_str
  | "GAMESTATE" :: my_player_str :: current_player_str :: board_data :: mode_str
    :: _ ->
      let my_player = int_of_string my_player_str in
      let current_player = int_of_string current_player_str in
      print_endline "about to initialize Board";
      let client_board =
        match !current_board with
        | Some board -> board
        | None ->
            (* Create an initial board *)
            let marbles_per_pit =
              let first_pit =
                match String.split_on_char ',' board_data with
                | pit_str :: _ -> (
                    match String.split_on_char ':' pit_str with
                    | [ _; count_str ] -> int_of_string count_str
                    | _ -> 4)
                | [] -> 4
              in
              first_pit * 12
            in
            let board = initialize_board marbles_per_pit mode_str in
            current_board := Some board;
            print_endline "initialized Board";
            board
      in

      (* Parse and apply the board state *)
      let _board_state = parse_board_state board_data in

      (* Draw the board using the Board.draw function *)
      let%lwt () = Lwt.return (draw client_board my_player) in

      let%lwt () =
        if my_player = current_player then
          let%lwt () = Lwt_io.printf "Your turn! Choose a pit (1-6): " in
          let%lwt () = Lwt_io.flush Lwt_io.stdout in
          let%lwt move = Lwt_io.read_line Lwt_io.stdin in
          Lwt_io.write_line out_chan ("MOVE|" ^ move)
        else Lwt_io.printl "Waiting for other player's move..."
      in
      Lwt.return_unit
  | "ERROR" :: error_msg :: _ -> (
      match error_msg with
      | "Unix.Unix_error(Unix.ECONNREFUSED, \"connect\", \"\")" ->
          Lwt_io.printlf "Error: Server not found."
      | _ -> Lwt_io.printlf "Error: %s" (String.concat " " (List.tl tokens)))
  | "INFO" :: info_msg :: _ ->
      Lwt_io.printlf "Info: %s" (String.concat " " (List.tl tokens))
  | "GAMEOVER" :: winner :: message :: _ ->
      let%lwt () =
        Lwt_io.printlf "Game over! %s" (String.concat " " (List.tl tokens))
      in
      let%lwt () = Lwt_io.printlf "Press Enter to exit..." in
      let%lwt _ = Lwt_io.read_line Lwt_io.stdin in
      exit 0
  | _ -> Lwt_io.printlf "Unrecognized message from server: %s" msg

(* Connects to the server at [addr] and [port] and returns input/output
   channels *)
let connect addr port =
  let sockaddr = Unix.ADDR_INET (Unix.inet_addr_of_string addr, port) in

  let%lwt () = Lwt_io.printl "Connecting to Mancala server..." in

  Lwt_io.with_connection sockaddr (fun (in_chan, out_chan) ->
      let%lwt () = Lwt_io.printl "Connected! Waiting for other player..." in

      let rec client_loop () =
        try%lwt
          let%lwt line = Lwt_io.read_line in_chan in
          let%lwt () = handle_server_msg line in_chan out_chan in
          client_loop ()
        with
        | End_of_file -> Lwt_io.printl "Server closed the connection."
        | exn -> Lwt_io.printlf "Error: %s" (Printexc.to_string exn)
      in
      client_loop ())

(* Interactive client function that properly handles user input *)
let interactive_client () =
  ANSITerminal.print_string [ ANSITerminal.Bold ] "\nConnect to Server:\n";
  let%lwt () =
    Lwt_io.printf "Enter the server address (default: 127.0.0.1): "
  in
  let%lwt () = Lwt_io.flush Lwt_io.stdout in
  let%lwt addr_input = Lwt_io.read_line Lwt_io.stdin in

  (* Use default if input is empty *)
  let addr = if addr_input = "" then "127.0.0.1" else addr_input in

  let%lwt () = Lwt_io.printf "Enter the port number (default: 9000): " in
  let%lwt () = Lwt_io.flush Lwt_io.stdout in
  let%lwt port_input = Lwt_io.read_line Lwt_io.stdin in

  (* Use default if input is empty or parse port number *)
  let port =
    if port_input = "" then 9000
    else try int_of_string port_input with _ -> 9000
  in

  connect addr port

(* Main client function *)
let run_client () =
  (* Create a promise for the interactive client *)
  let client_promise = interactive_client () in

  (* Run the client with Lwt *)
  Lwt_main.run client_promise
