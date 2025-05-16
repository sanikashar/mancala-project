(** A client-side board. *)
module ClientBoard = struct
  type t = { pits : int array }

  let create pits_array = { pits = pits_array }
  let marbles_at_pos pos board = board.pits.(pos)

  (* Draw the board - this is a client-side implementation that emulates the
     server's Board.draw *)
  let draw board (player : int) : string =
    ANSITerminal.erase Above;
    ANSITerminal.set_cursor 0 0;
    let buf = Buffer.create 1024 in
    let marble_symbol = "◉" in
    let repeat_marble n =
      String.concat "" (List.init n (fun _ -> marble_symbol))
    in
    let pad s width =
      let len = String.length s in
      if len >= width then s
      else s ^ String.concat "" (List.init (width - len) (fun _ -> " "))
    in

    let draw_vertical_store count is_player1 =
      let border = " -------------" in
      Buffer.add_string buf ("\t" ^ border ^ "\n");
      for row = 0 to 4 do
        let symbols =
          let total = min 20 count in
          let start = row * 4 in
          if start >= total then ""
          else
            let len = min 4 (total - start) in
            repeat_marble len
        in
        Buffer.add_string buf (Printf.sprintf "\t| %-10s |\n" (pad symbols 10))
      done;
      Buffer.add_string buf ("\t" ^ border ^ "\n")
    in

    let left_store = board.pits.(7) in
    draw_vertical_store left_store (player = 2);

    let p1_index = ref 6 in
    let p2_index = ref 8 in
    while !p1_index >= 1 && !p2_index <= 13 do
      Buffer.add_string buf
        ((if player = 2 then string_of_int (!p2_index - 7) else "")
        ^ "\t\t"
        ^ (if player = 1 then string_of_int !p1_index else "")
        ^ "\n");

      Buffer.add_string buf " -----------\t -----------\n";

      for row = 0 to 2 do
        let draw_row count =
          let start = row * 6 in
          let len = min 6 (max 0 (count - start)) in
          repeat_marble len
        in
        let left_marbles = draw_row board.pits.(!p2_index) in
        let right_marbles = draw_row board.pits.(!p1_index) in
        Buffer.add_string buf
          (Printf.sprintf "| %-10s |\t| %-10s |\n" (pad left_marbles 10)
             (pad right_marbles 10))
      done;

      Buffer.add_string buf " -----------\t -----------\n";

      p1_index := !p1_index - 1;
      p2_index := !p2_index + 1
    done;

    let right_store = board.pits.(0) in
    draw_vertical_store right_store (player = 1);

    Buffer.contents buf
end

(** [parse_board_to_array board_data] parses a board string received from the
    server and returns a 14-element array representing the board state. *)
let parse_board_to_array board_data =
  let pits = Array.make 14 0 in
  let pit_strings = String.split_on_char ',' board_data in
  List.iter
    (fun pit_str ->
      match String.split_on_char ':' pit_str with
      | [ pos_str; marbles_str ] ->
          let pos = int_of_string pos_str in
          let marbles = int_of_string marbles_str in
          pits.(pos) <- marbles
      | _ -> ())
    pit_strings;
  pits

(** [handle_server_msg msg in_chan out_chan] handles a server message [msg],
    using [in_chan] and [out_chan] for reading/writing to the server. *)
let handle_server_msg msg in_chan out_chan =
  (* Split by pipe delimiter *)
  let tokens = String.split_on_char '|' msg in

  match tokens with
  | "WELCOME" :: player_num_str :: _ ->
      Lwt_io.printf "Connected as Player %s\n" player_num_str
  | "GAMESTATE" :: my_player_str :: current_player_str :: board_data :: _ ->
      let my_player = int_of_string my_player_str in
      let current_player = int_of_string current_player_str in
      let pits_array = parse_board_to_array board_data in
      let client_board = ClientBoard.create pits_array in

      ANSITerminal.set_cursor 0 0;
      ANSITerminal.erase Below;
      (* Generate the board display as a string and print it using Lwt *)
      let board_display = ClientBoard.draw client_board my_player in
      let%lwt () = Lwt_io.printl board_display in

      (* Handle player move or waiting message *)
      if my_player = current_player then
        let%lwt () = Lwt_io.printf "Your turn! Choose a pit (1-6): " in
        let%lwt () = Lwt_io.flush Lwt_io.stdout in
        let%lwt move = Lwt_io.read_line Lwt_io.stdin in
        Lwt_io.write_line out_chan ("MOVE|" ^ move)
      else Lwt_io.printl "Waiting for other player's move..."
  | "ERROR" :: error_msg :: _ ->
      let%lwt () =
        Lwt_io.printf "Error: %s\n" (String.concat " " (List.tl tokens))
      in
      Lwt.return (exit 0)
  | "INFO" :: info_msg :: _ ->
      Lwt_io.printf "Info: %s\n" (String.concat " " (List.tl tokens))
  | "GAMEOVER" :: winner :: message :: _ ->
      let%lwt () =
        Lwt_io.printf "Game over! %s\n" (String.concat " " (List.tl tokens))
      in
      let%lwt () = Lwt_io.printl "Press Enter to exit..." in
      let%lwt _ = Lwt_io.read_line Lwt_io.stdin in
      Lwt.return (exit 0)
  | _ -> Lwt_io.printf "Unrecognized message from server: %s\n" msg
[@@coverage off]

(** [connect addr port] connects to the server at IP address [addr] and port
    [port], and starts the client loop. *)
let connect addr port =
  try%lwt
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
          | exn -> Lwt_io.printf "Error: %s\n" (Printexc.to_string exn)
        in
        client_loop ())
  with e ->
    let%lwt () = Lwt_io.printf "Error: Unable to connect to server.\n" in
    Lwt.return (exit 1)
[@@coverage off]

(** [run_client ()] parses command-line arguments, optionally prompts the user
    for a new address or port, and runs the client. *)
let run_client () =
  let addr = ref "127.0.0.1" in
  let port = ref 9000 in

  let speclist =
    [
      ("-addr", Arg.Set_string addr, "Server address (default: 127.0.0.1)");
      ("-port", Arg.Set_int port, "Server port (default: 9000)");
    ]
  in

  let usage_msg = "Usage: mancala_client [-addr address] [-port port]" in
  Arg.parse speclist (fun _ -> ()) usage_msg;

  print_endline
    ("Current address is " ^ !addr ^ ". Press Enter to keep or type a new one:");
  let user_addr = read_line () in
  if user_addr <> "" then addr := user_addr;

  print_endline
    ("Current port is " ^ string_of_int !port
   ^ ". Press Enter to keep or type a new one:");
  let user_port = read_line () in
  (if user_port <> "" then
     try port := int_of_string user_port
     with Failure _ ->
       Printf.printf "Invalid port. Keeping default: %d\n" !port);

  Lwt_main.run (connect !addr !port)
[@@coverage off]
