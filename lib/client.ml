open Lwt
open Lwt_io
open Lwt.Infix

(* Client representation of the game board *)
module ClientBoard = struct
  type t = { pits : int array }

  let create pits_array = { pits = pits_array }
  let marbles_at_pos pos board = board.pits.(pos)

  (* Draw the board - this is a client-side implementation that emulates the
     server's Board.draw *)
  let draw board player =
    print_endline "\n    Player 2";
    print_endline "  -----------------------------";
    (* Player 2's pits (12-7) *)
    Printf.printf "  | %2d | %2d | %2d | %2d | %2d | %2d |\n" board.pits.(12)
      board.pits.(11) board.pits.(10) board.pits.(9) board.pits.(8)
      board.pits.(7);
    (* Stores *)
    Printf.printf "%2d|                           |%2d\n" board.pits.(13)
      board.pits.(6);
    (* Player 1's pits (0-5) *)
    Printf.printf "  | %2d | %2d | %2d | %2d | %2d | %2d |\n" board.pits.(0)
      board.pits.(1) board.pits.(2) board.pits.(3) board.pits.(4) board.pits.(5);
    print_endline "  -----------------------------";

    (* Display pit selection numbers for the current player *)
    if player = 1 then print_endline "    1   2   3   4   5   6"
    else if player = 2 then print_endline "    6   5   4   3   2   1";
    print_endline ""
end

(* Parse board state from server message *)
let parse_board_to_array board_data =
  (* Parse pit data format: "0:4,1:4,2:4..." into an array *)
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

(* Parse and handle server message *)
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

      (* Use our client-side board drawing function *)
      let%lwt () = Lwt.return (ClientBoard.draw client_board my_player) in

      let%lwt () =
        if my_player = current_player then
          let%lwt () = Lwt_io.printf "Your turn! Choose a pit (1-6): " in
          let%lwt () = Lwt_io.flush Lwt_io.stdout in
          let%lwt move = Lwt_io.read_line Lwt_io.stdin in
          Lwt_io.write_line out_chan ("MOVE|" ^ move)
        else Lwt_io.printl "Waiting for other player's move..."
      in
      Lwt.return_unit
  | "ERROR" :: error_msg :: _ -> Lwt_io.printlf "Error: %s" (" " ^ error_msg)
  | "INFO" :: info_msg :: _ -> Lwt_io.printlf "Info: %s" (" " ^ info_msg)
  | "GAMEOVER" :: winner :: message :: _ ->
      let%lwt () = Lwt_io.printlf "Game over! %s" message in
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

  Lwt_main.run (connect !addr !port)
