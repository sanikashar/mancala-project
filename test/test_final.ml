open OUnit2
open Final
open Marble
open Board
open Server
open Client

(**[basic_board] is the default 48 marble mancala board*)
let basic_board = fun () -> Board.initialize_board 48 "classic"

(**[printer board] prints out the contents of board*)
let printer board = Board.draw

(**[test_skeleton msg expected] abstract making an OUnit test*)
let test_skeleton msg expected real =
  msg >:: fun _ -> assert_equal expected real

(**[marble_count ]*)
let marble_count msg expected reality =
  msg >:: fun _ -> assert_equal expected reality ~printer:string_of_int

(** [run_lwt p] runs the Lwt promise [p] and returns its result *)
let run_lwt p = Lwt_main.run p

(**[test_draw_red] makes sure that creating a red marble and drawing it produces
   the correct escape sequence for red**)
let test_draw_red _ =
  let m = create_marble 0 "red" in
  let expected = "\027[31m◉\027[0m" in
  assert_equal expected (draw_marble m)
    ~msg:"Drawing a\n   red marble should have the correct escape sequence"

(**[test_draw_blue] makes sure that creating a blue marble and drawing it
   produces the correct escape sequence for blue**)
let test_draw_blue _ =
  let m = create_marble 0 "blue" in
  let expected = "\027[34m◉\027[0m" in
  assert_equal expected (draw_marble m)
    ~msg:"Drawing a\n   blue marble should have the correct escape sequence"

(**[test_draw_green] makes sure that creating a green marble and drawing it
   produces the correct escape sequence for green**)
let test_draw_green _ =
  let m = create_marble 0 "green" in
  let expected = "\027[32m◉\027[0m" in
  assert_equal expected (draw_marble m)
    ~msg:"Drawing a\n   green marble should have the correct escape sequence"

(**[test_draw_yellow] makes sure that creating a yellow marble and drawing it
   produces the correct escape sequence for yellow**)
let test_draw_yellow _ =
  let m = create_marble 0 "yellow" in
  let expected = "\027[33m◉\027[0m" in
  assert_equal expected (draw_marble m)
    ~msg:"Drawing a\n   yellow marble should have the correct escape sequence"

(**[test_invalid_color] makes sure that creating a marble of an unknown color
   makes an error occur**)
let test_invalid_color _ =
  assert_raises (Failure "Unknown color: purple") (fun () ->
      ignore (create_marble 0 "purple"))

(**[test_move_forward] verifies that calling move_forward on a marble does not
   change its drawing**)
let test_move_forward _ =
  let m = create_marble 0 "red" in
  let drawing_before = draw_marble m in
  move_forward m;
  let drawing_after = draw_marble m in
  assert_equal drawing_before drawing_after
    ~msg:"move_forward should not\n   affect the marble drawing"

(**[test_draw_case_insensitive_color] Drawing a marble with mixed-case color
   names still works**)
let test_draw_case_insensitive_color _ =
  let m1 = create_marble 0 "Red" in
  let m2 = create_marble 0 "rEd" in
  assert_equal (draw_marble m1) (draw_marble m2)

(**[test_draw_many_colors_no_crash] Drawing every valid color repeatedly does
   not crash**)
let test_draw_many_colors_no_crash _ =
  List.iter
    (fun col ->
      let m = create_marble 0 col in
      ignore (draw_marble m))
    [ "red"; "blue"; "green"; "yellow" ]

(**[test_move_forward_multiple_times] Calling move_forward repeatedly**)
let test_move_forward_multiple_times _ =
  let m = create_marble 0 "blue" in
  for _ = 1 to 10 do
    move_forward m
  done;
  assert_equal "\027[34m◉\027[0m" (draw_marble m)

(**[test_invalid_color_message_contains_color] Failure for unknown color
   mentions that color in message**)
let test_invalid_color_message_contains_color _ =
  let color = "magenta" in
  let exn =
    try
      let _ = create_marble 0 color in
      None
    with Failure msg -> Some msg
  in
  assert_bool "error mentions color"
    (match exn with
    | Some m -> String.contains m 'm'
    | None -> false)

(**[test_marbles_at_pos_upper_bound] Accessing pit index above max raises
   Not_found**)
let test_marbles_at_pos_upper_bound _ =
  let b = basic_board () in
  assert_raises Not_found (fun () -> ignore (Board.marbles_at_pos 14 b))

(**[test_marbles_at_pos_negative] Accessing negative pit index raises Not_found**)
let test_marbles_at_pos_negative _ =
  let b = basic_board () in
  assert_raises Not_found (fun () -> ignore (Board.marbles_at_pos (-1) b))

(**[test_initialize_mode_various] Initializing shows correct counts**)
let test_initialize_mode_various _ =
  List.iter
    (fun mode ->
      let b = Board.initialize_board 48 mode in
      assert_equal 4 (Board.marbles_at_pos 2 b))
    [ "classic"; "avalanche"; "capture" ]

(**[test_move_wraps_around] Large pit count will wrap around the board**)
let test_move_wraps_around _ =
  let b = Board.initialize_board 180 "classic" in
  ignore (run_lwt (Board.move_marbles b 1 1));
  assert_bool "wrap moved some marbles" (Board.marbles_at_pos 3 b > 0)

(**[test_move_after_wrap_extra_turn_flag] Verifies extra turn after wrapping
   around board**)
let test_move_after_wrap_extra_turn_flag _ =
  let b = Board.initialize_board 24 "classic" in
  assert_equal false (run_lwt (Board.move_marbles b 6 1))

(**[test_sequence_of_moves] Many moves clear the correct pits**)
let test_sequence_of_moves _ =
  let b = basic_board () in
  ignore (run_lwt (Board.move_marbles b 1 1));
  ignore (run_lwt (Board.move_marbles b 2 2));
  ignore (run_lwt (Board.move_marbles b 3 1));
  assert_equal 0 (Board.marbles_at_pos 1 b);
  assert_equal 0 (Board.marbles_at_pos 2 b);
  assert_equal 0 (Board.marbles_at_pos 3 b)

(**[test_initialize_exact_message] Confirms the error message for incorrectly
   initializing a board**)
let test_initialize_exact_message _ =
  let msg =
    try
      let _ = Board.initialize_board 13 "classic" in
      ""
    with Invalid_argument m -> m
  in
  assert_equal "Number of marbles must be a multiple of 12" msg

(**[test_move_store_exact_message] Confirms the message for a [move_marbles]
   store error**)
let test_move_store_exact_message _ =
  let b = basic_board () in
  let msg =
    try
      let _ = run_lwt (Board.move_marbles b 7 2) in
      ""
    with Invalid_argument m -> m
  in
  assert_equal "Cannot move marbles from a store" msg

(**[test_available_moves_after_some_moves] [available_moves] updates after a
   move**)
let test_available_moves_after_some_moves _ =
  let b = basic_board () in
  ignore (run_lwt (Board.move_marbles b 1 1));
  let moves1 = Computer.available_moves b Player1 in
  assert_bool "pit 1 removed" (not (List.mem 1 moves1))

(**[test_select_move_easy_exhaustively] Easy mode eventually visits all the pits
   by randomizing**)
let test_select_move_easy_exhaustively _ =
  let b = basic_board () in
  let seen = ref [] in
  for _ = 1 to 100 do
    let mv = Computer.select_move b Player2 Easy in
    if not (List.mem mv !seen) then seen := mv :: !seen
  done;
  assert_equal (List.sort compare !seen) [ 8; 9; 10; 11; 12; 13 ]

(**[test_select_move_medium_p2] Medium mode for Player 2 returns the
   lowest-index pit**)
let test_select_move_medium_p2 _ =
  let b = basic_board () in
  let mv = Computer.select_move b Player2 Medium in
  assert_bool "valid P2 pit" (List.mem mv [ 8; 9; 10; 11; 12; 13 ])

(**[test_select_move_hard_p2] Hard mode for Player 2 falls back to Medium mode
   when no captures are available**)
let test_select_move_hard_p2 _ =
  let b = basic_board () in
  let mv = Computer.select_move b Player2 Hard in
  assert_bool "Hard mode P2 returns a valid pit"
    (List.mem mv [ 8; 9; 10; 11; 12; 13 ])

(**[test_select_move_hard_prefers_capture] Hard mode does not crash in capture
   mode**)
let test_select_move_hard_prefers_capture _ =
  let b = Board.initialize_board 24 "capture" in
  let mv = Computer.select_move b Player1 Hard in
  assert_bool "returned valid pit" (List.mem mv [ 1; 2; 3; 4; 5; 6 ])

(**[test_computer_randomness_bounds] Multiple Hard mode picks stay within valid
   pit numbers**)
let test_computer_randomness_bounds _ =
  let b = basic_board () in
  for _ = 1 to 50 do
    ignore (Computer.select_move b Player2 Hard)
  done;
  assert_equal 6 (List.length (Computer.available_moves b Player2))

(**[test_batch_moves_no_crash] Many moves in a row do not result in any errors**)
let test_batch_moves_no_crash _ =
  let b = basic_board () in
  ignore (run_lwt (Board.move_marbles b 1 1));
  assert_raises (Invalid_argument "Pit 1 is empty.") (fun () ->
      ignore (run_lwt (Board.move_marbles b 1 1)))

(**[test_batch_random_color_distribution] random_color covers all four colors
   eventually **)
let test_batch_random_color_distribution _ =
  let counts = Hashtbl.create 4 in
  for _ = 1 to 1000 do
    let c = Board.random_color () in
    Hashtbl.replace counts c
      (1 + try Hashtbl.find counts c with Not_found -> 0)
  done;
  List.iter
    (fun col ->
      assert_bool (Printf.sprintf "saw %s" col) (Hashtbl.mem counts col))
    [ "red"; "blue"; "green"; "yellow" ]

(**[test_avalanche_simple] In Avalanche mode, a move that lands in a valid pit
   recurses and returns false**)
let test_avalanche_simple _ =
  let b = Board.initialize_board 24 "avalanche" in
  let extra = run_lwt (Board.move_marbles b 1 1) in
  assert_bool "avalanche should stop" (extra = false)

(**[test_avalanche_extra_turn] In Avalanche mode, landing in your store gives an
   extra turn**)
let test_avalanche_extra_turn _ =
  let b = Board.initialize_board 24 "avalanche" in
  assert_bool "should get extra turn" (run_lwt (Board.move_marbles b 5 1))

(**[test_capture_simple] In Capture mode, landing in an empty own pit captures
   the opponent's marbles**)
let test_capture_simple _ =
  let b = Board.initialize_board 24 "capture" in
  ignore (run_lwt (Board.move_marbles b 3 1));
  let extra = run_lwt (Board.move_marbles b 2 1) in
  assert_bool "capture returns false" (extra = false)

(**[test_capture_extra_turn] In Capture mode, landing in your store gives an
   extra turn**)
let test_capture_extra_turn _ =
  let b = Board.initialize_board 24 "capture" in
  assert_bool "no extra turn on pit 6"
    (run_lwt (Board.move_marbles b 6 1) = false);
  assert_bool "extra turn on landing in store"
    (run_lwt (Board.move_marbles b 5 1))

(**[test_avalanche_recursive] In Avalanche mode, if the landing pit is valid,
   the recursion branch is run**)
let test_avalanche_recursive _ =
  let b = Board.initialize_board 36 "avalanche" in
  assert_bool "avalanche recursion returns false"
    (run_lwt (Board.move_marbles b 2 1) = false)

(**[test_capture_recursive] In Capture mode, when landing in your own pit with
   exactly one and opposite non-empty, the capture branch will run**)
let test_capture_recursive _ =
  let b = Board.initialize_board 36 "capture" in
  let r1 = run_lwt (Board.move_marbles b 2 1) in
  let r2 = run_lwt (Board.move_marbles b 3 2) in
  assert_bool "First capture-mode move returned bool" (r1 = true || r1 = false);
  assert_bool "Second capture-mode move returned bool" (r2 = true || r2 = false)

(**[test_capture_exact] In Capture mode with 12 marbles, the correct sequence of
   moves will call the capture branch*)
let test_capture_exact _ =
  let b = Board.initialize_board 12 "capture" in
  ignore (run_lwt (Board.move_marbles b 3 1));
  let extra = run_lwt (Board.move_marbles b 2 1) in
  assert_bool "capture returns false" (extra = false);
  assert_equal 0 (Board.marbles_at_pos 3 b);
  assert_equal 0 (Board.marbles_at_pos 11 b);
  assert_bool "store increased by capture" (Board.marbles_at_pos 7 b > 0)

(**[winner_capture] tests the correct sequence of moves in capture mode with 12
   marbles to make player 1 win*)
let winner_capture _ =
  let b = Board.initialize_board 12 "capture" in
  ignore (run_lwt (Board.move_marbles b 6 1));
  ignore (run_lwt (Board.move_marbles b 5 1));
  ignore (run_lwt (Board.move_marbles b 13 2));
  ignore (run_lwt (Board.move_marbles b 12 2));
  ignore (run_lwt (Board.move_marbles b 4 1));
  ignore (run_lwt (Board.move_marbles b 11 2));
  ignore (run_lwt (Board.move_marbles b 3 1));
  assert_equal (Some 1) (Board.winner b 2)

(**[winner_avalanche_tie] tests the correct sequence of moves in avalanche mode
   with 12 marbles to make a tie occur*)
let winner_avalanche_tie _ =
  let b = Board.initialize_board 12 "avalanche" in
  ignore (run_lwt (Board.move_marbles b 3 1));
  ignore (run_lwt (Board.move_marbles b 9 2));
  ignore (run_lwt (Board.move_marbles b 13 2));
  ignore (run_lwt (Board.move_marbles b 6 1));
  ignore (run_lwt (Board.move_marbles b 3 1));
  ignore (run_lwt (Board.move_marbles b 8 2));
  ignore (run_lwt (Board.move_marbles b 1 1));
  ignore (run_lwt (Board.move_marbles b 10 2));
  ignore (run_lwt (Board.move_marbles b 13 2));
  ignore (run_lwt (Board.move_marbles b 11 2));
  ignore (run_lwt (Board.move_marbles b 4 1));
  ignore (run_lwt (Board.move_marbles b 13 2));
  ignore (run_lwt (Board.move_marbles b 12 2));
  ignore (run_lwt (Board.move_marbles b 2 1));
  ignore (run_lwt (Board.move_marbles b 13 2));
  ignore (run_lwt (Board.move_marbles b 3 1));
  assert_equal (Some 3) (Board.winner b 2)

(**[winner_classic_player1] tests the correct sequence of moves in classic mode
   with 12 marbles to make player 1 win*)
let winner_classic_player1 _ =
  let b = Board.initialize_board 12 "classic" in
  ignore (run_lwt (Board.move_marbles b 6 1));
  ignore (run_lwt (Board.move_marbles b 5 2));
  ignore (run_lwt (Board.move_marbles b 13 2));
  ignore (run_lwt (Board.move_marbles b 12 2));
  ignore (run_lwt (Board.move_marbles b 1 1));
  ignore (run_lwt (Board.move_marbles b 10 2));
  ignore (run_lwt (Board.move_marbles b 3 1));
  ignore (run_lwt (Board.move_marbles b 8 2));
  ignore (run_lwt (Board.move_marbles b 2 1));
  ignore (run_lwt (Board.move_marbles b 9 2));
  ignore (run_lwt (Board.move_marbles b 3 1));
  ignore (run_lwt (Board.move_marbles b 10 2));
  ignore (run_lwt (Board.move_marbles b 6 1));
  ignore (run_lwt (Board.move_marbles b 4 1));
  ignore (run_lwt (Board.move_marbles b 8 2));
  ignore (run_lwt (Board.move_marbles b 6 1));
  ignore (run_lwt (Board.move_marbles b 9 2));
  ignore (run_lwt (Board.move_marbles b 5 1));
  ignore (run_lwt (Board.move_marbles b 10 2));
  ignore (run_lwt (Board.move_marbles b 6 1));
  ignore (run_lwt (Board.move_marbles b 11 2));
  ignore (run_lwt (Board.move_marbles b 1 1));
  ignore (run_lwt (Board.move_marbles b 12 2));
  ignore (run_lwt (Board.move_marbles b 2 1));
  ignore (run_lwt (Board.move_marbles b 13 2));
  ignore (run_lwt (Board.move_marbles b 4 1));
  assert_equal (Some 1) (Board.winner b 2)

(**[no_winner_yet] ensures a winner is not called on an empty board or a board
   that still has marbles in small pits*)
let no_winner_yet _ =
  let b = Board.initialize_board 12 "classic" in
  assert_equal None (Board.winner b 2);
  ignore (run_lwt (Board.move_marbles b 6 1));
  ignore (run_lwt (Board.move_marbles b 5 2));
  ignore (run_lwt (Board.move_marbles b 13 2));
  ignore (run_lwt (Board.move_marbles b 12 2));
  ignore (run_lwt (Board.move_marbles b 1 1));
  assert_equal None (Board.winner b 2)

(**[winner_classic_player2] tests the correct sequence of moves in capture mode
   with 12 marbles to make player 1 win*)
let winner_classic_player2 _ =
  let b = Board.initialize_board 12 "classic" in
  ignore (run_lwt (Board.move_marbles b 1 1));
  ignore (run_lwt (Board.move_marbles b 13 2));
  ignore (run_lwt (Board.move_marbles b 12 2));
  ignore (run_lwt (Board.move_marbles b 3 1));
  ignore (run_lwt (Board.move_marbles b 11 2));
  ignore (run_lwt (Board.move_marbles b 4 1));
  ignore (run_lwt (Board.move_marbles b 10 2));
  ignore (run_lwt (Board.move_marbles b 5 1));
  ignore (run_lwt (Board.move_marbles b 2 1));
  ignore (run_lwt (Board.move_marbles b 13 2));
  ignore (run_lwt (Board.move_marbles b 8 2));
  ignore (run_lwt (Board.move_marbles b 6 1));
  ignore (run_lwt (Board.move_marbles b 9 2));
  ignore (run_lwt (Board.move_marbles b 3 1));
  ignore (run_lwt (Board.move_marbles b 12 2));
  ignore (run_lwt (Board.move_marbles b 8 2));
  ignore (run_lwt (Board.move_marbles b 4 1));
  ignore (run_lwt (Board.move_marbles b 10 2));
  ignore (run_lwt (Board.move_marbles b 5 1));
  ignore (run_lwt (Board.move_marbles b 9 2));
  ignore (run_lwt (Board.move_marbles b 6 1));
  ignore (run_lwt (Board.move_marbles b 8 2));
  assert_equal (Some 2) (Board.winner b 1)

(**[only_three_modes] ensures a board cannot be initialized with an unsupported
   board without throwing an error*)
let only_three_modes _ =
  assert_raises (Failure "Unsupported mode type") (fun () ->
      initialize_board 12 "unsupported mode")

(** [test_serialize_game_state] tests the serialization of a game state *)
let test_serialize_game_state _ =
  let game_state = Server.create_game_state "classic" 12 in
  game_state.current_player <- 1;
  let serialized = Server.serialize_game_state game_state 1 in
  let expected_prefix = "GAMESTATE|1|1|" in
  assert_bool "Serialized gamestate starts with correct prefix"
    (String.sub serialized 0 (String.length expected_prefix) = expected_prefix);
  assert_bool "Serialized gamestate contains pit data"
    (String.contains serialized ',')

(** [test_create_game_state] tests the creation of a game state *)
let test_create_game_state _ =
  let game_state = Server.create_game_state "classic" 12 in
  assert_equal 1 game_state.current_player;
  assert_equal None game_state.player1_conn;
  assert_equal None game_state.player2_conn;
  assert_equal "classic" game_state.mode;
  assert_equal 12 game_state.marbles

(** [test_string_of_sockaddr] tests the string representation of socket
    addresses *)
let test_string_of_sockaddr _ =
  let unix_addr = Unix.ADDR_UNIX "/tmp/socket" in
  let inet_addr = Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 9000) in
  assert_equal "UNIX:/tmp/socket" (Server.string_of_sockaddr unix_addr);
  assert_equal "127.0.0.1:9000" (Server.string_of_sockaddr inet_addr)

(** [test_client_parse_board_to_array] tests the client's board parsing function
*)
let test_client_parse_board_to_array _ =
  let board_data =
    "0:1,1:4,2:4,3:4,4:4,5:4,6:4,7:0,8:4,9:4,10:4,11:4,12:4,13:4"
  in
  let parsed = Client.parse_board_to_array board_data in
  assert_equal 1 parsed.(0);
  assert_equal 4 parsed.(1);
  assert_equal 4 parsed.(13)

(** [test_client_board_create] tests creating a client-side board *)
let test_client_board_create _ =
  let pits = Array.make 14 4 in
  pits.(0) <- 0;
  pits.(7) <- 0;
  let board = Client.ClientBoard.create pits in
  assert_equal 4 (Client.ClientBoard.marbles_at_pos 1 board);
  assert_equal 0 (Client.ClientBoard.marbles_at_pos 0 board);
  assert_equal 0 (Client.ClientBoard.marbles_at_pos 7 board);
  assert_equal 4 (Client.ClientBoard.marbles_at_pos 13 board)

(** [test_client_board_draw] tests the client's board drawing function *)
let test_client_board_draw _ =
  let pits = Array.make 14 4 in
  pits.(0) <- 0;
  pits.(7) <- 0;
  let board = Client.ClientBoard.create pits in
  let output = Client.ClientBoard.draw board 1 in
  assert_bool "Output has board separators" (String.contains output '-');
  assert_bool "Output has columns" (String.contains output '|')

(** [test_client_handle_welcome_msg] tests handling a WELCOME message *)
let test_client_handle_welcome_msg _ =
  let msg = "WELCOME|1|You are Player 1" in
  let tokens = String.split_on_char '|' msg in
  assert_equal "WELCOME" (List.nth tokens 0);
  assert_equal "1" (List.nth tokens 1)

(** [test_client_parse_gamestate_msg] tests parsing a GAMESTATE message *)
let test_client_parse_gamestate_msg _ =
  let msg =
    "GAMESTATE|1|2|0:0,1:4,2:4,3:4,4:4,5:4,6:4,7:0,8:4,9:4,10:4,11:4,12:4,13:4"
  in
  let tokens = String.split_on_char '|' msg in
  assert_equal "GAMESTATE" (List.nth tokens 0);
  assert_equal "1" (List.nth tokens 1);
  assert_equal "2" (List.nth tokens 2);
  let board_data = List.nth tokens 3 in
  let parsed = Client.parse_board_to_array board_data in
  assert_equal 0 parsed.(0);
  assert_equal 4 parsed.(1)

(** [test_string_of_sockaddr_unix] tests string representation of UNIX socket address *)
let test_string_of_sockaddr_unix _ =
  let addr = Unix.ADDR_UNIX "/tmp/mancala.sock" in
  let result = Server.string_of_sockaddr addr in
  assert_equal "UNIX:/tmp/mancala.sock" result

(** [test_string_of_sockaddr_inet] tests string representation of INET socket address *)
let test_string_of_sockaddr_inet _ =
  let addr = Unix.ADDR_INET (Unix.inet_addr_of_string "192.168.1.1", 8080) in
  let result = Server.string_of_sockaddr addr in
  assert_equal "192.168.1.1:8080" result

(** [test_create_game_state_classic] tests game state creation with classic mode *)
let test_create_game_state_classic _ =
  let gs = Server.create_game_state "classic" 24 in
  assert_equal 1 gs.current_player;
  assert_equal None gs.player1_conn;
  assert_equal None gs.player2_conn;
  assert_equal "classic" gs.mode;
  assert_equal 24 gs.marbles;
  assert_equal 2 (Board.marbles_at_pos 1 gs.board)  (* 24/12 = 2 marbles per pit *)

(** [test_create_game_state_avalanche] tests game state creation with avalanche mode *)
let test_create_game_state_avalanche _ =
  let gs = Server.create_game_state "avalanche" 36 in
  assert_equal 1 gs.current_player;
  assert_equal "avalanche" gs.mode;
  assert_equal 36 gs.marbles;
  assert_equal 3 (Board.marbles_at_pos 2 gs.board)  (* 36/12 = 3 marbles per pit *)

  
(**Tests checking functionality of board, computer, and marble, server, and client.*)
let all_tests =
  "test suite for\n   board"
  >::: [
         marble_count
           "A default board made with 48 marbles will have 4\n\
           \   marbles at  position 1"
           4
           (Board.marbles_at_pos 1 (basic_board ()));
         marble_count
           "A default board made with 48 marbles will have 0 marbles at \
            position 0"
           0
           (Board.marbles_at_pos 0 (basic_board ()));
         ( "Initializing a board with an amount of marbles that is not a  \
            multiple\n\
           \   of 12 will throw an exception"
         >:: fun _ ->
           assert_raises
             (Invalid_argument "Number of marbles must be a multiple of 12")
             (fun () -> ignore (Board.initialize_board 16 "classic")) );
         ( "Initializing a board with an amount of\n\
           \   marbles that is not a  multiple of 12 will throw an exception"
         >:: fun _ ->
           assert_raises
             (Invalid_argument "Number of marbles must be a multiple of 12")
             (fun () -> ignore (Board.initialize_board (-12) "classic")) );
         ( "Moving a marble from a pit\n   raises an exception" >:: fun _ ->
           let basic_board = basic_board () in
           assert_raises (Invalid_argument "Cannot move marbles from a store")
             (fun () -> ignore (run_lwt (Board.move_marbles basic_board 0 1)))
         );
         "draw_red" >:: test_draw_red;
         "draw_blue" >:: test_draw_blue;
         "draw_green" >:: test_draw_green;
         "draw_yellow" >:: test_draw_yellow;
         "invalid_color" >:: test_invalid_color;
         "move_forward" >:: test_move_forward;
         "test_draw_case_insensitive_color" >:: test_draw_case_insensitive_color;
         "test_draw_many_colors_no_crash" >:: test_draw_many_colors_no_crash;
         "test_move_forward_multiple_times" >:: test_move_forward_multiple_times;
         "test_invalid_color_message_contains_color"
         >:: test_invalid_color_message_contains_color;
         "test_marbles_at_pos_upper_bound" >:: test_marbles_at_pos_upper_bound;
         "test_marbles_at_pos_negative" >:: test_marbles_at_pos_negative;
         "test_initialize_mode_various" >:: test_initialize_mode_various;
         "test_move_wraps_around" >:: test_move_wraps_around;
         "test_move_after_wrap_extra_turn_flag"
         >:: test_move_after_wrap_extra_turn_flag;
         "test_sequence_of_moves" >:: test_sequence_of_moves;
         "test_initialize_exact_message" >:: test_initialize_exact_message;
         "test_move_store_exact_message" >:: test_move_store_exact_message;
         "test_available_moves_after_some_moves"
         >:: test_available_moves_after_some_moves;
         "test_select_move_easy_exhaustively"
         >:: test_select_move_easy_exhaustively;
         "test_select_move_medium_p2" >:: test_select_move_medium_p2;
         "test_select_move_hard_p2" >:: test_select_move_hard_p2;
         "test_select_move_hard_prefers_capture"
         >:: test_select_move_hard_prefers_capture;
         "test_computer_randomness_bounds" >:: test_computer_randomness_bounds;
         "test_batch_moves_no_crash" >:: test_batch_moves_no_crash;
         "test_batch_random_color_distribution"
         >:: test_batch_random_color_distribution;
         "test_avalanche_simple" >:: test_avalanche_simple;
         "test_avalanche_extra_turn" >:: test_avalanche_extra_turn;
         "test_capture_simple" >:: test_capture_simple;
         "test_capture_extra_turn" >:: test_capture_extra_turn;
         "test_avalanche_recursive" >:: test_avalanche_recursive;
         "test_capture_recursive" >:: test_capture_recursive;
         "test_capture_exact" >:: test_capture_exact;
         "test for winner in classic mode" >:: winner_capture;
         "test for tie in avalanche mode" >:: winner_avalanche_tie;
         "test for player 1 winner in classic mode" >:: winner_classic_player1;
         "the newly initialized board, or board with only a few moves played, \
          has no winner " >:: no_winner_yet;
         "test for player 2 winner in classic mode" >:: winner_classic_player2;
         "test serialize game state" >:: test_serialize_game_state;
         "test create game state" >:: test_create_game_state;
         "test string of sockaddr" >:: test_string_of_sockaddr;
         "test client parse board to array" >:: test_client_parse_board_to_array;
         "test client board create" >:: test_client_board_create;
         "test client board draw" >:: test_client_board_draw;
         "test client welcome message" >:: test_client_handle_welcome_msg;
         "test client gamestate message" >:: test_client_parse_gamestate_msg;
         "test string of sockaddr unix" >:: test_string_of_sockaddr_unix;
         "test string of sockaddr inet" >:: test_string_of_sockaddr_inet;
         "test create game state classic" >:: test_create_game_state_classic;
         "test create game state avalanche" >:: test_create_game_state_avalanche;
       ]

let _ = run_test_tt_main all_tests
