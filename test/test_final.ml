open OUnit2
open Final
open Marble

(**[basic_board] is the default 48 marble mancala board*)
let basic_board = fun () -> Board.initialize_board 48 "classic"

(**[printer board] prints out the contents of board*)
let printer board = Board.draw

(**[test_skeleton msg expected] abstract making an OUnit test*)
let test_skeleton msg expected real =
  msg >:: fun _ -> assert_equal expected real
(* 
(**[get_winner msg expected input] tests the functionality of [winner] from
   [Board] on [input]*)
let get_winner msg expected input =
  let result = Board.winner input in
  msg >:: fun _ -> assert_equal expected result ~printer:(fun x -> match x with |None -> "none" |Some x -> string_of_int x) *)

(**[marble_count ]*)
let marble_count msg expected reality =
  msg >:: fun _ -> assert_equal expected reality ~printer:string_of_int

(**Tests checking functionality of board*)
let marble_tests =
  "test suite for marble"
  >::: [
         marble_count
           "A default board made with 48 marbles will have 4 marbles at \
            position 1"
           4
           (Board.marbles_at_pos 1 (basic_board ()));
         marble_count
           "A default board made with 48 marbles will have 0 marbles at \
            position 0"
           0
           (Board.marbles_at_pos 0 (basic_board ()));
         (* get_winner "[get_winner] is None if there is no winner yet"
           None (basic_board ()); *)
         (* (let basic_board = basic_board () in
          marble_count
            "After moving the marbles from any small pit position, that \
             position will have zero marbles"
            0
            (Board.move_marbles basic_board 1;
             Board.marbles_at_pos 1 basic_board));
         ( "After moving marbles from the default position, the sebsequent \
            pits will have 5 marbles and any large pits will have 1 marble"
         >:: fun _ ->
           let basic_board = basic_board () in
           assert_equal 5
             (Board.move_marbles basic_board 12;
              Board.marbles_at_pos 13 basic_board)
             ~printer:string_of_int;
           assert_equal 1
             (Board.marbles_at_pos 0 basic_board)
             ~printer:string_of_int;
           assert_equal 5
             (Board.marbles_at_pos 1 basic_board)
             ~printer:string_of_int;
           assert_equal 5
             (Board.marbles_at_pos 2 basic_board)
             ~printer:string_of_int ); *)
         ( "Initializing a board with an amount of marbles that is not a \
            multiple of 12 will throw an exception"
         >:: fun _ ->
           assert_raises
             (Invalid_argument "Number of marbles must be a multiple of 12")
             (fun () -> Board.initialize_board 16) );
         ( "Initializing a board with an amount of marbles that is not a \
            multiple of 12 will throw an exception"
         >:: fun _ ->
           assert_raises
             (Invalid_argument "Number of marbles must be a multiple of 12")
             (fun () -> Board.initialize_board (-12)) );

          ( "Moving a marble from a pit raises an exception"
         >:: fun _ ->
          let basic_board = basic_board () in
           assert_raises
             (Invalid_argument "Cannot move marbles from a pit")
             (fun () -> Board.move_marbles basic_board 0) );
       ]

(**[_] runs the tests made in [marble_tests]. *)
let _ = run_test_tt_main marble_tests


let test_draw_red _ =
  let m = create_marble 0 "red" in
  let expected = "\027[31mo\027[0m" in
  assert_equal expected (draw_marble m)
    ~msg:"Drawing a red marble should have the correct escape sequence"

let test_draw_blue _ =
  let m = create_marble 0 "blue" in
  let expected = "\027[34mo\027[0m" in
  assert_equal expected (draw_marble m)
    ~msg:"Drawing a blue marble should have the correct escape sequence"

let test_draw_green _ =
  let m = create_marble 0 "green" in
  let expected = "\027[32mo\027[0m" in
  assert_equal expected (draw_marble m)
    ~msg:"Drawing a green marble should have the correct escape sequence"

let test_draw_yellow _ =
  let m = create_marble 0 "yellow" in
  let expected = "\027[33mo\027[0m" in
  assert_equal expected (draw_marble m)
    ~msg:"Drawing a yellow marble should have the correct escape sequence"

let test_invalid_color _ =
  assert_raises (Failure "Unknown color: purple") (fun () ->
      ignore (create_marble 0 "purple"))

let test_move_forward _ =
  let m = create_marble 0 "red" in
  let drawing_before = draw_marble m in
  move_forward m;
  let drawing_after = draw_marble m in
  assert_equal drawing_before drawing_after
    ~msg:"move_forward should not affect the marble drawing"

let suite =
  "Marble Test Suite"
  >::: [
         "draw_red" >:: test_draw_red;
         "draw_blue" >:: test_draw_blue;
         "draw_green" >:: test_draw_green;
         "draw_yellow" >:: test_draw_yellow;
         "invalid_color" >:: test_invalid_color;
         "move_forward" >:: test_move_forward;
       ]

let () = run_test_tt_main suite
