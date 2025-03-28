open OUnit2
open Final

(**[basic_board] is the default 48 marble mancala board*)
let basic_board = fun () -> Board.initialize_board 48

let printer board = Board.draw_board

(**[test_skeleton msg expected] abstract making an OUnit test*)
let test_skeleton msg expected real =
  msg >:: fun _ -> assert_equal expected real

(**[get_winner msg expected input] tests the functionality of [winner] from
   [Board] on [input]*)
let get_winner msg expected input =
  let result = Board.winner input in
  msg >:: fun _ -> assert_equal expected result ~printer:Fun.id

(**[marble_count ]*)
let marble_count msg expected reality =
  msg >:: fun _ -> assert_equal expected reality ~printer:string_of_int

(**Tests checking functionality of board*)
let tests =
  "test suite"
  >::: [
         marble_count
           "A default board made with 48 marbles will have 4 marbles at \
            position 0"
           4
           (Board.marbles_at_pos 0 (basic_board ()));


         get_winner "[get_winner] is the empty string is there is no winner yet" ""
         (basic_board ());
       

(*  
          (let basic_board = basic_board () in
          marble_count
            "After moving the marbles from any small pit position, that \
             position will have zero marbles"
            0
            (print_endline (Board.draw_board basic_board); Board.move_marbles basic_board 1; print_endline (Board.draw_board basic_board); 
             Board.marbles_at_pos 1 basic_board));  *)

           (* ( "After moving marbles from the default position, the sebsequent \
            pits will have 5 marbles and any large pits will have 1 marble"
         >:: fun _ ->
           let basic_board = basic_board () in
           assert_equal 5
             (Board.move_marbles basic_board 11;
              Board.marbles_at_pos 12 basic_board)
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
       ] 

(**[_] runs the tests made in [tests]. *)
let _ = run_test_tt_main tests
open Final

(**[basic_board] is the default 48 marble mancala board*)
let basic_board = fun () -> Board.initialize_board 48

let printer board = Board.draw_board

(**[test_skeleton msg expected] abstract making an OUnit test*)
let test_skeleton msg expected real =
  msg >:: fun _ -> assert_equal expected real

(**[get_winner msg expected input] tests the functionality of [winner] from
   [Board] on [input]*)
let get_winner msg expected input =
  let result = Board.winner input in
  msg >:: fun _ -> assert_equal expected result ~printer:Fun.id

(**[marble_count ]*)
let marble_count msg expected reality =
  msg >:: fun _ -> assert_equal expected reality ~printer:string_of_int

(**Tests checking functionality of board*)
let tests =
  "test suite"
  >::: [
         marble_count
           "A default board made with 48 marbles will have 4 marbles at \
            position 0"
           4
           (Board.marbles_at_pos 0 (basic_board ()));


         get_winner "[get_winner] is the empty string is there is no winner yet" ""
         (basic_board ());
       

(*  
          (let basic_board = basic_board () in
          marble_count
            "After moving the marbles from any small pit position, that \
             position will have zero marbles"
            0
            (print_endline (Board.draw_board basic_board); Board.move_marbles basic_board 1; print_endline (Board.draw_board basic_board); 
             Board.marbles_at_pos 1 basic_board));  *)

           (* ( "After moving marbles from the default position, the sebsequent \
            pits will have 5 marbles and any large pits will have 1 marble"
         >:: fun _ ->
           let basic_board = basic_board () in
           assert_equal 5
             (Board.move_marbles basic_board 11;
              Board.marbles_at_pos 12 basic_board)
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
       ] 

(**[_] runs the tests made in [tests]. *)
let _ = run_test_tt_main tests
