open OUnit2
open Final

(**[basic_board] is the default 48 marble mancala board*)
let basic_board = Board.initialize_board 48

(**[test_skeleton msg expected] abstract making an OUnit test*)
let test_skeleton msg expected real =
  msg >:: fun _ -> assert_equal expected real

(**[get_winner msg expected input] tests the functionality of [winner] from
   [Board] on [input]*)
let get_winner msg expected input =
  msg >:: fun _ -> assert_equal expected (Board.winner input)

(**Tests checking functionality of board*)
let tests =
  "test suite"
  >::: [
         marble_count
           "A default board made with 48 marbles will have 4 marbles at \
            position 0"
           4
           (Board.marbles_at_pos 0 basic_board);
         marble_count
           "After moving the marbles from any small pit position, that \
            position will have zero marbles"
           0
           (Board.marbles_at_pos 1 (Board.move_marbles basic_board 1));
         get_winner "[get_winner] is None is there is no winner yet" None
           basic_board;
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
