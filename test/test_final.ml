open OUnit2
open Final
open Marble

let test_draw_red _ =
  let m = create_marble 0 "red" in
  let expected = "\027[31mo\027[0m" in
  assert_equal expected (draw_marble m)
    ~msg:"Drawing a red marble should yield the correct ANSI escape sequence"

let test_draw_blue _ =
  let m = create_marble 0 "blue" in
  let expected = "\027[34mo\027[0m" in
  assert_equal expected (draw_marble m)
    ~msg:"Drawing a blue marble should yield the correct ANSI escape sequence"

let test_draw_green _ =
  let m = create_marble 0 "green" in
  let expected = "\027[32mo\027[0m" in
  assert_equal expected (draw_marble m)
    ~msg:"Drawing a green marble should yield the correct ANSI escape sequence"

let test_draw_yellow _ =
  let m = create_marble 0 "yellow" in
  let expected = "\027[33mo\027[0m" in
  assert_equal expected (draw_marble m)
    ~msg:"Drawing a yellow marble should yield the correct ANSI escape sequence"

let test_invalid_color _ =
  assert_raises (Failure "Unknown color: purple") (fun () ->
      ignore (create_marble 0 "purple"))

let test_move_forward _ =
  let m = create_marble 0 "red" in
  let drawing_before = draw_marble m in
  move_forward m;
  let drawing_after = draw_marble m in
  assert_equal drawing_before drawing_after
    ~msg:"move_forward should not affect the marble drawing output"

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
