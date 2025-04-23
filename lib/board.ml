open Marble
module MancalaBoard = Map.Make (Int)

type pit = { mutable value : int }

type mode =
  | Classic
  | Avalanche

type t = {
  board : pit MancalaBoard.t;
  mode : mode;
}
(** AF: A value of type [t] represents a board with 12 small pits and 2 large
    pits that hold a number representing the marbles they hold in a record.

    RI: None *)

(*Program can now use Random*)
let () = Random.self_init ()

let initialize_board marbles mode =
  if marbles mod 12 <> 0 || marbles < 12 then
    invalid_arg "Number of marbles must be a multiple of 12"
  else
    let num_per_pit = marbles / 12 in
    let board =
      List.fold_left
        (fun acc key ->
          let n = if key = 0 || key = 7 then 0 else num_per_pit in
          MancalaBoard.add key { value = n } acc)
        MancalaBoard.empty
        (List.init 14 (fun x -> x))
    in
    let m =
      match mode with
      | "classic" -> Classic
      | "avalanche" -> Avalanche
      | _ -> failwith "Unsupported mode type"
    in
    { board; mode = m }

let marbles_at_pos pos (board : t) = (MancalaBoard.find pos board.board).value

let move_marbles (board : t) pos =
  if pos > 13 || pos < 0 then invalid_arg "Position does not exist on board"
  else if pos = 0 || pos = 7 then invalid_arg "Cannot move marbles from a pit"
  else
    let move_pos pos =
      let num_marbles_to_move = marbles_at_pos pos board in
      let curr_pit = MancalaBoard.find pos board.board in
      curr_pit.value <- 0;

      let rec move position remaining =
        if remaining = 0 then position
        else
          let new_pos = if position = 13 then 0 else position + 1 in
          let next_pit = MancalaBoard.find new_pos board.board in
          next_pit.value <- next_pit.value + 1;
          move new_pos (remaining - 1)
      in
      move pos num_marbles_to_move
    in
    let rec move_avalanche pos =
      let final_pos = move_pos pos in
      let final_pit = MancalaBoard.find final_pos board.board in
      if final_pit.value > 1 then (
        final_pit.value <- 0;
        move_avalanche final_pos)
    in
    match board.mode with
    | Classic -> ignore (move_pos pos)
    | Avalanche -> move_avalanche pos

let random_color () =
  let choice = Random.int 4 in
  if choice = 0 then "red"
  else if choice = 1 then "yellow"
  else if choice = 2 then "green"
  else "blue"

let marble_rep num =
  let rec create_pit num str =
    match num with
    | 0 -> str
    | x ->
        str
        ^ Marble.draw_marble (Marble.create_marble 0 (random_color ()))
        ^ create_pit (num - 1) str
  in
  create_pit num ""

let draw_board (board : t) =
  String.concat "\n"
    (List.map
       (fun (key, pit) -> string_of_int key ^ ": " ^ marble_rep pit.value)
       (MancalaBoard.bindings board.board))

let winner board =
  let p1 = marbles_at_pos 0 board in
  let p2 = marbles_at_pos 7 board in
  if p1 + p2 = 48 then if p1 > p2 then Some p1 else Some p2 else None

let draw (board : t) =
  (*mancala at 0*)
  let n = ref (marbles_at_pos 0 board) in
  print_endline "\t -------------";
  for x = 0 to 4 do
    print_string "\t|            |";
    flush stdout;
    print_string "\027[9D";
    (* ESC [ 3 D — cursor left 3 *)
    let counter = ref 4 in
    while !n > 0 && !counter > 0 do
      print_string "o";
      n := !n - 1;
      counter := !counter - 1
    done;
    flush stdout;
    print_newline ()
  done;
  print_endline "\t -------------";

  (*inner pits*)
  let p1_pit_index = ref 13 in
  let p2_pit_index = ref 1 in
  while !p1_pit_index > 7 && !p2_pit_index < 7 do
    print_endline ((string_of_int !p2_pit_index) ^ "\t\t " ^ (string_of_int !p1_pit_index));
    let p1n = ref (marbles_at_pos !p1_pit_index board) in
    let p2n = ref (marbles_at_pos !p2_pit_index board) in
      print_endline " -----------\t -----------";

      for j = 0 to 2 do
        print_string "|            | |            |";
        flush stdout;
        print_string "\027[9D";
        (* ESC [ 3 D — cursor left 3 *)
        let c1 = ref 4 in
        while !p1n > 0 && !c1 > 0 do
          print_string "o";
          p1n := !p1n - 1;
          c1 := !c1 - 1
        done;
        flush stdout;
        print_string "\027[19D";
        (* ESC [ 3 D — cursor left 3 *)
        let c2 = ref 4 in
        while !p2n > 0 && !c2 > 0 do
          print_string "o";
          p2n := !p2n - 1;
          c2 := !c2 - 1
        done;
        flush stdout;
        print_newline ();
        c1 := 4
      done;
      print_endline " -----------\t -----------";
      p1_pit_index := !p1_pit_index - 1;
      p2_pit_index := !p2_pit_index + 1;
    done;
     
  (*mancala at 7*)
  let n = ref (marbles_at_pos 7 board) in
  print_endline "\t -------------";
  for x = 0 to 4 do
    print_string "\t|            |";
    flush stdout;
    print_string "\027[9D";
    (* ESC [ 3 D — cursor left 3 *)
    let counter = ref 4 in
    while !n > 0 && !counter > 0 do
      print_string "o";
      n := !n - 1;
      counter := !counter - 1
    done;
    flush stdout;
    print_newline ()
  done;
  print_endline "\t -------------"