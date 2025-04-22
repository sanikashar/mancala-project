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
