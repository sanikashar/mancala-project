open Bag
module IntMap = Map.Make (Int)

type t = IntMap
(*large pits will be at key 0 and key 7 of board*)

let initialize_board marbles =
  if marbles mod 12 <> 0 || marbles < 12 then
    invalid_arg "Number of marbles must be a multiple of 12"
  else
    let rec fill_pit bag x =
      match x with
      | 0 -> bag
      | i -> fill_pit (Bag.add bag Marble.generate ()) (i - 1)
    in
    List.fold_left
      (fun board key ->
        let bag = fill_pit Bag.create () (marbles / 12) in
        IntMap.add key bag board)
      IntMap.empty
      (List.init 12 (fun x -> x))

let move_marbles board pos = ()
let draw_board board pos = ""
let winner board = ""
