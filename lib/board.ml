open Marble

module IntMap = Map.Make (Int)

type t = IntMap 
(*large pits will be at key 0 and key 7 of board*)

let initialize_board marbles =
  if marbles mod 12 <> 0 || marbles < 12 then
    invalid_arg "Number of marbles must be a multiple of 12"
  else
    let rec fill_pit pit x =
      match x with
      | 0 -> pit
      | i -> fill_pit (Marble.generate () :: pit) (i - 1)
    in
    List.fold_left
      (fun board key ->
        let bag = ref (fill_pit ([]) (marbles / 12)) in
        IntMap.add key bag board)
      IntMap.empty
      (List.init 12 (fun x -> x))

let move_marbles board pos = let pit = IntMap.find pos board in 
if pos > 13 then invalid_arg "Position does not exist on board" else 

let rec internal_move position group = 
  match !group with
  |[] -> ()
  |h :: t -> if position < 13 then (h :: !(IntMap.find (position+1) board)); internal_move (position+1) t; else internal_move 0 group


let draw_board board pos = ""
let winner board = "" 
  