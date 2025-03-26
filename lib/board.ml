module IntMap = Map.Make (Int)
type t = IntMap 

let initialize_board marbles = IntMap.empty

let move_marbles board pos = IntMap.empty

let rec internal_move position group = ()

let draw_board board pos = ""
let winner board = "" 