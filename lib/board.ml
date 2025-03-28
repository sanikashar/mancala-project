open Marble

module MarblePit = Map.Make(struct 
  type t = int 
  let compare = compare 
end)

module MancalaBoard = Map.Make(struct 
  type t = int 
  let compare = compare 
end)


type t = (Marble.t MarblePit.t ref) MancalaBoard.t

(* 
module MarblePit = struct
  include Map.Make(Int)
  type marble_pit = Marble.t t
end

module MancalaBoard = struct
  include Map.Make(Int)
  type board = MarblePit.marble_pit t
end

type t = MancalaBoard.board
module MancalaBoard = Map.Make (Int)
module MarblePit =  Map.Make (Int) 




type marble_pit = Marble.t MarblePit.t ref
type t =  marble_pit MancalaBoard.t *)
(*large pits will be at key 0 and key 7 of board*)

let () = Random.self_init ()
let list_ascending num = List.init num (fun x -> x)

let random_color =
  let choice = Random.int 4 in
  if choice = 0 then "red"
  else if choice = 1 then "yellow" 
  else if choice = 2 then "green"
  else "blue"

let initialize_board (marbles : int) : t =
  if marbles mod 12 <> 0 || marbles < 12 then
    invalid_arg "Number of marbles must be a multiple of 12"
  else
    let rec fill_pit pit x  =
      match x with
      | 0 -> pit
      | i ->
          let updated_pit =
            MarblePit.add i (Marble.create_marble i random_color) pit
          in
          fill_pit updated_pit (i - 1)
    in
    List.fold_left
      (fun (board: t) key ->
        let bag = ref (fill_pit MarblePit.empty (marbles / 12)) in

        MancalaBoard.add key bag board)
      MancalaBoard.empty (list_ascending 13)

(*[random_order array] creates a list containing ints ascending from 1 to the
  length of the list in random order. Source: octachron. “More Natural/Preferred
  Way to Shuffle an Array.” OCaml, May 2017,
  discuss.ocaml.org/t/more-natural-preferred-way-to-shuffle-an-array/217. *)
let random_order num =
  let array = Array.of_list (list_ascending num) in
  for i = num - 1 downto 1 do
    let k = Random.int (i + 1) in
    let x = array.(k) in
    array.(k) <- array.(i);
    array.(i) <- x 
  done;
  Array.to_list array

let marbles_at_pos pos (board : t) =
  MarblePit.cardinal !(MancalaBoard.find pos board)

  let draw_board (board : t) =
    let board = MancalaBoard.bindings board in
    String.concat "\n"
      (List.map
         (fun (a, b) ->
           string_of_int a ^ ": "
           ^ String.concat ", "
               (List.map (fun (c, d) -> draw_marble d) (MarblePit.bindings !b)))
         board)

let move_marbles (board : t) pos =
  if pos > 12 || pos < 0 then invalid_arg "Position does not exist on board"
  else
    (* let marbles_to_move = marbles_at_pos pos board in  *)
    let curr_pit = MancalaBoard.find pos board in
    let rec internal_move position group marble_indices =
        (* print_endline "reach1"; *)
        match marble_indices with
        | [] -> ()
        | h :: t ->
          let new_pos = if position >= 12 then 0 else position + 1 in
        let next_pit = MancalaBoard.find new_pos board in
            print_endline (string_of_int h);
            (* print_endline (draw_board board); *)
            let __ = MarblePit.add new_pos (MarblePit.find h group) !next_pit in
            internal_move position (MarblePit.remove h !curr_pit) t
    in
    internal_move pos !curr_pit [1;2;3;0]



let winner (board : t) = ""
