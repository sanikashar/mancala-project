type color =
  | Red
  | Blue
  | Green
  | Yellow

  (** AF: A value of type [t] represents a marble such that: [position] is the
    marble's current location on the board and [color] is the color of the
    marble,held in a record. *)
(**RI: [position] is a non-negative integer
    representing a valid board position. *)
type t = {
  mutable position : int;
  color : color;
}

let create_marble pos color = 
  let c = match (String.lowercase_ascii color) with 
  |"red" -> Red
  |"blue" -> Blue
  |"green" -> Green
  |"yellow" -> Yellow 
  |_ -> invalid_arg "Color does not exist!" in
  { position = pos; color = c }
let move_forward marble = marble.position <- marble.position + 1

let draw_marble marble =
  let marble_symbol = "o" in
  match marble.color with
  | Red -> "\027[31m" ^ marble_symbol ^ "\027[0m"
  | Blue -> "\027[34m" ^ marble_symbol ^ "\027[0m"
  | Green -> "\027[32m" ^ marble_symbol ^ "\027[0m"
  | Yellow -> "\027[33m" ^ marble_symbol ^ "\027[0m"
