type color =
  | Red
  | Blue
  | Green
  | Yellow

(** AF: A value of type [t] represents a marble such that: [position] is the
    marble's current location on the board and [color] is the color of the
    marble, stored internally as a variant. *)

(** RI: [position] is a non-negative integer representing a valid board
    position. *)

type t = {
  mutable position : int;
  color : color;
}

let color_of_string s =
  match String.lowercase_ascii s with
  | "red" -> Red
  | "blue" -> Blue
  | "green" -> Green
  | "yellow" -> Yellow
  | _ -> failwith ("Unknown color: " ^ s)

let create_marble (pos : int) (color_str : string) =
  { position = pos; color = color_of_string color_str }

let move_forward marble = marble.position <- marble.position + 1

let draw_marble marble : string =
  let marble_symbol = "o" in
  match marble.color with
  | Red -> "\027[31m" ^ marble_symbol ^ "\027[0m"
  | Blue -> "\027[34m" ^ marble_symbol ^ "\027[0m"
  | Green -> "\027[32m" ^ marble_symbol ^ "\027[0m"
  | Yellow -> "\027[33m" ^ marble_symbol ^ "\027[0m"
