type color =
  | Red
  | Blue
  | Green
  | Yellow

type t = {
  mutable position : int;
  color : color;
}

let create_marble pos color = { position = pos; color }
let move_forward marble = marble.position <- marble.position + 1

let draw_marble marble =
  let symbol = "*" in
  match marble.color with
  | Red -> "\027[31m" ^ symbol ^ "\027[0m"
  | Blue -> "\027[34m" ^ symbol ^ "\027[0m"
  | Green -> "\027[32m" ^ symbol ^ "\027[0m"
  | Yellow -> "\027[33m" ^ symbol ^ "\027[0m"
