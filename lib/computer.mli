type player =
  | Player1
  | Player2

type difficulty =
  | Easy
  | Medium
  | Hard

val available_moves : Board.t -> player -> int list
val select_move : Board.t -> player -> difficulty -> int
