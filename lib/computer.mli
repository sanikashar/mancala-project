type player =
  | Player1
  | Player2  (**The type of a player*)

type difficulty =
  | Easy
  | Medium
  | Hard  (**The level of difficulty the computer runs on*)

val available_moves : Board.t -> player -> int list
(**[available_moves board player] is the list of pits [player] can
   take from*)

val select_move : Board.t -> player -> difficulty -> int
(**[select_move board player difficulty] selects which pit number [player] moves
   marbles from in [board] depending on the [difficulty] level being played*)
