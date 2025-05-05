type player

type difficulty

val available_moves: Board.t -> player -> int list

val select_move: Board.t -> player -> difficulty -> int

