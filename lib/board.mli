type t
(**The type of a board*)

val initialize_board : int -> string -> t
(**[initialize_board num_marbles] creates the default version of a standard
   mancala board with [num_marbles] marbles distributed evenly between the 12
   small pits. Raises [Invalid_arg] if [marbles] is less than 12 and/or not a
   multiple of 12*)

val marbles_at_pos : int -> t -> int
(**[marbles_at_post board pos] is the number of marbles at [pos] in [board].*)

val move_marbles : t -> int -> unit
(**[move_marbles board pos] moves all marbles at [pos]. The marbles are one by
   one dropped into the successors of [pos] until all of them have been
   distributed. Raises [Invalid_arg] if [pos] does not exist on [board]*)

val draw_board : t -> string
(**[draw_board board] is the birdseye view of a mancala board *)

val winner : t -> string
(**[winner board] is the name of the game's winner. If the game is still in
   play, the empty string is returned. *) 
