type t
(**The type of a board*)

exception Winner of int
(**[Winner message] will be thrown if a winner is detected*)

val initialize_board : int -> string -> t
(**[initialize_board num_marbles] creates the default version of a standard
   mancala board with [num_marbles] marbles distributed evenly between the 12
   small pits. Raises [Invalid_arg] if [marbles] is less than 12 and/or not a
   multiple of 12*)

val marbles_at_pos : int -> t -> int
(**[marbles_at_post board pos] is the number of marbles at [pos] in [board].*)

val move_marbles : t -> int -> int -> bool
(**[move_marbles board pos] moves all marbles at [pos]. The marbles are one by
   one dropped into the successors of [pos] until all of them have been
   distributed. EDIT SPEC TO REFLECT EXTRA TURN STUFF. Raises [Invalid_arg] if
   [pos] does not exist on [board]*)

val winner : t -> int -> int option
(**[winner board] is the mancala pit of the game's winner. The game ends when
   all marbles are in either pit 0 or 7. If the game has not ended and
   [winner board] is called, [None] is returned. If the game is over, the
   mancala with more marbles will be returned. For example, if the game ends and
   the pit at 0 has more marbles than 7, [Some 0] is the result of a call to
   [winner]. *)

val draw : t -> unit
(**[draw board] is the birdseye view of a mancala board *)
