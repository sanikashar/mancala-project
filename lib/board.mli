type t
(**The type of a board*)

val initialize_board : int -> string -> t
(**[initialize_board num_marbles] creates the default version of a standard
   mancala board with [num_marbles] marbles distributed evenly between the 12
   small pits. Raises [Invalid_arg] if [marbles] is less than 12 and/or not a
   multiple of 12*)

val marbles_at_pos : int -> t -> int
(**[marbles_at_post board pos] is the number of marbles at [pos] in [board].*)

val move_marbles : t -> int -> int -> bool
(**[move_marbles board pos player] moves all marbles at [pos] for [player]. The marbles are one by
   one dropped into the successors of [pos] (excluding the opponent's mancala)
   until all of them have been distributed. If the last marble dropped is one's
   own mancala, the player gets to go again and [move_marbles] is true.
   Otherwise, [move_marbles is false]. Raises [Invalid_arg] if [pos] does not
   exist on [board]*)

val winner : t -> int -> int option
(**[winner board player] is the player number of the game's winner, [Some 1] or
   [Some 2]. [winner] returns [Some 3] if there is a tie. The game ends when on
   [player]'s turn, they do not have any marbles to move. The player with the
   most marbles in their pits and mancala combined then wins the game. If there
   is no winner yet, the function returns [None]*)

val draw : t -> int -> unit
(**[draw board player] is the birdseye view of a mancala board. If [player] is 1
   or 2, numbers corresponding to the pit the user may want to choose from
   appear *)

val tally_marbles : t -> int list -> int
(**[tally_marbles board pits] returns the total number of marbles across the
   given pit indices *)

val get_pit : int -> t -> Marble.t list
(**[get_pit pos board] returns the list of marbles in pit [pos] on [board] *)

val random_color : unit -> string
(**[random_color ()] returns one of ["red"; "yellow"; "green"; "blue"] based on
   randomness *)

val export_board_state : t -> (int * int) list
(** [export_board_state board] returns a list of (position, marble_count) pairs
*)

val apply_board_state : t -> (int * int) list -> unit
(** [apply_board_state board state] updates the board to reflect the given state
*)
