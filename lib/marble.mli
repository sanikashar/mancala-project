type color
(** [color] represents the possible colors of a marble: Red, Blue, Green, or
    Yellow. *)

type t
(** represents a marble.*)

val create_marble : int -> string -> t
(** [create_marble pos color] creates a new marble with the given [pos] and
    [color].*)

val color_of_string : string -> color
(** [color_of_string s] converts a string to the corresponding [color] variant.
*)

val move_forward : t -> unit
(** [move_forward marble] moves [marble] one step forward by incrementing its
    [position] by 1.*)

val draw_marble : t -> string
(** [draw_marble marble] returns a string representation of the marble as a
    colored string "o".*)
