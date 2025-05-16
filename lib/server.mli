type game_state = {
  board : Board.t;
  mutable current_player : int;
  mutable player1_conn : (Lwt_io.input_channel * Lwt_io.output_channel) option;
  mutable player2_conn : (Lwt_io.input_channel * Lwt_io.output_channel) option;
  mode : string;
  marbles : int;
}
(** Represents the state of a Mancala game *)

val game : game_state option ref
(** [game] is a reference to the current game state.*)

val string_of_sockaddr : Unix.sockaddr -> string
(** A human-readable string representing the socket address [addr].*)

val create_game_state : string -> int -> game_state
(** [create_game_state mode marbles] creates a new game state with the specified
    mode and number of marbles per pit *)

val serialize_game_state : game_state -> int -> string
(** [serialize_game_state gs player] converts the game state to a string
    representation that can be sent to the client for player [player] *)

val send_to_player : int -> string -> unit Lwt.t
(** [send_to_player player_num message] sends a message to the player with
    number [player_num] *)

val broadcast_message : string -> unit Lwt.t
(** [broadcast_message message] sends a message to both players *)

val process_move : int -> int -> unit Lwt.t
(** [process_move pit player_num] processes a move from player [player_num] on
    pit [pit] *)

val run_server : int -> string -> int -> unit Lwt.t
(** [run_server port mode marbles] starts a server on port [port] with game mode
    [mode] and [marbles] marbles per pit. Returns a Lwt thread that completes
    when the server terminates. *)

val start_server : int -> string -> int -> unit
(** [start_server port mode marbles] starts a Mancala server on [port] with game
    mode [mode] and [marbles] marbles per pit. This function blocks until the
    server is terminated. *)
