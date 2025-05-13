(** Module for the Mancala server implementation *)

(** Represents the state of a Mancala game *)
type game_state = {
  board : Board.t;
  current_player : int;
  mutable player1_conn : (Lwt_io.input_channel * Lwt_io.output_channel) option;
  mutable player2_conn : (Lwt_io.input_channel * Lwt_io.output_channel) option;
  mode : string;
  marbles : int;
}

(** [create_game_state mode marbles] creates a new game state with the specified mode
    and number of marbles per pit *)
val create_game_state : string -> int -> game_state

(** [serialize_game_state gs player] converts the game state to a string representation
    that can be sent to the client for player [player] *)
val serialize_game_state : game_state -> int -> string

(** [send_to_player player_num message] sends a message to the player with number [player_num] *)
val send_to_player : int -> string -> unit Lwt.t

(** [broadcast_message message] sends a message to both players *)
val broadcast_message : string -> unit Lwt.t

(** [process_move pit player_num] processes a move from player [player_num] on pit [pit] *)
val process_move : int -> int -> unit Lwt.t

(** [run_server port mode marbles] starts a server on port [port] with game mode [mode]
    and [marbles] marbles per pit. Returns a Lwt thread that completes when the server
    terminates. *)
val run_server : int -> string -> int -> unit Lwt.t

(** [start_server port mode marbles] starts a Mancala server on [port] with game mode [mode]
    and [marbles] marbles per pit. This function blocks until the server is terminated. *)
val start_server : int -> string -> int -> unit