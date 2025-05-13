(** Module for the Mancala client implementation *)

(** Client-side representation of the game board *)
module ClientBoard : sig
  (** The type representing a client-side board *)
  type t

  (** [create pits_array] creates a client board representation from an array of pit values *)
  val create : int array -> t

  (** [marbles_at_pos pos board] returns the number of marbles at position [pos] in [board] *)
  val marbles_at_pos : int -> t -> int

  (** [draw board player] displays the board from the perspective of [player] *)
  val draw : t -> int -> unit
end

(** [parse_board_to_array board_data] parses a string representation of the board state
    into an array of integers representing the number of marbles in each pit *)
val parse_board_to_array : string -> int array

(** [handle_server_msg msg in_chan out_chan] processes a message from the server and
    updates the client state accordingly *)
val handle_server_msg : string -> Lwt_io.input_channel -> Lwt_io.output_channel -> unit Lwt.t

(** [connect addr port] connects to a Mancala server at address [addr] on port [port]
    and starts the game client. This function handles all user interactions and
    blocks until the game is over or the connection is terminated. *)
val connect : string -> int -> unit Lwt.t

val run_client: unit -> unit