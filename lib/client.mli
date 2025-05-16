(** Module for the Mancala client implementation *)

(** Client-side representation of the game board *)
module ClientBoard : sig
  type t
  (** The type representing a client-side board *)

  val create : int array -> t
  (** [create pits_array] creates a client board representation from an array of
      pit values *)

  val marbles_at_pos : int -> t -> int
  (** [marbles_at_pos pos board] returns the number of marbles at position [pos]
      in [board] *)

  val draw : t -> int -> string
  (** [draw board player] displays the board from the perspective of [player] *)
end

val parse_board_to_array : string -> int array
(** [parse_board_to_array board_data] parses a string representation of the
    board state into an array of integers representing the number of marbles in
    each pit *)

val handle_server_msg :
  string -> Lwt_io.input_channel -> Lwt_io.output_channel -> unit Lwt.t
(** [handle_server_msg msg in_chan out_chan] processes a message from the server
    and updates the client state accordingly *)

val connect : string -> int -> unit Lwt.t
(** [connect addr port] connects to a Mancala server at address [addr] on port
    [port] and starts the game client. This function handles all user
    interactions and blocks until the game is over or the connection is
    terminated. *)

val run_client : unit -> unit
