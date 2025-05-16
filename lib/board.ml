open Marble
module MancalaBoard = Map.Make (Int)

(*[pit] holds the marbles placed inside it*)
type pit = Marble.t list

(*the mode chosen for the game to be played*)
type mode =
  | Classic
  | Avalanche
  | Capture

type t = {
  mutable board : pit MancalaBoard.t;
  mode : mode;
}
(** AF: A value of type [t] represents a board with 12 small pits and 2 large
    pits. The pits hold marbles and are implemented as a list.

    RI: None *)

(*file can now use Random*)
let () = Random.self_init ()

(*[random_color ()] is 'red' 'blue' 'yellow' or 'green' based on randomness*)
let random_color () =
  let choice = Random.int 4 in
  if choice = 0 then "red"
  else if choice = 1 then "yellow"
  else if choice = 2 then "green"
  else "blue"

let initialize_board marbles mode =
  if marbles mod 12 <> 0 || marbles < 12 then
    invalid_arg "Number of marbles must be a multiple of 12"
  else
    let rec initialize_pit color_index n pit =
      if n = 0 then pit
      else if color_index = 0 then
        initialize_pit 1 (n - 1)
          (Marble.create_marble 0 (random_color ()) :: pit)
      else if color_index = 1 then
        initialize_pit 2 (n - 1)
          (Marble.create_marble 0 (random_color ()) :: pit)
      else if color_index = 2 then
        initialize_pit 3 (n - 1)
          (Marble.create_marble 0 (random_color ()) :: pit)
      else
        initialize_pit 0 (n - 1)
          (Marble.create_marble 0 (random_color ()) :: pit)
    in

    let board =
      List.fold_left
        (fun acc key ->
          let n =
            if key = 0 || key = 7 then []
            else initialize_pit 0 (marbles / 12) []
          in

          MancalaBoard.add key n acc)
        MancalaBoard.empty
        (List.init 14 (fun x -> x))
    in
    let m =
      match mode with
      | "classic" -> Classic
      | "avalanche" -> Avalanche
      | "capture" -> Capture
      | _ -> failwith "Unsupported mode type"
    in
    { board; mode = m }

let marbles_at_pos pos (board : t) =
  List.length (MancalaBoard.find pos board.board)

(*[tally marbles board keys] is the total number of marbles in [board] at the
  keys that [keys] specify. This is a helper function so bisect coverage cannot
  be tested*)
let tally_marbles board keys =
  List.fold_left
    (fun acc key ->
      match MancalaBoard.find_opt key board.board with
      | Some marbles -> acc + List.length marbles
      | None -> acc)
    0 keys

(*[get_pit pos board] is the pit at [pos] in [board]*)
let get_pit pos board = MancalaBoard.find pos board.board

let marbles_to_mancala board keys mancala_i =
  List.iter
    (fun index ->
      let marbles = get_pit index board in
      board.board <- MancalaBoard.add index [] board.board;
      board.board <-
        MancalaBoard.add mancala_i
          (get_pit mancala_i board @ marbles)
          board.board)
    keys

let winner board player =
  if
    (player = 1 && tally_marbles board [ 1; 2; 3; 4; 5; 6 ] = 0)
    || (player = 2 && tally_marbles board [ 8; 9; 10; 11; 12; 13 ] = 0)
  then (
    marbles_to_mancala board [ 1; 2; 3; 4; 5; 6 ] 7;
    marbles_to_mancala board [ 8; 9; 10; 11; 12; 13 ] 0;

    let p1_marbles = marbles_at_pos 7 board in
    let p2_marbles = marbles_at_pos 0 board in

    if p1_marbles > p2_marbles then Some 1
    else if p1_marbles = p2_marbles then Some 3 (*tie*)
    else Some 2)
  else None

let draw (board : t) player =
  ANSITerminal.set_cursor 0 3;
  ANSITerminal.erase Below;
  let draw_marble marbles index =
    if index < List.length marbles then
      print_string (Marble.draw_marble (List.nth marbles index))
    else print_string " " (* Empty space if no marble at this index *)
  in
  (* mancala at 0*)
  let pit_0 = get_pit 0 board in
  ANSITerminal.print_string
    [ (if player = 1 then ANSITerminal.black else ANSITerminal.Bold) ]
    "\t -------------\n";
  for x = 0 to 4 do
    ANSITerminal.print_string
      [ (if player = 1 then ANSITerminal.black else ANSITerminal.Bold) ]
      "\t|            |";
    flush stdout;
    print_string "\027[9D";
    (* ESC [ 3 D — cursor left 3 *)
    let counter = ref 0 in

    while !counter < 4 do
      draw_marble pit_0 ((x * 4) + !counter);
      counter := !counter + 1
    done;

    flush stdout;
    print_newline ()
  done;
  ANSITerminal.print_string
    [ (if player = 1 then ANSITerminal.black else ANSITerminal.Bold) ]
    "\t -------------\n";

  (*inner pits*)
  let p1_pit_index = ref 13 in
  let p2_pit_index = ref 1 in
  while !p1_pit_index > 7 && !p2_pit_index < 7 do
    print_endline
      ((if player = 1 then string_of_int (7 - !p2_pit_index) else "")
      ^ "\t\t "
      ^ if player = 2 then string_of_int (14 - !p1_pit_index) else "");
    let p1_marbles = get_pit !p1_pit_index board in
    let p2_marbles = get_pit !p2_pit_index board in
    print_endline " -----------\t -----------";
    for j = 0 to 2 do
      print_string "|            | |            |";
      flush stdout;
      print_string "\027[8D";
      (* ESC [ 3 D — cursor left 3 *)
      let row_index = j * 6 in
      for c1 = 0 to 5 do
        draw_marble p1_marbles (row_index + c1)
      done;
      flush stdout;
      print_string "\027[22D";
      (* ESC [ 3 D — cursor left 3 *)
      for c2 = 0 to 5 do
        draw_marble p2_marbles (row_index + c2)
      done;
      flush stdout;
      print_newline ()
    done;
    print_endline " -----------\t -----------";
    p1_pit_index := !p1_pit_index - 1;
    p2_pit_index := !p2_pit_index + 1
  done;

  (*mancala at 7*)
  let pit_7 = get_pit 7 board in
  ANSITerminal.print_string
    [ (if player = 1 then ANSITerminal.Bold else ANSITerminal.black) ]
    "\t -------------\n";
  for x = 0 to 4 do
    ANSITerminal.print_string
      [ (if player = 1 then ANSITerminal.Bold else ANSITerminal.black) ]
      "\t|            |";
    flush stdout;
    print_string "\027[9D";
    (* ESC [ 3 D — cursor left 3 *)
    let counter = ref 0 in

    while !counter < 4 do
      draw_marble pit_7 ((x * 4) + !counter);
      counter := !counter + 1
    done;

    flush stdout;
    print_newline ()
  done;
  ANSITerminal.print_string
    [ (if player = 1 then ANSITerminal.Bold else ANSITerminal.black) ]
    "\t -------------\n"

(*[display_marble_drop position marble board] displays what dropping [marble]
  into its correct pit looks like*)
let display_marble_drop position marble board player =
  Lwt.bind (Lwt_unix.sleep 0.5) (fun () ->
      draw board player;
      Lwt.bind (Lwt_io.flush Lwt_io.stdout) (fun () -> Lwt.return ()))

(*[move_helper_lwt position marbles_remaining board_acc player] moves the
  marbles at a pit forward, skipping the opponent's mancala*)
let rec move_helper_lwt position marbles_remaining board_acc player =
  match marbles_remaining with
  | [] -> Lwt.return board_acc
  | h :: t ->
      let next_pos = if position = 13 then 0 else position + 1 in
      let player_mancala_check =
        if next_pos = 7 && player = 2 then 8
        else if next_pos = 0 && player = 1 then 1
        else next_pos
      in
      let existing = MancalaBoard.find player_mancala_check board_acc in
      let updated = existing @ [ h ] in
      let board_acc' =
        MancalaBoard.add player_mancala_check updated board_acc
      in

      (* Update the board temporarily to display this drop *)
      let temp_board = { board = board_acc'; mode = Classic } in
      (* Temporary board just for display *)
      Lwt.bind (display_marble_drop player_mancala_check h temp_board player)
        (fun () -> move_helper_lwt player_mancala_check t board_acc' player)

let move_marbles (board : t) pos player =
  if pos > 13 || pos < 0 then invalid_arg "Position does not exist on board"
  else if pos = 0 || pos = 7 then invalid_arg "Cannot move marbles from a store"
  else if marbles_at_pos pos board = 0 then
    invalid_arg ("Pit " ^ string_of_int pos ^ " is empty.")
  else
    (*[marbles_list p b] is the list of marbles at [p] in [b]*)
    let marbles_list p b = MancalaBoard.find p b.board in
    (*[new_board p b] is [b] with the pit at [p] emptied*)
    let new_board p b = MancalaBoard.add p [] b.board in

    (*[get_new_pos_avalanche pos count player] is the pit index of the last
      marble to be dropped for avalanche mode*)
    let rec get_new_pos_avalanche pos count player =
      if count = 0 then pos
      else
        let next_pos = (pos + 1) mod 14 in
        let skip =
          (player = 1 && next_pos = 0) || (player = 2 && next_pos = 7)
        in
        let actual_next = if skip then (next_pos + 1) mod 14 else next_pos in
        get_new_pos_avalanche actual_next (count - 1) player
    in

    (*[get_new_pos pos count] is the pit index of the last marble to be
      dropped*)
    let rec get_new_pos pos count =
      if (player = 1 && pos + count > 13) || (player = 2 && pos + count > 20)
      then ((pos + count) mod 14) + 1
      else (pos + count) mod 14
    in

    let p1 = if pos >= 1 && pos <= 6 then true else false in
    let p2 = if pos >= 8 && pos <= 13 then true else false in
    let new_pos = get_new_pos (marbles_at_pos pos board) pos in

    match board.mode with
    | Classic ->
        Lwt_main.run
          (Lwt.bind
             (move_helper_lwt pos (marbles_list pos board) (new_board pos board)
                player)
             (fun new_board_state ->
               board.board <- new_board_state;
               Lwt.return ()));
        if (p1 && new_pos = 7) || (p2 && new_pos = 0) then true else false
    | Avalanche ->
        let rec move_avalanche_lwt p b =
          let marbles = MancalaBoard.find p b.board in
          let temp_board = MancalaBoard.add p [] b.board in
          let new_avalance_pos =
            get_new_pos_avalanche p (List.length marbles) player
          in
          Lwt.bind (move_helper_lwt p marbles temp_board player)
            (fun new_board_state ->
              b.board <- new_board_state;
              let landed = new_avalance_pos in
              if landed = 0 || landed = 7 then Lwt.return true
              else if marbles_at_pos landed b = 1 then Lwt.return false
              else move_avalanche_lwt landed b)
        in
        Lwt_main.run (move_avalanche_lwt pos board)
    | Capture ->
        Lwt_main.run
          (Lwt.bind
             (move_helper_lwt pos (marbles_list pos board) (new_board pos board)
                player)
             (fun new_board_state ->
               board.board <- new_board_state;
               Lwt.return ()));
        if (p1 && new_pos = 7) || (p2 && new_pos = 0) then true
        else if
          p1
          && (new_pos >= 1 && new_pos <= 6)
          && marbles_at_pos new_pos board = 1
          && marbles_at_pos (14 - new_pos) board > 0
          || p2
             && (new_pos >= 8 && new_pos <= 13)
             && marbles_at_pos new_pos board = 1
             && marbles_at_pos (14 - new_pos) board > 0
        then begin
          let mancala_index = if p1 then 7 else 0 in
          Lwt_main.run (Lwt.bind (Lwt_unix.sleep 0.5) (fun () -> Lwt.return ()));
          board.board <-
            MancalaBoard.add mancala_index
              (*captured stones + stone that landed in the empty hole added to
                player's mancala*)
              (MancalaBoard.find mancala_index board.board
              @ MancalaBoard.find (14 - new_pos) board.board
              @ MancalaBoard.find new_pos board.board)
              board.board;
          board.board <- MancalaBoard.add (14 - new_pos) [] board.board;
          board.board <- MancalaBoard.add new_pos [] board.board;
          draw board player;
          (* Redraw the board after capture *)
          false
        end
        else false

(**[string_rep board player] is the string representation of [board], as seen on
   [player]'s screen.*)
let string_rep (board : t) player =
  let buffer = Buffer.create 1024 in

  let add_str str = Buffer.add_string buffer str in

  let add_nl () = Buffer.add_string buffer "\n" in

  let draw_marble_str marbles index =
    if index < List.length marbles then
      Marble.draw_marble (List.nth marbles index)
    else " "
  in

  let pit_0 = get_pit 0 board in
  add_str "\t -------------\n";
  for x = 0 to 4 do
    add_str "\t|            |";

    let marbles_row =
      String.concat ""
        (List.init 4 (fun i -> draw_marble_str pit_0 ((x * 4) + i)))
    in

    let len = String.length marbles_row in
    add_str (String.sub marbles_row 0 (min len 9));
    add_nl ()
  done;
  add_str "\t -------------\n";

  let p1_pit_index = ref 13 in
  let p2_pit_index = ref 1 in
  while !p1_pit_index > 7 && !p2_pit_index < 7 do
    add_str
      ((if player = 1 then string_of_int (7 - !p2_pit_index) else "")
      ^ "\t\t "
      ^ if player = 2 then string_of_int (14 - !p1_pit_index) else "");
    add_nl ();

    add_str " -----------\t -----------\n";

    for j = 0 to 2 do
      let p1_marbles = get_pit !p1_pit_index board in
      let p2_marbles = get_pit !p2_pit_index board in

      add_str "|            | |            |";

      let row_index = j * 6 in

      let p1_marbles_row =
        String.concat ""
          (List.init 6 (fun i ->
               if row_index + i < List.length p1_marbles then
                 draw_marble_str p1_marbles (row_index + i)
               else " "))
      in

      let p2_marbles_row =
        String.concat ""
          (List.init 6 (fun i ->
               if row_index + i < List.length p2_marbles then
                 draw_marble_str p2_marbles (row_index + i)
               else " "))
      in

      let combined_line =
        String.sub "|            | |            |" 0 14
        ^ String.sub p2_marbles_row 0 (min 8 (String.length p2_marbles_row))
        ^ " | |"
        ^ String.sub p1_marbles_row 0 (min 8 (String.length p1_marbles_row))
        ^ "    |"
      in
      add_str combined_line;
      add_nl ()
    done;

    add_str " -----------\t -----------\n";

    p1_pit_index := !p1_pit_index - 1;
    p2_pit_index := !p2_pit_index + 1
  done;

  (* mancala at 7 (player 1's store) *)
  let pit_7 = get_pit 7 board in
  add_str "\t -------------\n";
  for x = 0 to 4 do
    add_str "\t|            |";

    let marbles_row =
      String.concat ""
        (List.init 4 (fun i -> draw_marble_str pit_7 ((x * 4) + i)))
    in

    let len = String.length marbles_row in
    add_str (String.sub marbles_row 0 (min len 9));
    add_nl ()
  done;
  add_str "\t -------------\n";

  Buffer.contents buffer
