open Final

let rec return () =
  print_endline "\nWould you like to return to your game? Type 'yes' if so: ";
  if read_line () = "yes" then () else return ()

let run_instructions () =
  print_endline
    "Instructions:\n\
     Setup and terminology- A pit is a 'hole' on the board that can store \
     marbles. A mancala is the final pit on either side of the board.\n\
     Rules- The aim of the game is to move all marbles from the pits to the \
     mancalas. The user with more marbles in their mancala at the end is the \
     winner!\n\
     Steps- Select a pit containing marbles. Then, for every marble in that \
     pit, you will drop one into the subsequent pits, until there are no more \
     in your hand. If your final marble falls into your mancala, you \
     immediately get another turn! Then, the players swap."

let run_help () = print_endline "print supported commands + how to play"

let rec run_loop b i =
  try
    ANSITerminal.erase Above;
    ANSITerminal.set_cursor 1 1;
    print_endline ("Current move: " ^ string_of_int i);
    print_endline ("Current player: " ^ string_of_int (((i + 1) mod 2) + 1));
    print_endline (Board.draw_board b);
    let input = read_line () in
    match input with
    | "instructions" ->
        run_instructions ();
        return ();
        run_loop b i
    | "help" ->
        run_help ();
        return ();
        run_loop b i
    | "" -> ()
    | "exit" -> raise Exit
    | _ ->
        print_endline
          "That command is not supported. Type help to see a list of supported \
           commands, or instructions for the game instructions.";
        run_loop b (i + 1)
  with e -> (
    match e with
    | Exit ->
        print_endline "Exiting now.";
        exit 0
    | _ ->
        print_endline "An error occurred.";
        run_loop b i)

let rec run_welcome () =
  print_endline
    "\n\n\
     Would you like to play now, or familiarize yourself with our commands?\n\n\
     Type 'play' to start a game, 'instructions' to learn how to play mancala, \
     or 'help' to learn our commands!";
  match read_line () with
  | "play" ->
      let b = Board.initialize_board 24 in
      run_loop b 1;
      run_welcome ()
  | "help" ->
      run_help ();
      run_welcome ()
  | "instructions" ->
      run_instructions ();
      run_welcome ()
  | _ -> ()

let () =
  print_endline "Welcome to Mancala!";
  run_welcome ()
