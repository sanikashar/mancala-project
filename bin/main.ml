let run_instructions =
  print_endline
    "Instructions:\n\
     Setup and terminology- A pit is a 'hole' on the board that can store \
     marbles. A mancala is the final pit on either side of the board.\n\
    \ Rules- The aim of the game is to move all marbles from the pits to the \
     mancalas. The user with more marbles in their mancala at the end is the \
     winner!\n\
    \ Steps- Select a pit containing marbles. Then, for every marble in that \
     pit, you will drop one into the subsequent pits, until there are no more \
     in your hand. If your final marble falls into your mancala, you \
     immediately get another turn! Then, the players swap."
let run_help = print_endline "print supported commands + how to play"
let rec run_loop b =
  let input = read_line () in
  match input with
  | "instructions" ->
      run_instructions;
      run_loop b
  | "help" -> run_help; run_loop b; 
  | "" -> ()
  | _ ->
      print_endline
        "That command is not supported. Type help to see a list of supported \
         commands, or instructions for the game instructions."

let () = print_endline "Welcome to Mancala!"
