open Final
open Computer

(**[mode] determines who the players are: human vs human or human vs computer*)
type mode =
  | HvH
  | HvC of difficulty

(**The name of player 1 *)
let player_1 = ref "Player 1"

(**The name of player 2*)
let player_2 = ref "Player 2"

(**[player_name x] is the name of the player depending on if they are player 1
   or player 2*)
let player_name x = if x = 1 then !player_1 else !player_2

(**[return ()] provides gives user the option to resume play of a paused game or
   exit*)
let rec return () =
  print_endline
    "\n\
     Would you like to return to your game? Type [yes] if so, or [no] to exit: ";
  let input = String.lowercase_ascii (read_line ()) in
  if input = "yes" then () else if input = "no" then exit 0 else return ()

(**[run_instructions ()] prints mancala's terminology, rules, and basic
   game-play information*)
let run_instructions () =
  print_endline
    "\n\
     Instructions:\n\n\
     Setup and terminology- A pit is a 'hole' on the board that can store \
     marbles. A mancala is the final pit on either side of the board. Once a \
     marble enters a mancala, it cannot be moved. Each player has their own \
     mancala. \n\n\
     Rules- The aim of the game is to move as many marbles as possible from \
     the pits to one's mancalas. Once there are no more marble to move in \
     normal pits, the marbles in the mancalas will be tallied. The user with \
     more marbles is the winner!\n\n\
     Steps- Select a pit containing marbles. Then, for every marble in that \
     pit, you will drop one into the subsequent pits, until there are no more \
     in your hand. Skip your opponent's mancala. More information about \
     different modes of game play will be provided later."

(**[run_help ()] prints a help message for users confused about how to use
   terminal to play the game *)
let run_help () =
  print_endline
    "To select a pit, enter the index of the pit. For example, to select pit \
     four, enter [4].\n\
     Pits number 0 and 7 are the mancalas, and should not be chosen."

(**[choose_game_mode ()] takes user input regarding who is playing the game
   (human vs human or human vs computer), player names, and the level of
   difficulty the computer operates at (if applicable)*)
let rec choose_game_difficulty () =
  print_endline "\nPlease select your game opponent:";
  print_endline " [1] Human vs Human";
  print_endline " [2] Human vs Computer";
  match String.trim (read_line ()) with
  | "1" ->
      print_string "\nEnter player 1's name: ";
      let p1 = read_line () in
      print_string "Enter player 2's name: ";
      let p2 = read_line () in
      player_1 := p1;
      player_2 := p2;
      HvH
  | "2" ->
      print_string "\nEnter your name: ";
      let p1 = read_line () in
      player_1 := p1;
      player_2 := "Computer";
      print_endline "\nSelect your difficulty: [easy], [medium], or [hard]:";
      let d =
        match String.lowercase_ascii (read_line ()) with
        | "easy" -> Easy
        | "medium" -> Medium
        | "hard" -> Hard
        | _ ->
            print_endline "Invalid, selecting\n Hard";
            Hard
      in
      HvC d
  | "exit" ->
      print_endline "Exiting now.";
      exit 0
  | _ ->
      print_endline "Invalid choice, please enter 1 or\n 2.";
      choose_game_difficulty ()

(**[run_loop mode b i] continually steps the game on board [b] forward using [i]
   to keep track of which player's turn it is and [mode] to tell the computer
   what level of difficulty to play at (if applicable) *)
let rec run_loop mode b i =
  match Board.winner b (((i + 1) mod 2) + 1) with
  | None -> begin
      let current_player = ((i + 1) mod 2) + 1 in
      if mode <> HvH && current_player = 2 then (
        let diff =
          match mode with
          | HvC d -> d
          | _ -> assert false
        in
        let pit =
          Computer.select_move b
            (if current_player = 1 then Computer.Player1 else Computer.Player2)
            diff
        in
        print_endline ("Computer chooses pit " ^ string_of_int pit ^ "...");
        Unix.sleep 1;
        ignore (Board.move_marbles b pit current_player);
        run_loop mode b (i + 1))
      else
        let () =
          try
            ANSITerminal.erase Above;
            ANSITerminal.set_cursor 1 1;
            print_endline ("Current move: " ^ string_of_int i);
            print_endline
              ("Current player: " ^ player_name (((i + 1) mod 2) + 1));
            Board.draw b;
            print_endline
              "Enter your next move, or type [help], [instructions], or [exit].";
            let input = String.lowercase_ascii (read_line ()) in
            match input with
            | "instructions" ->
                run_instructions ();
                return ();
                run_loop mode b i
            | "help" ->
                run_help ();
                return ();
                run_loop mode b i
            | "1"
            | "2"
            | "3"
            | "4"
            | "5"
            | "6"
            | "8"
            | "9"
            | "10"
            | "11"
            | "12"
            | "13" ->
                let valid_pit_for_player pit player =
                  match player with
                  | 1 -> pit >= 1 && pit <= 6
                  | 2 -> pit >= 8 && pit <= 13
                  | _ -> false
                in
                let pit = int_of_string input in
                let current_player = ((i + 1) mod 2) + 1 in
                if not (valid_pit_for_player pit current_player) then (
                  print_endline
                    "It is not your turn. A a pit from the other side board is \
                     expected.";
                  return ();
                  run_loop mode b i)
                else if Board.move_marbles b pit current_player then
                  run_loop mode b i
                else run_loop mode b (i + 1)
            | "7" | "0" ->
                print_endline
                  "You can't move marbles from a mancala pit. Please select \
                   another pit.";
                return ();
                run_loop mode b i
            | "exit" -> raise Exit
            | _ ->
                print_endline
                  "That command is not supported. Type help to see a list of \
                   supported commands, or instructions for the game \
                   instructions.";
                return ();
                run_loop mode b i
          with e -> (
            match e with
            | Exit ->
                print_endline "Exiting now.";
                exit 0
            | _ ->
                print_endline "An error occurred.";
                return ();
                run_loop mode b i)
        in
        ()
    end
  | Some player_num ->
      ANSITerminal.erase Above;
      ANSITerminal.set_cursor 1 1;
      Board.draw b;
      print_endline (player_name player_num ^ " won!");
      exit 0

(**[create_board ()] create a board based on user input regarding which game
   mode (Classic, Avalanche, or Capture) the user wants and how many marbles
   will be used *)
let create_board () =
  print_endline "\nBoard Setup:";
  let rec choose_mode () =
    print_endline
      "\n\
       Choose your game mode:\n\
      \ [1] Classic\n\
      \ [2] Avalanche\n\
      \ [3] Capture\n\
      \ [i] More Information.";
    let input = String.lowercase_ascii (read_line ()) in
    match input with
    | "1" -> "classic"
    | "2" -> "avalanche"
    | "3" -> "capture"
    | "i" ->
        print_endline
          "\n\
           Classic Mode:\n\
           You get an extra turn only if your last marble lands in your own \
           Mancala. You may only move marbles from your own pits.\n\n\
           Avalanche Mode:\n\
           You continue playing as long as your last marble lands in a \
           non-empty pit—this includes pits on your opponent's side. If your \
           last marble lands in a Mancala containing multiple marbles, you \
           must choose another pit from your own side and keep playing, \
           following the same avalanche rule.\n\n\
           Capture Mode:\n\
           If your last marble lands in your Mancala, you get an extra turn. \
           If it lands in an empty pit on your side, you capture all marbles \
           directly opposite that pit. The captured marbles, along with your \
           last marble, are added to your Mancala.\n\n";
        choose_mode ()
    | "exit" ->
        print_endline "Exiting now.";
        exit 0
    | _ ->
        print_endline
          "The provided input is not accepted. Please enter [1] for Classic, \
           [2] for Avalanche, and [i] for more information.";
        choose_mode ()
  in
  let rec choose_num () =
    print_endline
      "How many marbles would you like to play with? Choose [12], [24], or \
       [48]. ";
    let input = String.lowercase_ascii (read_line ()) in
    match input with
    | "12" -> 12
    | "24" -> 24
    | "48" -> 48
    | "exit" ->
        print_endline "Exiting now.";
        exit 0
    | _ ->
        print_endline "That is not an approved number of marbles.";
        choose_num ()
  in
  let mode = choose_mode () in
  Board.initialize_board (choose_num ()) mode

(**[run_welcome ()] welcomes the user to the game and provides the option to
   play, get help, read mancala instructions, or exit *)
let rec run_welcome () =
  print_endline
    "\n\
     Type [play] to start a game, [instructions] to learn how to play mancala, \
     or [help] to learn our commands! Type [exit] at any point to stop the \
     game";
  match String.lowercase_ascii (read_line ()) with
  | "play" ->
      let m = choose_game_difficulty () in
      let b = create_board () in
      run_loop m b 1;
      run_welcome ()
  | "help" ->
      run_help ();
      run_welcome ()
  | "instructions" ->
      run_instructions ();
      run_welcome ()
  | "exit" ->
      print_endline "Exiting now.";
      exit 0
  | _ ->
      print_endline "We did not recognize that command. Running welcome again.";
      run_welcome ()

(**[()] runs the driver *)

let () =
  ANSITerminal.print_string
    [ ANSITerminal.Bold; ANSITerminal.magenta ]
    "Welcome to (Professor) Mohan's Mancala Mania!\n";
  run_welcome ()
