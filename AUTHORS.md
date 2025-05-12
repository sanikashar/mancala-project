Collaborators:

- Anika Chandra(asc344)
- Sanika Sharma(ss4298)
- Lauren Pothuru(lsp75)

Citations:

For learning how to color using escape codes for printing marbles, I did a google search.
https://ocaml.org/p/ocolor/1.3.1

(**[test_batch_random_color_distribution] random_color covers all four colors
   eventually **)
let test_batch_random_color_distribution _ =
  let counts = Hashtbl.create 4 in
  for _ = 1 to 1000 do
    let c = Board.random_color () in
    Hashtbl.replace counts c
      (1 + try Hashtbl.find counts c with Not_found -> 0)
  done;
  List.iter
    (fun col ->
      assert_bool (Printf.sprintf "saw %s" col) (Hashtbl.mem counts col))
    [ "red"; "blue"; "green"; "yellow" ]
