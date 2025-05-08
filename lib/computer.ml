open Marble
open Board

type player =
  | Player1
  | Player2

type difficulty =
  | Easy
  | Medium
  | Hard

let available_moves board player =
  let pits =
    match player with
    | Player1 -> [ 1; 2; 3; 4; 5; 6 ]
    | Player2 -> [ 8; 9; 10; 11; 12; 13 ]
  in
  List.filter (fun i -> marbles_at_pos i board > 0) pits

let rec select_move board player diff =
  let moves = available_moves board player in
  if moves = [] then invalid_arg "No legal moves left."
  else
    let pick_random () = List.nth moves (Random.int (List.length moves)) in
    match diff with
    | Easy -> pick_random ()
    | Medium -> (
        let index =
          match player with
          | Player1 -> 0
          | Player2 -> 7
        in
        let extra_turns =
          List.filter
            (fun pos ->
              let k = marbles_at_pos pos board in
              (pos + k) mod 14 = index)
            moves
        in
        match extra_turns with
        | x :: _ -> x
        | [] -> pick_random ())
    | Hard ->
        let calc_capture pos =
          let k = marbles_at_pos pos board in
          let landing = (pos + k) mod 14 in
          let own_side =
            match player with
            | Player1 -> landing >= 1 && landing <= 6
            | Player2 -> landing >= 8 && landing <= 13
          in
          if own_side && marbles_at_pos landing board = 0 then
            let opposite = (14 - landing) mod 14 in
            marbles_at_pos opposite board + 1
          else 0
        in
        let moves_with_caps =
          List.map (fun pos -> (pos, calc_capture pos)) moves
        in
        let best_pos, best_cap =
          List.fold_left
            (fun (p_best, c_best) (p, c) ->
              if c > c_best then (p, c) else (p_best, c_best))
            (List.hd moves_with_caps) moves_with_caps
        in
        if best_cap > 0 then best_pos else select_move board player Medium
