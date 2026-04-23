open Gamestates

(*put blinds, deal cards, start round*)

(*starts with *)

(*players must be a list already*)

(*collection of functions that all modify gamestate*)

let put_blinds (state : gamestate) : gamestate =
  let sb = state.small_blind in
  match state.players with
  | [] -> failwith "no players"
  | [ a ] -> failwith "one player"
  | s :: b :: t ->
      let s' = { s with chips = s.chips - sb } in
      let b' = { b with chips = b.chips - (2 * sb) } in
      {
        state with
        chips_in_pot = state.chips_in_pot + (3 * sb);
        players = s' :: b' :: t;
      }

let int_to_rank (a : int) : rank =
  match a with
  | 1 -> Ace
  | 2 -> Two
  | 3 -> Three
  | 4 -> Four
  | 5 -> Five
  | 6 -> Six
  | 7 -> Seven
  | 8 -> Eight
  | 9 -> Nine
  | 10 -> Ten
  | 11 -> Jack
  | 12 -> Queen
  | 13 -> King
  | _ -> failwith "not a valid int"

let int_to_suit (b : int) : suit =
  match b with
  | 1 -> Spade
  | 2 -> Club
  | 3 -> Heart
  | 4 -> Diamond
  | _ -> failwith "not a valid int"

let rec generate_card (state : gamestate) : gamestate * card =
  let rank = int_to_rank (Random.int 13 + 1) in
  let suit = int_to_suit (Random.int 4 + 1) in
  let card = { rank; suit } in
  if List.mem card state.cards_used then generate_card state
  else ({ state with cards_used = card :: state.cards_used }, card)

(* type gamestate = { players : player list; chips_in_pot : int; action :
   action; public_cards : card list; } *)
