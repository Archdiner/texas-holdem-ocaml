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
      { state with pot = state.pot + (3 * sb); players = s' :: b' :: t }

let let_player_act (player : player) (state : gamestate) : gamestate =
  print_endline "next to act!";
  let user_input = read_line () in
  let player_action =
    match user_input with
    | "Fold" -> Fold
    | "Check" -> Check
    | "Call" -> Call
    | "Raise" ->
        print_endline "How much?";
        let a = int_of_string (read_line ()) in
        Raise a
    | _ -> failwith "not a valid action"
  in

  match player_action with
  | Fold ->
      {
        state with
        players =
          List.map
            (fun f ->
              if f.name = player.name then { f with state = Folded } else f)
            state.players;
      }
  | Check -> state
  | Call ->
      {
        state with
        pot = state.pot + state.current_bet - player.money_in_pot;
        players =
          List.map
            (fun f ->
              if f.name = player.name then
                { f with money_in_pot = state.current_bet }
              else f)
            state.players;
      }
  | Raise a ->
      {
        state with
        current_bet = state.current_bet + a;
        pot = state.current_bet + a - player.money_in_pot;
        players =
          List.map
            (fun f ->
              if f.name = player.name then
                {
                  f with
                  chips =
                    player.chips - state.current_bet - a + player.money_in_pot;
                  money_in_pot = state.current_bet + a;
                }
              else f)
            state.players;
      }
(*raise current_bet by a, pot by current_bet + a - player money in pot, player
  money in pot set equal to current_bet + a, decrease player chips by
  (current_bet + a - player money in pot)*)

(*
how might we go through a round?
first to act goes. then we let player 2 act. 
p2 can raise fold call or check. 
round proceeds looping through all players until the list of 
remaining players all have same chips in pot
*)
(*
let do_round (state: gamestate) : gamestate= 
let active_players = List.filter (fun f -> f.state <> Folded) state.players in 
match active_players with
| [] -> failwith "not a proper hand"
| [a] -> Interface.win a; 
| h::t ->

*)

let rec commence_round (state : gamestate) (players : player list) : gamestate =
  match players with
  | [] -> state
  | h :: t -> if h.state = Folded then commence_round state t else failwith ""

(*let first_player (state: gamestate)= if state.action = Preflop then (List.nth
  state.players 3) else List.nth state.players 1 in *)

(*returns the current player to act (first element of the palyer list)*)
let player_to_act (state : gamestate) : player =
  match state.players with
  | [] -> failwith "no players"
  | [ a ] -> failwith "one player"
  | h :: t -> h

let rotate_position (state : gamestate) : gamestate =
  let new_player_list =
    match state.players with
    | [] -> failwith "no playesr"
    | [ a ] -> failwith "one player"
    | h :: t -> t @ [ h ]
  in
  { state with players = new_player_list }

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
