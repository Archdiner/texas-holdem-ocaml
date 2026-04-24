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
                {
                  f with
                  money_in_pot = state.current_bet;
                  chips = player.chips + player.money_in_pot - state.current_bet;
                }
              else f)
            state.players;
      }
  | Raise a ->
      {
        state with
        current_bet = state.current_bet + a;
        pot = state.pot + state.current_bet + a - player.money_in_pot;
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

(*round is done if all players are folded or if all players' bets match the
  current bet*)
let round_done (state : gamestate) : bool =
  let non_folded_players =
    List.filter (fun f -> f.state = InTheHand) state.players
  in
  match non_folded_players with
  | [] -> true
  | _ ->
      List.for_all
        (fun f -> f.money_in_pot = state.current_bet)
        non_folded_players

let handle_raise (state : gamestate) (raiser : player) : gamestate =
  let rec rotate_to_raiser = function
    | [] -> []
    | h :: t ->
        if raiser.name = h.name then t @ [ h ] else rotate_to_raiser (t @ [ h ])
  in
  { state with players = rotate_to_raiser state.players }

let go_to_next_street (state : gamestate) (action : action) : gamestate =
  {
    state with
    action;
    current_bet = 0;
    players = List.map (fun f -> { f with money_in_pot = 0 }) state.players;
  }

let win_pot (state : gamestate) (player : player) : gamestate =
  {
    state with
    players =
      List.map
        (fun f ->
          if f.name = player.name then
            {
              f with
              chips = f.chips + state.pot;
              hole_cards =
                ({ suit = Spade; rank = Ace }, { suit = Spade; rank = Ace });
              state = InTheHand;
              money_in_pot = 0;
            }
          else
            {
              f with
              hole_cards =
                ({ suit = Spade; rank = Ace }, { suit = Spade; rank = Ace });
              state = InTheHand;
              money_in_pot = 0;
            })
        state.players;
    action = Preflop;
    pot = 0;
    current_bet = 0;
    public_cards = [];
  }

(* let do_round (state: gamestate) : gamestate= let active_players = List.filter
   (fun f -> f.state <> Folded) state.players in match active_players with | []
   -> failwith "not a proper hand" | [a] -> Interface.win a; | h::t -> *)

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
(* type gamestate = { players : player list; chips_in_pot : int; action :
   action; public_cards : card list; } *)
