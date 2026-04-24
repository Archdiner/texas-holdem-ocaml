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
    | "fold" -> Fold
    | "check" -> Check
    | "call" -> Call
    | "raise" ->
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

let rec commence_round (state : gamestate) (player_queue : player list) :
    gamestate =
  let active_players =
    List.filter (fun f -> f.state = InTheHand) state.players
  in
  match active_players with
  | [] -> failwith "no players"
  | [ a ] -> win_pot state a
  | _ -> (
      match player_queue with
      | [] -> state
      | h :: t ->
          let new_state = let_player_act h state in
          if new_state.current_bet > state.current_bet then
            let really_new_state = handle_raise new_state h in
            let new_player_queue =
              List.filter
                (fun f -> f.state = InTheHand)
                really_new_state.players
            in
            commence_round really_new_state new_player_queue
          else commence_round new_state t)
