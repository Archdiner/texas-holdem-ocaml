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
      let s' = { s with chips = s.chips - sb; money_in_pot = s.money_in_pot + sb } in
      let b' =
        { b with chips = b.chips - (2 * sb); money_in_pot = s'.money_in_pot + (2 * sb) }
      in
      { state with pot = state.pot + (3 * sb); players = s' :: b' :: t }

let can_act (player : player) : bool = player.state = InTheHand && player.chips > 0

let let_player_act (player : player) (state : gamestate) : gamestate =
  if not (can_act player) then state
  else
    let to_call = max 0 (state.current_bet - player.money_in_pot) in
    let is_legal_action = function
      | Fold -> true
      | Check -> to_call = 0
      | Call -> to_call > 0 && player.chips >= to_call
      | Raise a -> a > 0 && to_call + a <= player.chips
    in
    let rec ask_legal_action () =
      Interface.display_turn state player;
      let action = Interface.prompt_action () in
      if is_legal_action action then action
      else (
        print_endline "illegal action for current bet try again";
        ask_legal_action ())
    in
    let player_action = ask_legal_action () in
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
  let players_who_can_act = List.filter can_act non_folded_players in
  match players_who_can_act with
  | [] -> true
  | _ ->
      List.for_all
        (fun f -> f.money_in_pot = state.current_bet)
        players_who_can_act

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
  Interface.win player;
  {
    state with
    players =
      List.map
        (fun f ->
          if f.name = player.name then
            {
              f with
              chips = f.chips + state.pot;
              state = InTheHand;
              money_in_pot = 0;
            }
          else
            { f with money_in_pot = 0 })
        state.players;
    action = Preflop;
    pot = 0;
    current_bet = 0;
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
      | [] -> (
          if List.length active_players <= 1 then state
          else if round_done state then
            state
          else
            let need_to_act =
              List.filter
                (fun p ->
                  p.state = InTheHand && can_act p
                  && p.money_in_pot < state.current_bet)
                state.players
            in
            match need_to_act with
            | [] -> state
            | _ -> commence_round state need_to_act
          )
      | h :: t -> (
          if h.state = Folded then commence_round state t
          else if not (can_act h) then commence_round state t
          else
            let new_state = let_player_act h state in

            let remaining_active_players =
              List.filter (fun f -> f.state = InTheHand) new_state.players
            in
            match remaining_active_players with
            | [] -> failwith "no players"
            | [ winner ] -> win_pot new_state winner
            | _ ->
                if new_state.current_bet > state.current_bet then
                  let really_new_state = handle_raise new_state h in
                  let new_player_queue =
                    List.filter
                      (fun f ->
                        can_act f
                        && f.state = InTheHand
                        && f.name <> h.name)
                      really_new_state.players
                  in
                  commence_round really_new_state new_player_queue
                else commence_round new_state t)
      )
