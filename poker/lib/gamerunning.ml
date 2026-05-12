open Gamestates

let can_act (player : player) : bool =
  player.state = InTheHand && player.chips > 0

let amount_to_call (player : player) (state : gamestate) : int =
  max 0 (state.current_bet - player.money_in_pot)

let is_legal_action (player : player) (state : gamestate) = function
  | Fold -> true
  | Check -> amount_to_call player state = 0
  | Call ->
      let to_call = amount_to_call player state in
      to_call > 0
  | Raise amount ->
      let to_call = amount_to_call player state in
      amount > 0 && to_call + amount <= player.chips

let update_player player_name update players =
  List.map
    (fun player -> if player.name = player_name then update player else player)
    players

let apply_player_action (player : player) (player_action : player_action)
    (state : gamestate) : (gamestate, string) result =
  if not (can_act player) then Error "player cannot act"
  else if not (is_legal_action player state player_action) then
    Error "illegal action for current bet"
  else
    match player_action with
    | Fold ->
        Ok
          {
            state with
            players =
              update_player player.name
                (fun player -> { player with state = Folded })
                state.players;
          }
    | Check -> Ok state
    | Call ->
        let to_call = amount_to_call player state in
        let contribution = min to_call player.chips in
        Ok
          {
            state with
            pot = state.pot + contribution;
            players =
              update_player player.name
                (fun p ->
                  {
                    p with
                    chips = p.chips - contribution;
                    money_in_pot = p.money_in_pot + contribution;
                  })
                state.players;
          }
    | Raise amount ->
        let new_bet = state.current_bet + amount in
        let contribution = new_bet - player.money_in_pot in
        Ok
          {
            state with
            current_bet = new_bet;
            pot = state.pot + contribution;
            players =
              update_player player.name
                (fun player ->
                  {
                    player with
                    chips = player.chips - contribution;
                    money_in_pot = new_bet;
                  })
                state.players;
          }

let round_done (state : gamestate) : bool =
  state.players
  |> List.filter (fun player -> player.state = InTheHand)
  |> List.filter can_act
  |> function
  | [] -> true
  | players ->
      List.for_all
        (fun player ->
          player.money_in_pot = state.current_bet || player.chips = 0)
        players

let go_to_next_street (state : gamestate) (action : action) : gamestate =
  {
    state with
    action;
    current_bet = 0;
    players =
      List.map (fun player -> { player with money_in_pot = 0 }) state.players;
  }

let action_order (state : gamestate) =
  let players = state.players in
  let n = List.length players in
  let start_offset =
    match state.action with
    | Preflop -> if n = 2 then 0 else 3
    | _ -> 1
  in
  let start = (state.dealer_index + start_offset) mod n in
  let arr = Array.of_list players in
  let rotated =
    Array.to_list
      (Array.append (Array.sub arr start (n - start)) (Array.sub arr 0 start))
  in
  rotated
  |> List.filter (fun p -> p.state = InTheHand && can_act p)
  |> List.map (fun p -> p.name)
