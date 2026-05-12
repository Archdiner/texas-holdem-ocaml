open Gamestates

let default_card = { rank = Ace; suit = Spade }

let make_player name chips =
  {
    name;
    chips;
    hole_cards = (default_card, default_card);
    state = InTheHand;
    money_in_pot = 0;
  }

let set_hole_cards (players : player list) (pairs : (card * card) list) :
    player list =
  List.map2 (fun p pair -> { p with hole_cards = pair }) players pairs

let active_players (state : gamestate) : player list =
  List.filter (fun p -> p.state = InTheHand) state.players

let post_blinds (state : gamestate) : gamestate =
  match state.players with
  | [] -> failwith "no players"
  | [ _ ] -> failwith "one player"
  | sb_player :: bb_player :: rest ->
      let sb_amount = min state.small_blind sb_player.chips in
      let bb_amount = min (state.small_blind * 2) bb_player.chips in
      let sb_player' =
        {
          sb_player with
          chips = sb_player.chips - sb_amount;
          money_in_pot = sb_amount;
        }
      in
      let bb_player' =
        {
          bb_player with
          chips = bb_player.chips - bb_amount;
          money_in_pot = bb_amount;
        }
      in
      {
        state with
        players = sb_player' :: bb_player' :: rest;
        pot = sb_amount + bb_amount;
        current_bet = bb_amount;
      }
