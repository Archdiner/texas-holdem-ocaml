open Poker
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

let rec ask prompt parse validate =
  print_string prompt;
  let input = read_line () |> String.trim in
  match parse input with
  | Some value when validate value -> value
  | _ ->
      print_endline "invalid input";
      ask prompt parse validate

let rec collect_players idx total chips acc =
  if idx > total then List.rev acc
  else
    let prompt = Printf.sprintf "player %d name: " idx in
    let name = ask prompt (fun s -> Some s) (fun s -> s <> "") in
    collect_players (idx + 1) total chips (make_player name chips :: acc)

let set_hole_cards (players : player list) (pairs : (card * card) list) : player list =
  List.map2 (fun p pair -> { p with hole_cards = pair }) players pairs

let post_blinds (state : gamestate) : gamestate =
  match state.players with
  | [] -> failwith "no players"
  | [ _ ] -> failwith "one player"
  | sb_player :: bb_player :: rest ->
      let sb_amount = state.small_blind in
      let bb_amount = state.small_blind * 2 in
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

let active_players (state : gamestate) : player list =
  List.filter (fun p -> p.state = InTheHand) state.players

let run_betting_round (state : gamestate) : gamestate =
  print_endline "";
  print_endline "betting round";
  Interface.display_game_state state;
  Gamerunning.commence_round state (active_players state)

let deal_and_show draw_fn show_fn state deck =
  match draw_fn deck with
  | None -> failwith "error"
  | Some (cards, deck') ->
      show_fn cards;
      ({ state with public_cards = state.public_cards @ cards }, deck')

(* TODO: Implement proper tie breaker logic *)
let pick_showdown_winner (state : gamestate) : player =
  let contenders = active_players state in
  match contenders with
  | [] -> failwith "no active players at showdown"
  | first :: rest ->
      let hand_score player =
        let c1, c2 = player.hole_cards in
        let best_hand = Handevaluator.evaluator (c1 :: c2 :: state.public_cards) in
        Handevaluator.rank_hand best_hand
      in
      List.fold_left
        (fun best next ->
          if hand_score next > hand_score best then next else best)
        first rest

let award_pot (state : gamestate) (winner : player) : gamestate =
  let players' =
    List.map
      (fun p ->
        if p.name = winner.name then { p with chips = p.chips + state.pot } else p)
      state.players
  in
  { state with players = players'; pot = 0 }

let print_stacks (state : gamestate) : unit =
  print_endline "";
  print_endline "final stacks";
  List.iter
    (fun p -> Printf.printf "%s: %d\n" p.name p.chips)
    state.players

let flop_step deck = Cardgenerator.dealFlop deck

let turn_step deck =
  match Cardgenerator.dealTurn deck with
  | None -> None
  | Some (card, deck') -> Some ([ card ], deck')

let river_step deck =
  match Cardgenerator.dealRiver deck with
  | None -> None
  | Some (card, deck') -> Some ([ card ], deck')

let show_turn cards =
  match cards with
  | [ card ] -> Interface.draw_turn card
  | _ -> failwith "error"

let show_river cards =
  match cards with
  | [ card ] -> Interface.draw_river card
  | _ -> failwith "error"

let run_hand () : unit =
  print_endline "welcome to poker cli demo";
  let player_count =
    ask "number of players 2 to 6: " int_of_string_opt (fun n -> n >= 2 && n <= 6)
  in
  let chips = ask "starting chips: " int_of_string_opt (fun n -> n > 0) in
  let sb = ask "small blind: " int_of_string_opt (fun n -> n > 0) in
  let players = collect_players 1 player_count chips [] in
  let deck = Cardgenerator.createDeck () |> Cardgenerator.shuffle in
  let holes = Cardgenerator.dealHoleCards player_count deck |> Option.get in
  let holes, deck = holes in
  let state =
    {
      players = set_hole_cards players holes;
      pot = 0;
      action = Preflop;
      public_cards = [];
      small_blind = sb;
      current_bet = 0;
    }
  in
  let state = state |> post_blinds |> run_betting_round in
  let streets =
    [ (Flop, flop_step, Interface.draw_flop); (Turn, turn_step, show_turn); (River, river_step, show_river) ]
  in
  let state, _ =
    List.fold_left
      (fun (state, deck) (street, deal, show) ->
        if state.pot = 0 || List.length (active_players state) <= 1 then (state, deck)
        else
          let state = Gamerunning.go_to_next_street state street in
          let state, deck = deal_and_show deal show state deck in
          let state = run_betting_round state in
          (state, deck))
      (state, deck) streets
  in
  if state.pot = 0 then print_stacks state
  else
    let aps = active_players state in
    match aps with
    | [] -> failwith "no one left in the hand to award the pot"
    | [ winner ] ->
        Interface.win winner;
        state |> fun s -> award_pot s winner |> print_stacks
    | _ when List.length state.public_cards <> 5 -> (
        let n = List.length state.public_cards in
        failwith
          (Printf.sprintf
             "poker: showdown needs 5 community cards, got %d" n)
      )
    | _ ->
        let winner = pick_showdown_winner state in
        Interface.win winner;
        state |> fun s -> award_pot s winner |> print_stacks

let () = run_hand ()
