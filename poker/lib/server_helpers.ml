open Gamestates

let string_of_sockaddr = function
  | Unix.ADDR_UNIX s -> s
  | ADDR_INET (ip, port) ->
      Printf.sprintf "%s:%d" (Unix.string_of_inet_addr ip) port

let trim_join_prefix line =
  let line = String.trim line in
  let prefix = "JOIN " in
  let prefix_len = String.length prefix in
  if String.length line >= prefix_len && String.sub line 0 prefix_len = prefix
  then
    String.sub line prefix_len (String.length line - prefix_len) |> String.trim
  else line

let split_words s =
  s |> String.trim |> String.split_on_char ' ' |> List.filter (( <> ) "")

let first_ipv4_token line =
  match split_words line with
  | "inet" :: ip :: _ -> Some ip
  | _ -> None

let lobby_lines name player_count =
  [
    "----------------------------------------";
    "            Texas Hold'em Poker";
    "----------------------------------------";
    Printf.sprintf "Welcome, %s." name;
    Printf.sprintf "Waiting for %d total players to join." player_count;
    "";
    "Tip: full offline rulebook & tutorial menu:";
    "     dune exec bin/main.exe guide";
    "";
    "Basic rules:";
    "- Each player gets two private cards.";
    "- Five community cards are dealt: flop, turn, then river.";
    "- Best five-card hand wins the pot.";
    "- Actions: fold, check, call, raise [amount].";
    "- Shortcuts during play: f / k / c / r <chips>.";
    "- You can only check when there is no bet to call.";
    "----------------------------------------";
  ]

let ready_lines =
  [
    "----------------------------------------";
    "All players are connected.";
    "Type ready when you are ready to begin.";
    "----------------------------------------";
    "READY_PROMPT";
  ]

let rematch_ready_lines =
  [
    "----------------------------------------";
    "Previous match ended — stacks reset to starting chips.";
    "Stay connected: type ready when you want the next match.";
    "----------------------------------------";
    "READY_PROMPT";
  ]

let continue_lines =
  [
    "----------------------------------------";
    "Play another hand? Type yes or no.";
    "----------------------------------------";
    "CONTINUE_PROMPT";
  ]

let card_text card =
  Printf.sprintf "%s%s"
    (Interface.str_of_rank card.rank)
    (Interface.str_of_suit card.suit)

let cards_text cards =
  match cards with
  | [] -> "(none)"
  | _ -> cards |> List.map card_text |> String.concat " "

let starts_with prefix s =
  let prefix_len = String.length prefix in
  String.length s >= prefix_len && String.sub s 0 prefix_len = prefix

let drop_prefix prefix s =
  String.sub s (String.length prefix) (String.length s - String.length prefix)

let ends_with suffix s =
  let suffix_len = String.length suffix in
  let s_len = String.length s in
  s_len >= suffix_len && String.sub s (s_len - suffix_len) suffix_len = suffix

let parse_winner_name line =
  let prefix = "WINNER " in
  let suffix = " wins the hand!" in
  let lp = String.length prefix in
  let ls = String.length suffix in
  let len = String.length line in
  if len >= lp + ls && String.sub line 0 lp = prefix then
    let tail_start = len - ls in
    if tail_start >= lp && String.sub line tail_start ls = suffix then
      Some (String.sub line lp (tail_start - lp))
    else None
  else None

let parse_turn_seat line =
  let p = "TURN " in
  if starts_with p line then Some (drop_prefix p line) else None

let parse_action_broadcast line =
  let p = "ACTION " in
  if not (starts_with p line) then None
  else
    let rest = drop_prefix p line in
    match split_words rest with
    | actor :: action_parts -> Some (actor, String.concat " " action_parts)
    | [] -> None

let rank_of_text = function
  | "A" -> Some Ace
  | "2" -> Some Two
  | "3" -> Some Three
  | "4" -> Some Four
  | "5" -> Some Five
  | "6" -> Some Six
  | "7" -> Some Seven
  | "8" -> Some Eight
  | "9" -> Some Nine
  | "10" -> Some Ten
  | "J" -> Some Jack
  | "Q" -> Some Queen
  | "K" -> Some King
  | _ -> None

let suit_of_text = function
  | "♥" -> Some Heart
  | "♠" -> Some Spade
  | "♦" -> Some Diamond
  | "♣" -> Some Club
  | _ -> None

let parse_card_token token =
  let suits = [ "♥"; "♠"; "♦"; "♣" ] in
  let parse_with_suit suit_text =
    if ends_with suit_text token then
      let suit_len = String.length suit_text in
      let rank_text = String.sub token 0 (String.length token - suit_len) in
      match (rank_of_text rank_text, suit_of_text suit_text) with
      | Some rank, Some suit -> Some { rank; suit }
      | _ -> None
    else None
  in
  List.find_map parse_with_suit suits

let parse_cards_text text =
  if String.trim text = "(none)" then Some []
  else
    let rec parse_all acc = function
      | [] -> Some (List.rev acc)
      | token :: rest -> (
          match parse_card_token token with
          | None -> None
          | Some card -> parse_all (card :: acc) rest)
    in
    parse_all [] (split_words text)

let cards_art cards =
  let lines_per_card = List.map Interface.card_lines cards in
  match lines_per_card with
  | [] -> "(none)"
  | first :: _ ->
      let height = List.length first in
      List.init height (fun i ->
          lines_per_card
          |> List.map (fun lines -> List.nth lines i)
          |> String.concat "  ")
      |> String.concat "\n"

let player_public_text (player : player) =
  Printf.sprintf "%s's chips:%d in pot:%d %s" player.name player.chips
    player.money_in_pot
    (Interface.str_of_player_state player.state)

let state_lines state =
  [
    "----------------------------------------";
    "Table";
    "----------------------------------------";
    Printf.sprintf "Street: %s" (Interface.str_of_action state.action);
    Printf.sprintf "Pot: %d" state.pot;
    Printf.sprintf "Current bet: %d" state.current_bet;
    "Players:";
  ]
  @ List.map player_public_text state.players
  @ [ "----------------------------------------" ]

let private_hand_line (player : player) =
  let c1, c2 = player.hole_cards in
  Printf.sprintf "Your hand: %s %s" (card_text c1) (card_text c2)

let find_player (state : gamestate) name =
  List.find_opt (fun (p : player) -> p.name = name) state.players

let active_player_names (state : gamestate) =
  state.players
  |> List.filter (fun (p : player) ->
      p.state = InTheHand && Gamerunning.can_act p)
  |> List.map (fun (p : player) -> p.name)

let players_needed_to_call (state : gamestate) =
  state.players
  |> List.filter (fun (p : player) ->
      p.state = InTheHand && Gamerunning.can_act p
      && p.money_in_pot < state.current_bet)
  |> List.map (fun (p : player) -> p.name)

let award_pot_to state (winner : player) =
  let players =
    List.map
      (fun (p : player) ->
        if p.name = winner.name then
          {
            p with
            chips = p.chips + state.pot;
            state = InTheHand;
            money_in_pot = 0;
          }
        else { p with money_in_pot = 0 })
      state.players
  in
  { state with players; pot = 0; current_bet = 0 }

let hand_score state (player : player) =
  let c1, c2 = player.hole_cards in
  Handevaluator.evaluator (c1 :: c2 :: state.public_cards)

let pick_showdown_winner state =
  match Players.active_players state with
  | [] ->
      invalid_arg
        "showdown reached with zero active players (should have ended earlier)"
  | [ only ] -> only
  | first :: rest ->
      List.fold_left
        (fun best next ->
          if
            Handevaluator.compare_hands (hand_score state next)
              (hand_score state best)
            > 0
          then next
          else best)
        first rest

let deal_or_fail draw_fn deck =
  match draw_fn deck with
  | Some value -> value
  | None ->
      invalid_arg
        "deck ran out while dealing community cards (unexpected for a standard \
         Hold'em hand)"

let turn_step deck =
  match Cardgenerator.dealTurn deck with
  | None -> None
  | Some (card, deck') -> Some ([ card ], deck')

let river_step deck =
  match Cardgenerator.dealRiver deck with
  | None -> None
  | Some (card, deck') -> Some ([ card ], deck')

let reset_player_for_hand player =
  { player with state = InTheHand; money_in_pot = 0 }

let rotate_players = function
  | [] -> []
  | first :: rest -> rest @ [ first ]
