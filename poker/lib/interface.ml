(*need to come up with some sort of interface for playability in demo*)
(*need functions that we can just call on from other files like display flop display turn 
display hold cards something that tells a player what actions they can do with display messages etc.*)

open Gamestates

let str_of_suit = function
  | Heart -> "♥"
  | Spade -> "♠"
  | Diamond -> "♦"
  | Club -> "♣"

let str_of_rank = function
  | Ace -> "A"
  | Two -> "2"
  | Three -> "3"
  | Four -> "4"
  | Five -> "5"
  | Six -> "6"
  | Seven -> "7"
  | Eight -> "8"
  | Nine -> "9"
  | Ten -> "10"
  | Jack -> "J"
  | Queen -> "Q"
  | King -> "K"

let paint_suit (card : card) (text : string) : string =
  let start =
    match card.suit with
    | Heart | Diamond -> "\027[31;1m"
    | Spade | Club -> "\027[30;1m"
  in
  start ^ text ^ "\027[0m"

let card_lines (card : card) : string list =
  let r = str_of_rank card.rank in
  let s = str_of_suit card.suit in
  let p = paint_suit card in
  [
    "+-------+";
    Printf.sprintf "|%s|" (p (Printf.sprintf " %-2s    " r));
    "|       |";
    Printf.sprintf "|%s|" (p (Printf.sprintf "   %s   " s));
    "|       |";
    Printf.sprintf "|%s|" (p (Printf.sprintf "    %2s " r));
    "+-------+";
  ]

let str_of_card (card : card) : string = String.concat "\n" (card_lines card)

let display_cards (cards : card list) : unit =
  let lines_per_card = List.map card_lines cards in
  match lines_per_card with
  | [] -> print_endline "(none)"
  | first :: _ ->
      let height = List.length first in
      for i = 0 to height - 1 do
        lines_per_card
        |> List.map (fun lines -> List.nth lines i)
        |> String.concat "  " |> print_endline
      done

(*shows one drawn card with a small label so you can see deal flow*)
let draw_card (label : string) (card : card) : unit =
  Printf.printf "\n%s\n" label;
  display_cards [ card ]

(*shows a labeled group of cards like a flop reveal*)
let draw_cards (label : string) (cards : card list) : unit =
  Printf.printf "\n%s\n" label;
  display_cards cards

(*hold'em reveal helpers for game flow*)
let draw_flop (cards : card list) : unit = draw_cards "flop:" cards
let draw_turn (card : card) : unit = draw_card "turn:" card
let draw_river (card : card) : unit = draw_card "river:" card

let str_of_action = function
  | Preflop -> "Preflop"
  | Flop -> "Flop"
  | Turn -> "Turn"
  | River -> "River"

let str_of_player_state = function
  | Folded -> "Folded"
  | InTheHand -> "In hand"

let str_of_player_action = function
  | Fold -> "fold"
  | Check -> "check"
  | Call -> "call"
  | Raise n -> "raise " ^ string_of_int n

let display_hole_cards (player : player) : unit =
  let c1, c2 = player.hole_cards in
  print_endline "Your hand:";
  display_cards [ c1; c2 ]

let display_public_cards (state : gamestate) : unit =
  print_endline "Public cards:";
  match state.public_cards with
  | [] -> print_endline "(none)"
  | cards -> display_cards cards

let display_players (players : player list) : unit =
  print_endline "\nPlayers:";
  List.iter
    (fun p ->
      Printf.printf "- %s | chips: %d | in pot: %d | %s\n" p.name p.chips
        p.money_in_pot
        (str_of_player_state p.state))
    players

let display_game_state (state : gamestate) : unit =
  print_endline "\n==============================";
  print_endline "        Texas Hold'em";
  print_endline "==============================";
  Printf.printf "Street: %s\n" (str_of_action state.action);
  Printf.printf "Pot: %d\n" state.pot;
  Printf.printf "Current bet: %d\n" state.current_bet;
  display_public_cards state;
  display_players state.players;
  print_endline "==============================\n"

let parse_action (input : string) : player_action option =
  let words =
    input |> String.lowercase_ascii |> String.trim |> String.split_on_char ' '
    |> List.filter (fun s -> s <> "")
  in
  match words with
  | [ "fold" ] | [ "f" ] -> Some Fold
  | [ "check" ] | [ "k" ] | [ "ch" ] -> Some Check
  | [ "call" ] | [ "c" ] -> Some Call
  | [ "raise"; amount ] | [ "r"; amount ] -> (
      match int_of_string_opt amount with
      | Some n when n > 0 -> Some (Raise n)
      | _ -> None)
  | _ -> None

let rec prompt_action () : player_action =
  print_endline "Available actions: fold, check, call, raise [amount]";
  print_string "> ";
  match parse_action (read_line ()) with
  | Some action -> action
  | None ->
      print_endline
        "Invalid action. Try: fold (f), check (k), call (c), raise 50 (r 50)";
      prompt_action ()

let display_turn (state : gamestate) (player : player) : unit =
  display_game_state state;
  Printf.printf "It is %s's turn.\n" player.name;
  display_hole_cards player

let win (player : player) : unit =
  Printf.printf "\n%s wins the hand!\n" player.name
