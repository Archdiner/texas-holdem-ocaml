open OUnit2
open Poker
open Gamestates

let make_card rank suit = { rank; suit }

let card_to_tuple (c : card) = (c.rank, c.suit)

(** [compareCards c1 c2] compares two cards for structural equality. *)
let compareCards c1 c2 = c1 = c2

(** [compareCardLists l1 l2] compares two card lists for equality. *)
let compareCardLists l1 l2 = l1 = l2

(** [printerCard c] prints a card for OUnit error messages. *)
let printerCard (c : card) =
  let rank =
    match c.rank with
    | Ace -> "A"
    | King -> "K"
    | Queen -> "Q"
    | Jack -> "J"
    | Ten -> "T"
    | Nine -> "9"
    | Eight -> "8"
    | Seven -> "7"
    | Six -> "6"
    | Five -> "5"
    | Four -> "4"
    | Three -> "3"
    | Two -> "2"
  in
  let suit =
    match c.suit with
    | Heart -> "H"
    | Spade -> "S"
    | Diamond -> "D"
    | Club -> "C"
  in
  "(" ^ rank ^ suit ^ ")"

(** [printerCardList cards] prints card lists for OUnit messages. *)
let printerCardList cards =
  "[" ^ String.concat "; " (List.map printerCard cards) ^ "]"

let string_of_hand = function
  | Handevaluator.Straight r ->
      "Straight(" ^ printerCard { rank = r; suit = Spade } ^ ")"
  | Handevaluator.Flush _ -> "Flush"
  | Handevaluator.StraightFlush r ->
      "StraightFlush(" ^ printerCard { rank = r; suit = Spade } ^ ")"
  | Handevaluator.FourOfAKind _ -> "FourOfAKind"
  | Handevaluator.FullHouse _ -> "FullHouse"
  | Handevaluator.ThreeOfAKind _ -> "ThreeOfAKind"
  | Handevaluator.Pair _ -> "Pair"
  | Handevaluator.TwoPair _ -> "TwoPair"
  | Handevaluator.HighCard _ -> "HighCard"

let unique_cards cards =
  cards |> List.map card_to_tuple |> List.sort_uniq compare |> List.length

let take n lst =
  let rec aux k acc = function
    | [] -> List.rev acc
    | _ when k = 0 -> List.rev acc
    | h :: t -> aux (k - 1) (h :: acc) t
  in
  aux n [] lst

let remove_prefix_cards prefix cards =
  List.filter (fun c -> not (List.mem (card_to_tuple c) prefix)) cards

let rigged_seeded_deck seed =
  let scripted =
    [
      make_card Ace Heart;
      make_card Ace Spade;
      make_card King Heart;
      make_card Queen Spade;
      make_card Two Club;
      make_card Queen Heart;
      make_card Jack Heart;
      make_card Ten Heart;
      make_card Three Diamond;
      make_card Four Club;
      make_card Four Diamond;
      make_card Six Club;
    ]
  in
  let base = Cardgenerator.createDeck () |> Cardgenerator.shuffle ~seed in
  scripted @ List.filter (fun c -> not (List.mem c scripted)) base

(** [printerHand h] prints evaluator hands for OUnit error messages. *)
let printerHand = string_of_hand

let test_create_deck_integrity _ =
  let deck = Cardgenerator.createDeck () in
  assert_equal 52 (List.length deck) ~printer:string_of_int;
  assert_equal 52 (unique_cards deck) ~printer:string_of_int

let test_shuffle_seed_is_deterministic _ =
  let d1 = Cardgenerator.createDeck () |> Cardgenerator.shuffle ~seed:3110 in
  let d2 = Cardgenerator.createDeck () |> Cardgenerator.shuffle ~seed:3110 in
  let d3 = Cardgenerator.createDeck () |> Cardgenerator.shuffle ~seed:3111 in
  assert_equal d1 d2 ~cmp:compareCardLists ~printer:printerCardList;
  assert_bool "different seeds should usually produce different orders" (d1 <> d3);
  assert_equal 52 (unique_cards d1) ~printer:string_of_int

let test_deal_hole_cards_round_robin_from_seeded_deck _ =
  let deck = Cardgenerator.createDeck () |> Cardgenerator.shuffle ~seed:2026 in
  let top4 = take 4 deck in
  let pairs, rest = Cardgenerator.dealHoleCards 2 deck |> Option.get in
  let dealt = List.map (fun (a, b) -> [ a; b ]) pairs |> List.flatten in
  let expected =
    [ List.nth top4 0; List.nth top4 2; List.nth top4 1; List.nth top4 3 ]
  in
  assert_equal expected dealt ~cmp:compareCardLists ~printer:printerCardList;
  assert_equal 48 (List.length rest) ~printer:string_of_int

let test_seeded_deal_flow_and_showdown_evaluation _ =
  let deck = rigged_seeded_deck 7 in
  let pairs, after_holes = Cardgenerator.dealHoleCards 2 deck |> Option.get in
  let flop, after_flop = Cardgenerator.dealFlop after_holes |> Option.get in
  let turn, after_turn = Cardgenerator.dealTurn after_flop |> Option.get in
  let river, rest = Cardgenerator.dealRiver after_turn |> Option.get in
  let p1c1, p1c2 = List.nth pairs 0 in
  let p2c1, p2c2 = List.nth pairs 1 in
  let board = flop @ [ turn; river ] in
  let all_used = [ p1c1; p1c2; p2c1; p2c2 ] @ board in
  assert_equal 9 (List.length all_used) ~printer:string_of_int;
  assert_equal 9 (unique_cards all_used) ~printer:string_of_int;
  assert_equal 40 (List.length rest) ~printer:string_of_int;

  let p1_hand = Handevaluator.evaluator (p1c1 :: p1c2 :: board) in
  let p2_hand = Handevaluator.evaluator (p2c1 :: p2c2 :: board) in
  assert_equal ~cmp:( = ) ~printer:printerHand
    (Handevaluator.StraightFlush Ace) p1_hand;
  assert_equal ~cmp:( = ) ~printer:printerHand
    (Handevaluator.Pair (Queen, Ace, Jack, Ten))
    p2_hand;
  assert_bool "player 1 should beat player 2"
    (Handevaluator.compare_hands p1_hand p2_hand > 0)

let suite =
  "poker_core_seeded_tests"
  >::: [
         "create_deck_integrity" >:: test_create_deck_integrity;
         "shuffle_seed_is_deterministic" >:: test_shuffle_seed_is_deterministic;
         "deal_hole_cards_round_robin_from_seeded_deck"
         >:: test_deal_hole_cards_round_robin_from_seeded_deck;
         "seeded_deal_flow_and_showdown_evaluation"
         >:: test_seeded_deal_flow_and_showdown_evaluation;
       ]

let () = run_test_tt_main suite
