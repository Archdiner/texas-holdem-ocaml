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

(** [printer_result_state r] renders betting-engine results for failures. *)
let printer_result_state =
  let printer_state (s : gamestate) =
    Printf.sprintf "pot=%d bet=%d street=%s players=%d" s.pot s.current_bet
      (match s.action with
      | Preflop -> "preflop"
      | Flop -> "flop"
      | Turn -> "turn"
      | River -> "river")
      (List.length s.players)
  in
  function
  | Ok s -> "Ok(" ^ printer_state s ^ ")"
  | Error msg -> "Error(" ^ msg ^ ")"

let alice_bob_fixture ~alice_chips ~bob_chips ~pot ~current_bet ~alice_pot
    ~bob_pot =
  let hole = (make_card Two Heart, make_card Three Heart) in
  let alice =
    {
      name = "alice";
      chips = alice_chips;
      hole_cards = hole;
      state = InTheHand;
      money_in_pot = alice_pot;
    }
  in
  let bob =
    {
      name = "bob";
      chips = bob_chips;
      hole_cards = hole;
      state = InTheHand;
      money_in_pot = bob_pot;
    }
  in
  {
    players = [ alice; bob ];
    pot;
    action = Preflop;
    public_cards = [];
    small_blind = 10;
    current_bet;
  }

let test_apply_player_action_illegal_check_when_facing_bet _ =
  let state =
    alice_bob_fixture ~alice_chips:100 ~bob_chips:100 ~pot:30 ~current_bet:20
      ~alice_pot:10 ~bob_pot:20
  in
  let alice = List.hd state.players in
  let got = Gamerunning.apply_player_action alice Check state in
  assert_equal (Error "illegal action for current bet") got
    ~printer:printer_result_state

let test_apply_player_action_call_updates_pot_and_stacks _ =
  let state =
    alice_bob_fixture ~alice_chips:100 ~bob_chips:100 ~pot:30 ~current_bet:20
      ~alice_pot:10 ~bob_pot:20
  in
  let alice = List.hd state.players in
  match Gamerunning.apply_player_action alice Call state with
  | Error msg -> assert_failure ("expected Ok, got Error: " ^ msg)
  | Ok state' ->
      assert_equal 40 state'.pot ~printer:string_of_int;
      assert_equal 20 state'.current_bet ~printer:string_of_int;
      let alice' = List.hd state'.players in
      assert_equal 90 alice'.chips ~printer:string_of_int;
      assert_equal 20 alice'.money_in_pot ~printer:string_of_int

let test_apply_player_action_raise_increases_current_bet _ =
  let state =
    alice_bob_fixture ~alice_chips:100 ~bob_chips:100 ~pot:30 ~current_bet:20
      ~alice_pot:10 ~bob_pot:20
  in
  let alice = List.hd state.players in
  match Gamerunning.apply_player_action alice (Raise 30) state with
  | Error msg -> assert_failure ("expected Ok, got Error: " ^ msg)
  | Ok state' ->
      assert_equal 50 state'.current_bet ~printer:string_of_int;
      let alice' = List.hd state'.players in
      assert_equal 60 alice'.chips ~printer:string_of_int;
      assert_equal 50 alice'.money_in_pot ~printer:string_of_int

let test_create_deck_integrity _ =
  let deck = Cardgenerator.createDeck () in
  assert_equal 52 (List.length deck) ~printer:string_of_int;
  assert_equal 52 (unique_cards deck) ~printer:string_of_int

let test_shuffle_seed_is_deterministic _ =
  let d1 = Cardgenerator.createDeck () |> Cardgenerator.shuffle ~seed:3110 in
  let d2 = Cardgenerator.createDeck () |> Cardgenerator.shuffle ~seed:3110 in
  let d3 = Cardgenerator.createDeck () |> Cardgenerator.shuffle ~seed:3111 in
  assert_equal d1 d2 ~cmp:compareCardLists ~printer:printerCardList;
  assert_bool "different seeds should usually produce different orders"
    (d1 <> d3);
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
  assert_equal ~cmp:( = ) ~printer:printerHand (Handevaluator.StraightFlush Ace)
    p1_hand;
  assert_equal ~cmp:( = ) ~printer:printerHand
    (Handevaluator.Pair (Queen, Ace, Jack, Ten))
    p2_hand;
  assert_bool "player 1 should beat player 2"
    (Handevaluator.compare_hands p1_hand p2_hand > 0)

(** --- cardgenerator edge cases --- *)

let test_cardgenerator_draw_empty_deck _ =
  assert_equal None (Cardgenerator.draw []) ~printer:(function
    | None -> "none"
    | Some _ -> "some")

let test_cardgenerator_draw_many_zero _ =
  let deck = Cardgenerator.createDeck () in
  match Cardgenerator.drawMany 0 deck with
  | None -> assert_failure "drawMany 0 should return Some"
  | Some (got, rest) ->
      assert_equal [] got ~cmp:compareCardLists ~printer:printerCardList;
      assert_equal 52 (List.length rest) ~printer:string_of_int

let test_cardgenerator_draw_many_negative _ =
  assert_raises (Invalid_argument "cannot draw negative cards.") (fun () ->
      ignore (Cardgenerator.drawMany (-1) (Cardgenerator.createDeck ())))

let test_cardgenerator_draw_many_exhausted _ =
  assert_equal None
    (Cardgenerator.drawMany 53 (Cardgenerator.createDeck ()))
    ~printer:(function
      | None -> "none"
      | Some _ -> "some")

let test_cardgenerator_burn_empty _ =
  assert_equal None (Cardgenerator.burn []) ~printer:(function
    | None -> "none"
    | Some _ -> "some")

let test_cardgenerator_deal_hole_cards_short_deck _ =
  let tiny = [ make_card Ace Heart; make_card Ace Spade ] in
  assert_equal None (Cardgenerator.dealHoleCards 2 tiny) ~printer:(function
    | None -> "none"
    | Some _ -> "some")

let test_cardgenerator_deal_flop_short_deck _ =
  assert_equal None (Cardgenerator.dealFlop []) ~printer:(function
    | None -> "none"
    | Some _ -> "some")

let test_cardgenerator_draw_one_card _ =
  let deck = Cardgenerator.createDeck () in
  match Cardgenerator.draw deck with
  | None -> assert_failure "expected a card"
  | Some (c, rest) ->
      assert_equal 51 (List.length rest) ~printer:string_of_int;
      assert_bool "still unique full minus one" (unique_cards rest = 51);
      ignore c

(** --- gamerunning branches --- *)

let test_apply_player_action_fold _ =
  let state =
    alice_bob_fixture ~alice_chips:100 ~bob_chips:100 ~pot:0 ~current_bet:0
      ~alice_pot:0 ~bob_pot:0
  in
  let alice = List.hd state.players in
  match Gamerunning.apply_player_action alice Fold state with
  | Error msg -> assert_failure msg
  | Ok state' ->
      let alice' = List.hd state'.players in
      assert_equal Folded alice'.state ~printer:(function
        | Folded -> "folded"
        | InTheHand -> "in hand")

let test_apply_player_action_check_when_no_bet _ =
  let state =
    alice_bob_fixture ~alice_chips:100 ~bob_chips:100 ~pot:0 ~current_bet:0
      ~alice_pot:0 ~bob_pot:0
  in
  let alice = List.hd state.players in
  match Gamerunning.apply_player_action alice Check state with
  | Error msg -> assert_failure msg
  | Ok state' -> assert_bool "check is a no-op here" (state = state')

let test_apply_player_action_cannot_act_when_folded _ =
  let state =
    alice_bob_fixture ~alice_chips:100 ~bob_chips:100 ~pot:0 ~current_bet:0
      ~alice_pot:0 ~bob_pot:0
  in
  let alice = List.hd state.players in
  match Gamerunning.apply_player_action alice Fold state with
  | Error msg -> assert_failure msg
  | Ok state' -> (
      let alice' = List.hd state'.players in
      match Gamerunning.apply_player_action alice' Check state' with
      | Error msg -> assert_equal "player cannot act" msg ~printer:Fun.id
      | Ok _ -> assert_failure "folded player should not act")

let test_apply_player_action_cannot_act_zero_chips _ =
  let state =
    alice_bob_fixture ~alice_chips:0 ~bob_chips:100 ~pot:0 ~current_bet:10
      ~alice_pot:10 ~bob_pot:10
  in
  let alice = List.hd state.players in
  match Gamerunning.apply_player_action alice Call state with
  | Error msg -> assert_equal "player cannot act" msg ~printer:Fun.id
  | Ok _ -> assert_failure "zero chips cannot act"

let test_apply_player_action_illegal_call_when_no_bet _ =
  let state =
    alice_bob_fixture ~alice_chips:100 ~bob_chips:100 ~pot:0 ~current_bet:0
      ~alice_pot:0 ~bob_pot:0
  in
  let alice = List.hd state.players in
  match Gamerunning.apply_player_action alice Call state with
  | Error msg ->
      assert_equal "illegal action for current bet" msg ~printer:Fun.id
  | Ok _ -> assert_failure "call should be illegal with nothing to call"

let test_apply_player_action_illegal_call_short_stack _ =
  let state =
    alice_bob_fixture ~alice_chips:5 ~bob_chips:100 ~pot:30 ~current_bet:20
      ~alice_pot:10 ~bob_pot:20
  in
  let alice = List.hd state.players in
  match Gamerunning.apply_player_action alice Call state with
  | Error msg ->
      assert_equal "illegal action for current bet" msg ~printer:Fun.id
  | Ok _ -> assert_failure "short stack cannot call full amount"

let test_apply_player_action_illegal_raise_zero _ =
  let state =
    alice_bob_fixture ~alice_chips:100 ~bob_chips:100 ~pot:30 ~current_bet:20
      ~alice_pot:10 ~bob_pot:20
  in
  let alice = List.hd state.players in
  match Gamerunning.apply_player_action alice (Raise 0) state with
  | Error msg ->
      assert_equal "illegal action for current bet" msg ~printer:Fun.id
  | Ok _ -> assert_failure "raise 0 illegal"

let test_round_done_true_when_all_caught_up _ =
  let state =
    alice_bob_fixture ~alice_chips:90 ~bob_chips:90 ~pot:40 ~current_bet:20
      ~alice_pot:20 ~bob_pot:20
  in
  assert_bool "round done when matched" (Gamerunning.round_done state)

let test_round_done_true_when_no_one_can_act _ =
  let hole = (make_card Two Heart, make_card Three Heart) in
  let alice =
    {
      name = "alice";
      chips = 0;
      hole_cards = hole;
      state = InTheHand;
      money_in_pot = 10;
    }
  in
  let bob =
    {
      name = "bob";
      chips = 0;
      hole_cards = hole;
      state = InTheHand;
      money_in_pot = 10;
    }
  in
  let state =
    {
      players = [ alice; bob ];
      pot = 20;
      action = Preflop;
      public_cards = [];
      small_blind = 10;
      current_bet = 10;
    }
  in
  assert_bool "nobody can act ends street" (Gamerunning.round_done state)

let test_go_to_next_street_resets_contribution _ =
  let state =
    alice_bob_fixture ~alice_chips:90 ~bob_chips:90 ~pot:40 ~current_bet:20
      ~alice_pot:20 ~bob_pot:20
  in
  let state' = Gamerunning.go_to_next_street state Flop in
  assert_equal Flop state'.action ~printer:(function
    | Preflop -> "preflop"
    | Flop -> "flop"
    | Turn -> "turn"
    | River -> "river");
  assert_equal 0 state'.current_bet ~printer:string_of_int;
  List.iter
    (fun p -> assert_equal 0 p.money_in_pot ~printer:string_of_int)
    state'.players

(** --- handevaluator categories --- *)

let test_handevaluator_requires_seven_cards _ =
  assert_raises (Failure "requires 7 cards") (fun () ->
      ignore (Handevaluator.evaluator [ make_card Ace Heart ]))

let test_handevaluator_flush_best_five _ =
  let seven =
    [
      make_card Ace Heart;
      make_card King Heart;
      make_card Queen Heart;
      make_card Jack Heart;
      make_card Nine Heart;
      make_card Two Spade;
      make_card Three Club;
    ]
  in
  let got = Handevaluator.evaluator seven in
  assert_equal ~cmp:( = ) ~printer:printerHand
    (Handevaluator.Flush (Ace, King, Queen, Jack, Nine))
    got

let test_handevaluator_straight_broadway_mixed_suits _ =
  let seven =
    [
      make_card Ace Heart;
      make_card King Diamond;
      make_card Queen Spade;
      make_card Jack Club;
      make_card Ten Heart;
      make_card Two Club;
      make_card Three Diamond;
    ]
  in
  let got = Handevaluator.evaluator seven in
  assert_equal ~cmp:( = ) ~printer:printerHand (Handevaluator.Straight Ace) got

let test_handevaluator_wheel_straight _ =
  let seven =
    [
      make_card Ace Spade;
      make_card Two Club;
      make_card Three Diamond;
      make_card Four Heart;
      make_card Five Spade;
      make_card King Heart;
      make_card Nine Diamond;
    ]
  in
  let got = Handevaluator.evaluator seven in
  assert_equal ~cmp:( = ) ~printer:printerHand (Handevaluator.Straight Five) got

let test_handevaluator_four_of_a_kind _ =
  let seven =
    [
      make_card Eight Heart;
      make_card Eight Diamond;
      make_card Eight Spade;
      make_card Eight Club;
      make_card Ace Heart;
      make_card King Diamond;
      make_card Queen Spade;
    ]
  in
  let got = Handevaluator.evaluator seven in
  assert_equal ~cmp:( = ) ~printer:printerHand
    (Handevaluator.FourOfAKind (Eight, Ace))
    got

let test_handevaluator_full_house _ =
  let seven =
    [
      make_card King Heart;
      make_card King Diamond;
      make_card King Spade;
      make_card Queen Heart;
      make_card Queen Diamond;
      make_card Two Club;
      make_card Three Spade;
    ]
  in
  let got = Handevaluator.evaluator seven in
  assert_equal ~cmp:( = ) ~printer:printerHand
    (Handevaluator.FullHouse { three = King; two = Queen })
    got

let test_handevaluator_three_of_a_kind _ =
  let seven =
    [
      make_card Jack Heart;
      make_card Jack Diamond;
      make_card Jack Spade;
      make_card Five Club;
      make_card Four Diamond;
      make_card Two Heart;
      make_card Nine Spade;
    ]
  in
  let got = Handevaluator.evaluator seven in
  assert_equal ~cmp:( = ) ~printer:printerHand
    (Handevaluator.ThreeOfAKind (Jack, Nine, Five))
    got

let test_handevaluator_two_pair _ =
  let seven =
    [
      make_card Ace Heart;
      make_card Ace Diamond;
      make_card King Heart;
      make_card King Diamond;
      make_card Nine Club;
      make_card Two Spade;
      make_card Three Heart;
    ]
  in
  let got = Handevaluator.evaluator seven in
  assert_equal ~cmp:( = ) ~printer:printerHand
    (Handevaluator.TwoPair (Ace, King, Nine))
    got

let test_handevaluator_one_pair _ =
  let seven =
    [
      make_card Seven Heart;
      make_card Seven Diamond;
      make_card King Club;
      make_card Queen Spade;
      make_card Jack Heart;
      make_card Three Diamond;
      make_card Two Club;
    ]
  in
  let got = Handevaluator.evaluator seven in
  assert_equal ~cmp:( = ) ~printer:printerHand
    (Handevaluator.Pair (Seven, King, Queen, Jack))
    got

let test_handevaluator_high_card_only _ =
  let seven =
    [
      make_card Ace Heart;
      make_card King Diamond;
      make_card Queen Spade;
      make_card Jack Club;
      make_card Nine Heart;
      make_card Five Diamond;
      make_card Three Club;
    ]
  in
  let got = Handevaluator.evaluator seven in
  assert_equal ~cmp:( = ) ~printer:printerHand
    (Handevaluator.HighCard (Ace, King, Queen, Jack, Nine))
    got

let test_handevaluator_compare_hands_tie _ =
  let h = Handevaluator.HighCard (Ace, King, Queen, Jack, Nine) in
  assert_equal 0 (Handevaluator.compare_hands h h) ~printer:string_of_int

let suite =
  "poker_core_seeded_tests"
  >::: [
         "apply_player_action_illegal_check_when_facing_bet"
         >:: test_apply_player_action_illegal_check_when_facing_bet;
         "apply_player_action_call_updates_pot_and_stacks"
         >:: test_apply_player_action_call_updates_pot_and_stacks;
         "apply_player_action_raise_increases_current_bet"
         >:: test_apply_player_action_raise_increases_current_bet;
         "cardgenerator_draw_empty_deck" >:: test_cardgenerator_draw_empty_deck;
         "cardgenerator_draw_many_zero" >:: test_cardgenerator_draw_many_zero;
         "cardgenerator_draw_many_negative"
         >:: test_cardgenerator_draw_many_negative;
         "cardgenerator_draw_many_exhausted"
         >:: test_cardgenerator_draw_many_exhausted;
         "cardgenerator_burn_empty" >:: test_cardgenerator_burn_empty;
         "cardgenerator_deal_hole_cards_short_deck"
         >:: test_cardgenerator_deal_hole_cards_short_deck;
         "cardgenerator_deal_flop_short_deck"
         >:: test_cardgenerator_deal_flop_short_deck;
         "cardgenerator_draw_one_card" >:: test_cardgenerator_draw_one_card;
         "apply_player_action_fold" >:: test_apply_player_action_fold;
         "apply_player_action_check_when_no_bet"
         >:: test_apply_player_action_check_when_no_bet;
         "apply_player_action_cannot_act_when_folded"
         >:: test_apply_player_action_cannot_act_when_folded;
         "apply_player_action_cannot_act_zero_chips"
         >:: test_apply_player_action_cannot_act_zero_chips;
         "apply_player_action_illegal_call_when_no_bet"
         >:: test_apply_player_action_illegal_call_when_no_bet;
         "apply_player_action_illegal_call_short_stack"
         >:: test_apply_player_action_illegal_call_short_stack;
         "apply_player_action_illegal_raise_zero"
         >:: test_apply_player_action_illegal_raise_zero;
         "round_done_true_when_all_caught_up"
         >:: test_round_done_true_when_all_caught_up;
         "round_done_true_when_no_one_can_act"
         >:: test_round_done_true_when_no_one_can_act;
         "go_to_next_street_resets_contribution"
         >:: test_go_to_next_street_resets_contribution;
         "handevaluator_requires_seven_cards"
         >:: test_handevaluator_requires_seven_cards;
         "handevaluator_flush_best_five" >:: test_handevaluator_flush_best_five;
         "handevaluator_straight_broadway_mixed_suits"
         >:: test_handevaluator_straight_broadway_mixed_suits;
         "handevaluator_wheel_straight" >:: test_handevaluator_wheel_straight;
         "handevaluator_four_of_a_kind" >:: test_handevaluator_four_of_a_kind;
         "handevaluator_full_house" >:: test_handevaluator_full_house;
         "handevaluator_three_of_a_kind" >:: test_handevaluator_three_of_a_kind;
         "handevaluator_two_pair" >:: test_handevaluator_two_pair;
         "handevaluator_one_pair" >:: test_handevaluator_one_pair;
         "handevaluator_high_card_only" >:: test_handevaluator_high_card_only;
         "handevaluator_compare_hands_tie"
         >:: test_handevaluator_compare_hands_tie;
         "create_deck_integrity" >:: test_create_deck_integrity;
         "shuffle_seed_is_deterministic" >:: test_shuffle_seed_is_deterministic;
         "deal_hole_cards_round_robin_from_seeded_deck"
         >:: test_deal_hole_cards_round_robin_from_seeded_deck;
         "seeded_deal_flow_and_showdown_evaluation"
         >:: test_seeded_deal_flow_and_showdown_evaluation;
       ]

let () = run_test_tt_main suite
