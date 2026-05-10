open OUnit2
open Poker
open Gamestates

let printer_opt_string = function
  | None -> "None"
  | Some s -> Printf.sprintf "Some(%S)" s

let printer_pair_string_string (a, b) = Printf.sprintf "(%S, %S)" a b

let printer_opt_cards = function
  | None -> "None"
  | Some cs -> Printf.sprintf "Some(%d cards)" (List.length cs)

let make_card rank suit = { rank; suit }
let card_to_tuple (c : card) = (c.rank, c.suit)

(* [compareCards c1 c2] compares two cards for structural equality. *)
let compareCards c1 c2 = c1 = c2

(* [compareCardLists l1 l2] compares two card lists for equality. *)
let compareCardLists l1 l2 = l1 = l2

(* [printerCard c] prints a card for OUnit error messages. *)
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

(* [printerCardList cards] prints card lists for OUnit messages. *)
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

(* [printerHand h] prints evaluator hands for OUnit error messages. *)
let printerHand = string_of_hand

(* [printer_result_state r] renders betting-engine results for failures. *)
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
    dealer_index = 0;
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

(* --- cardgenerator edge cases --- *)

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

(* --- gamerunning branches --- *)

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
      dealer_index = 0;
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

(* --- handevaluator categories --- *)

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

(* --- interface --- *)

let test_interface_parse_action_variants _ =
  assert_equal (Some Fold) (Interface.parse_action "  FOLD  ")
    ~printer:(function
    | None -> "none"
    | Some a -> Interface.str_of_player_action a);
  assert_equal (Some Check) (Interface.parse_action "k") ~printer:(function
    | None -> "none"
    | Some a -> Interface.str_of_player_action a);
  assert_equal (Some Call) (Interface.parse_action "c") ~printer:(function
    | None -> "none"
    | Some a -> Interface.str_of_player_action a);
  assert_equal (Some (Raise 50)) (Interface.parse_action "r 50")
    ~printer:(function
    | None -> "none"
    | Some a -> Interface.str_of_player_action a);
  assert_equal None (Interface.parse_action "raise 0") ~printer:(function
    | None -> "none"
    | Some a -> Interface.str_of_player_action a);
  assert_equal None (Interface.parse_action "nope") ~printer:(function
    | None -> "none"
    | Some a -> Interface.str_of_player_action a)

let test_interface_strings_and_card_art _ =
  assert_equal "♥" (Interface.str_of_suit Heart) ~printer:Fun.id;
  assert_equal "10" (Interface.str_of_rank Ten) ~printer:Fun.id;
  assert_equal "Preflop" (Interface.str_of_action Preflop) ~printer:Fun.id;
  assert_equal "fold" (Interface.str_of_player_action Fold) ~printer:Fun.id;
  assert_equal "Folded" (Interface.str_of_player_state Folded) ~printer:Fun.id;
  let lines = Interface.card_lines (make_card Ace Heart) in
  assert_equal 7 (List.length lines) ~printer:string_of_int;
  assert_bool "rank A appears in ASCII card"
    (List.exists (fun line -> String.contains line 'A') lines)

(* --- players --- *)

let test_players_make_and_blinds _ =
  let p = Players.make_player "pat" 500 in
  assert_equal "pat" p.name ~printer:Fun.id;
  assert_equal 500 p.chips ~printer:string_of_int;
  let holes =
    [
      (make_card Ace Heart, make_card Ace Spade);
      (make_card King Heart, make_card King Spade);
    ]
  in
  let seated =
    [ Players.make_player "sb" 100; Players.make_player "bb" 100 ] |> fun ps ->
    Players.set_hole_cards ps holes
  in
  let state =
    {
      players = seated;
      pot = 0;
      action = Preflop;
      public_cards = [];
      small_blind = 10;
      current_bet = 0;
      dealer_index = 0;
    }
  in
  let after = Players.post_blinds state in
  assert_equal 30 after.pot ~printer:string_of_int;
  assert_equal 20 after.current_bet ~printer:string_of_int

let test_players_active_players_filters_folded _ =
  let state =
    alice_bob_fixture ~alice_chips:100 ~bob_chips:100 ~pot:0 ~current_bet:0
      ~alice_pot:0 ~bob_pot:0
  in
  let alice = List.hd state.players in
  match Gamerunning.apply_player_action alice Fold state with
  | Error msg -> assert_failure msg
  | Ok state' ->
      assert_equal 1
        (List.length (Players.active_players state'))
        ~printer:string_of_int

let test_players_post_blinds_errors _ =
  assert_raises (Failure "no players") (fun () ->
      ignore
        (Players.post_blinds
           {
             players = [];
             pot = 0;
             action = Preflop;
             public_cards = [];
             small_blind = 10;
             current_bet = 0;
             dealer_index = 0;
           }));

  assert_raises (Failure "one player") (fun () ->
      ignore
        (Players.post_blinds
           {
             players = [ Players.make_player "solo" 100 ];
             pot = 0;
             action = Preflop;
             public_cards = [];
             small_blind = 10;
             current_bet = 0;
             dealer_index = 0;
           }))

(* --- server wire-format helpers --- *)

let test_server_helpers_join_trim_and_words _ =
  assert_equal "Ada"
    (Server_helpers.trim_join_prefix "JOIN Ada")
    ~printer:Fun.id;
  assert_equal "bob" (Server_helpers.trim_join_prefix "  bob  ") ~printer:Fun.id;
  assert_equal [ "a"; "b" ]
    (Server_helpers.split_words "  a   b  ")
    ~printer:(String.concat ",")

let test_server_helpers_sockaddr_and_inet_line _ =
  let addr = Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 5000) in
  assert_equal "127.0.0.1:5000"
    (Server_helpers.string_of_sockaddr addr)
    ~printer:Fun.id;
  assert_equal (Some "10.0.0.2")
    (Server_helpers.first_ipv4_token "    inet 10.0.0.2 netmask 0xffffff00")
    ~printer:printer_opt_string;
  assert_equal None
    (Server_helpers.first_ipv4_token "ether 00:11:22")
    ~printer:printer_opt_string

let test_server_helpers_parse_broadcasts _ =
  assert_equal (Some "ZZ")
    (Server_helpers.parse_winner_name "WINNER ZZ wins the hand!")
    ~printer:printer_opt_string;
  assert_equal None
    (Server_helpers.parse_winner_name "WINNER broken")
    ~printer:printer_opt_string;
  assert_equal (Some "ann")
    (Server_helpers.parse_turn_seat "TURN ann")
    ~printer:printer_opt_string;
  assert_equal
    (Some ("ann", "raise 10"))
    (Server_helpers.parse_action_broadcast "ACTION ann raise 10")
    ~printer:(fun x ->
      match x with
      | None -> "None"
      | Some pr -> printer_pair_string_string pr)

let test_server_helpers_card_tokens _ =
  let ah = make_card Ace Heart in
  assert_equal "A♥" (Server_helpers.card_text ah) ~printer:Fun.id;
  assert_equal (Some [])
    (Server_helpers.parse_cards_text "(none)")
    ~printer:printer_opt_cards;
  match Server_helpers.parse_cards_text "A♥ K♠" with
  | None -> assert_failure "expected two cards"
  | Some cards ->
      assert_equal 2 (List.length cards) ~printer:string_of_int;
      let c0 = List.hd cards in
      assert_equal Ace c0.rank ~printer:Interface.str_of_rank

let test_server_helpers_rank_suit_text _ =
  assert_equal (Some Queen) (Server_helpers.rank_of_text "Q") ~printer:(function
    | None -> "none"
    | Some r -> Interface.str_of_rank r);
  assert_equal None (Server_helpers.rank_of_text "Z") ~printer:(function
    | None -> "none"
    | Some r -> Interface.str_of_rank r);
  assert_equal (Some Heart) (Server_helpers.suit_of_text "♥") ~printer:(function
    | None -> "none"
    | Some _ -> "some");
  assert_equal None (Server_helpers.suit_of_text "H") ~printer:(function
    | None -> "none"
    | Some _ -> "some")

let test_server_helpers_prefix_helpers _ =
  assert_bool "starts" (Server_helpers.starts_with "ab" "abcd");
  assert_bool "ends" (Server_helpers.ends_with "cd" "abcd");
  assert_equal "cd" (Server_helpers.drop_prefix "ab" "abcd") ~printer:Fun.id

let test_server_helpers_award_and_showdown _ =
  let board =
    [
      make_card Two Diamond;
      make_card Three Diamond;
      make_card Four Diamond;
      make_card Five Diamond;
      make_card Six Diamond;
    ]
  in
  let alice =
    {
      name = "alice";
      chips = 50;
      hole_cards = (make_card Ace Heart, make_card Ace Spade);
      state = InTheHand;
      money_in_pot = 0;
    }
  in
  let bob =
    {
      name = "bob";
      chips = 50;
      hole_cards = (make_card King Heart, make_card King Spade);
      state = InTheHand;
      money_in_pot = 0;
    }
  in
  let state =
    {
      players = [ alice; bob ];
      pot = 120;
      action = River;
      public_cards = board;
      small_blind = 10;
      current_bet = 0;
      dealer_index = 0;
    }
  in
  let winner = Server_helpers.pick_showdown_winner state in
  assert_equal "alice" winner.name ~printer:Fun.id;
  let paid = Server_helpers.award_pot_to state winner in
  assert_equal 0 paid.pot ~printer:string_of_int;
  let alice' = List.find (fun (p : player) -> p.name = "alice") paid.players in
  assert_equal 170 alice'.chips ~printer:string_of_int

let test_server_helpers_rotate_and_reset _ =
  assert_equal [ 2; 3; 1 ]
    (Server_helpers.rotate_players [ 1; 2; 3 ])
    ~printer:(fun lst -> String.concat "," (List.map string_of_int lst));
  let p = Players.make_player "x" 10 in
  let folded = { p with state = Folded; money_in_pot = 25 } in
  let again = Server_helpers.reset_player_for_hand folded in
  assert_equal InTheHand again.state ~printer:(function
    | Folded -> "folded"
    | InTheHand -> "in hand");
  assert_equal 0 again.money_in_pot ~printer:string_of_int

let test_server_helpers_deal_or_fail _ =
  assert_raises
    (Invalid_argument
       "deck ran out while dealing community cards (unexpected for a standard \
        Hold'em hand)") (fun () ->
      ignore (Server_helpers.deal_or_fail (fun _ -> None) []));
  let drawn, rest =
    Server_helpers.deal_or_fail
      (function
        | h :: t -> Some ([ h ], t)
        | [] -> None)
      [ 1; 2; 3 ]
  in
  assert_equal [ 1 ] drawn ~printer:(fun lst ->
      String.concat "," (List.map string_of_int lst));
  assert_equal [ 2; 3 ] rest ~printer:(fun lst ->
      String.concat "," (List.map string_of_int lst))

let test_server_helpers_players_queues_and_lines _ =
  let state =
    alice_bob_fixture ~alice_chips:80 ~bob_chips:100 ~pot:40 ~current_bet:20
      ~alice_pot:10 ~bob_pot:20
  in
  assert_bool "alice needs to call"
    (List.mem "alice" (Server_helpers.players_needed_to_call state));
  let names = Server_helpers.active_player_names state in
  assert_bool "both active can act"
    (List.mem "alice" names && List.mem "bob" names);
  match Server_helpers.find_player state "bob" with
  | None -> assert_failure "bob missing"
  | Some bob ->
      let line = Server_helpers.private_hand_line bob in
      assert_bool "hand line tags cards"
        (Server_helpers.starts_with "Your hand:" line);
      let lines = Server_helpers.state_lines state in
      assert_bool "state header" (List.mem "Table" lines);
      assert_bool "mentions alice public row"
        (List.exists (Server_helpers.starts_with "alice's chips:") lines)

let test_server_helpers_cards_art_nonempty _ =
  let art =
    Server_helpers.cards_art [ make_card Ten Heart; make_card Two Club ]
  in
  assert_bool "art has newlines" (String.contains art '\n');
  assert_bool "art has card border" (String.contains art '+')

let test_server_helpers_lobby_snippet _ =
  let lines = Server_helpers.lobby_lines "dana" 3 in
  assert_bool "welcome"
    (List.exists (Server_helpers.starts_with "Welcome, dana") lines);
  assert_bool "mentions guide"
    (List.exists (String.equal "     dune exec bin/main.exe guide") lines)

(* --- rulebook data --- *)

let test_rulebook_data_shapes _ =
  assert_equal 7 Rulebook_data.section_count ~printer:string_of_int;
  assert_equal 7 (Array.length Rulebook_data.titles) ~printer:string_of_int;
  assert_bool "intro non-empty" (List.length Rulebook_data.section_intro > 5);
  assert_bool "flow mentions SHOWDOWN"
    (List.exists
       (String.starts_with ~prefix:"SHOWDOWN")
       Rulebook_data.section_flow);
  let h1, h2 = Rulebook_data.sample_hole () in
  assert_equal Ace h1.rank ~printer:Interface.str_of_rank;
  assert_equal Ace h2.rank ~printer:Interface.str_of_rank;
  assert_equal 3
    (List.length (Rulebook_data.sample_flop ()))
    ~printer:string_of_int;
  assert_bool "blinds section" (List.length Rulebook_data.section_blinds > 0);
  assert_bool "actions section" (List.length Rulebook_data.section_actions > 0);
  assert_bool "rankings section" (List.length Rulebook_data.section_rankings > 0);
  assert_bool "client section" (List.length Rulebook_data.section_client > 0)

(* [Clientserver] and [Rulebook] are TTY/Lwt-driven entry points whose behavior
   cannot be exercised without real sockets or a controlling terminal, so they
   are not invoked from this test suite. The pure helpers that previously lived
   in [Clientserver] have been factored into [Server_helpers] (covered above)
   and [Rulebook_data]. *)

(* --- clientui styling --- *)

let with_redirected_stdout f =
  let saved = Unix.dup Unix.stdout in
  let saved_err = Unix.dup Unix.stderr in
  let null = Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0o644 in
  Unix.dup2 null Unix.stdout;
  Unix.dup2 null Unix.stderr;
  let finally () =
    flush stdout;
    flush stderr;
    Unix.dup2 saved Unix.stdout;
    Unix.dup2 saved_err Unix.stderr;
    Unix.close saved;
    Unix.close saved_err;
    Unix.close null
  in
  Fun.protect ~finally f

let test_clientui_escape_wrappers _ =
  let s = Clientui.bold "hi" in
  assert_bool "bold adds ansi" (String.length s > 2);
  assert_bool "green colors"
    (String.length (Clientui.green "x") > String.length "x");
  assert_bool "amber colors"
    (String.length (Clientui.amber "x") > String.length "x");
  assert_bool "coral colors"
    (String.length (Clientui.coral "x") > String.length "x");
  assert_bool "ice colors" (String.length (Clientui.ice "x") > String.length "x");
  assert_bool "lavender colors"
    (String.length (Clientui.lavender "x") > String.length "x");
  assert_bool "dim wraps" (String.length (Clientui.dim "x") > String.length "x")

let test_clientui_print_helpers_run _ =
  with_redirected_stdout (fun () ->
      Clientui.print_blank ();
      Clientui.print_rule ();
      Clientui.print_rule ~width:20 ();
      Clientui.print_title "title";
      Clientui.print_subtitle "sub";
      Clientui.print_bullet "bul";
      Clientui.print_kv "k" "v";
      Clientui.print_game_start ();
      Clientui.print_turn_announce "alice";
      Clientui.print_action_notice "alice" "raise 50";
      Clientui.print_winner_banner "alice";
      Clientui.print_error_line "boom";
      Clientui.print_your_move_panel ~to_call:0;
      Clientui.print_your_move_panel ~to_call:30;
      Clientui.print_ready_banner ();
      Clientui.print_continue_banner ();
      Clientui.print_prompt_glyphs ());
  assert_bool "print helpers ran without raising" true

(* --- interface display helpers --- *)

let test_interface_display_helpers _ =
  let alice =
    {
      name = "alice";
      chips = 100;
      hole_cards = (make_card Ace Heart, make_card King Diamond);
      state = InTheHand;
      money_in_pot = 0;
    }
  in
  let bob =
    {
      name = "bob";
      chips = 80;
      hole_cards = (make_card Two Club, make_card Three Spade);
      state = Folded;
      money_in_pot = 0;
    }
  in
  let state =
    {
      players = [ alice; bob ];
      pot = 0;
      action = Flop;
      public_cards = [ make_card Queen Heart ];
      small_blind = 10;
      current_bet = 0;
      dealer_index = 0;
    }
  in
  with_redirected_stdout (fun () ->
      Interface.display_cards [];
      Interface.display_cards [ make_card Ace Heart ];
      Interface.draw_card "card:" (make_card King Spade);
      Interface.draw_cards "two:" [ make_card Two Heart; make_card Three Club ];
      Interface.draw_flop [ make_card Ace Heart ];
      Interface.draw_turn (make_card Five Diamond);
      Interface.draw_river (make_card Six Club);
      Interface.display_hole_cards alice;
      Interface.display_public_cards state;
      Interface.display_public_cards { state with public_cards = [] };
      Interface.display_players state.players;
      Interface.display_game_state state;
      Interface.display_turn state alice;
      Interface.win alice;
      let s = Interface.str_of_card (make_card Jack Diamond) in
      ignore (String.length s));
  assert_equal "raise 25"
    (Interface.str_of_player_action (Raise 25))
    ~printer:Fun.id;
  assert_equal "Flop" (Interface.str_of_action Flop) ~printer:Fun.id;
  assert_equal "In hand"
    (Interface.str_of_player_state InTheHand)
    ~printer:Fun.id

let test_interface_paint_suit_branches _ =
  let red = Interface.paint_suit (make_card Ace Heart) "x" in
  let red_d = Interface.paint_suit (make_card Ace Diamond) "x" in
  let black_s = Interface.paint_suit (make_card Ace Spade) "x" in
  let black_c = Interface.paint_suit (make_card Ace Club) "x" in
  List.iter
    (fun s -> assert_bool "paint_suit wraps" (String.length s > 1))
    [ red; red_d; black_s; black_c ]

(* --- server_helpers extra branches --- *)

let test_server_helpers_parse_card_token_failures _ =
  assert_equal None (Server_helpers.parse_card_token "ZZ") ~printer:(function
    | None -> "none"
    | Some _ -> "some");
  assert_equal None (Server_helpers.parse_card_token "5X") ~printer:(function
    | None -> "none"
    | Some _ -> "some");
  assert_equal None
    (Server_helpers.parse_cards_text "garbage")
    ~printer:printer_opt_cards

let test_server_helpers_parse_action_broadcast_empty _ =
  assert_equal None (Server_helpers.parse_action_broadcast "OTHER abc")
    ~printer:(function
    | None -> "None"
    | Some pr -> printer_pair_string_string pr);
  assert_equal None (Server_helpers.parse_action_broadcast "ACTION ")
    ~printer:(function
    | None -> "None"
    | Some pr -> printer_pair_string_string pr)

let test_server_helpers_player_public_text _ =
  let p =
    {
      name = "ann";
      chips = 100;
      hole_cards = (make_card Ace Heart, make_card King Diamond);
      state = InTheHand;
      money_in_pot = 5;
    }
  in
  let line = Server_helpers.player_public_text p in
  assert_bool "mentions name" (Server_helpers.starts_with "ann" line);
  assert_bool "mentions chips" (Server_helpers.ends_with "In hand" line)

let test_server_helpers_hand_score_and_pick_solo _ =
  let board =
    [
      make_card Two Diamond;
      make_card Three Diamond;
      make_card Four Heart;
      make_card Five Spade;
      make_card Seven Club;
    ]
  in
  let solo =
    {
      name = "solo";
      chips = 100;
      hole_cards = (make_card Ace Heart, make_card King Diamond);
      state = InTheHand;
      money_in_pot = 0;
    }
  in
  let state =
    {
      players = [ solo ];
      pot = 50;
      action = River;
      public_cards = board;
      small_blind = 10;
      current_bet = 0;
      dealer_index = 0;
    }
  in
  let _ = Server_helpers.hand_score state solo in
  let w = Server_helpers.pick_showdown_winner state in
  assert_equal "solo" w.name ~printer:Fun.id

let test_server_helpers_no_active_showdown_raises _ =
  let folded =
    {
      name = "x";
      chips = 0;
      hole_cards = (make_card Ace Heart, make_card King Diamond);
      state = Folded;
      money_in_pot = 0;
    }
  in
  let state =
    {
      players = [ folded ];
      pot = 0;
      action = River;
      public_cards = [];
      small_blind = 10;
      current_bet = 0;
      dealer_index = 0;
    }
  in
  assert_raises
    (Invalid_argument
       "showdown reached with zero active players (should have ended earlier)")
    (fun () -> ignore (Server_helpers.pick_showdown_winner state))

let test_server_helpers_turn_river_step _ =
  let deck = Cardgenerator.createDeck () in
  (match Server_helpers.turn_step deck with
  | None -> assert_failure "turn_step from full deck must succeed"
  | Some (cards, rest) ->
      assert_equal 1 (List.length cards) ~printer:string_of_int;
      assert_equal 50 (List.length rest) ~printer:string_of_int);
  match Server_helpers.river_step deck with
  | None -> assert_failure "river_step from full deck must succeed"
  | Some (cards, rest) ->
      assert_equal 1 (List.length cards) ~printer:string_of_int;
      assert_equal 50 (List.length rest) ~printer:string_of_int

let test_server_helpers_drop_prefix_full _ =
  assert_equal "" (Server_helpers.drop_prefix "abc" "abc") ~printer:Fun.id;
  assert_bool "starts_with empty" (Server_helpers.starts_with "" "anything");
  assert_bool "starts_with miss" (not (Server_helpers.starts_with "xyz" "abc"));
  assert_bool "ends_with miss" (not (Server_helpers.ends_with "xyz" "abc"))

(* --- gamerunning amount_to_call --- *)

let test_gamerunning_amount_to_call _ =
  let state =
    alice_bob_fixture ~alice_chips:100 ~bob_chips:100 ~pot:30 ~current_bet:20
      ~alice_pot:5 ~bob_pot:20
  in
  let alice = List.hd state.players in
  let bob = List.nth state.players 1 in
  assert_equal 15
    (Gamerunning.amount_to_call alice state)
    ~printer:string_of_int;
  assert_equal 0 (Gamerunning.amount_to_call bob state) ~printer:string_of_int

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
         "interface_parse_action_variants"
         >:: test_interface_parse_action_variants;
         "interface_strings_and_card_art"
         >:: test_interface_strings_and_card_art;
         "players_make_and_blinds" >:: test_players_make_and_blinds;
         "players_active_players_filters_folded"
         >:: test_players_active_players_filters_folded;
         "players_post_blinds_errors" >:: test_players_post_blinds_errors;
         "server_helpers_join_trim_and_words"
         >:: test_server_helpers_join_trim_and_words;
         "server_helpers_sockaddr_and_inet_line"
         >:: test_server_helpers_sockaddr_and_inet_line;
         "server_helpers_parse_broadcasts"
         >:: test_server_helpers_parse_broadcasts;
         "server_helpers_card_tokens" >:: test_server_helpers_card_tokens;
         "server_helpers_rank_suit_text" >:: test_server_helpers_rank_suit_text;
         "server_helpers_prefix_helpers" >:: test_server_helpers_prefix_helpers;
         "server_helpers_award_and_showdown"
         >:: test_server_helpers_award_and_showdown;
         "server_helpers_rotate_and_reset"
         >:: test_server_helpers_rotate_and_reset;
         "server_helpers_deal_or_fail" >:: test_server_helpers_deal_or_fail;
         "server_helpers_players_queues_and_lines"
         >:: test_server_helpers_players_queues_and_lines;
         "server_helpers_cards_art_nonempty"
         >:: test_server_helpers_cards_art_nonempty;
         "server_helpers_lobby_snippet" >:: test_server_helpers_lobby_snippet;
         "rulebook_data_shapes" >:: test_rulebook_data_shapes;
         "clientui_escape_wrappers" >:: test_clientui_escape_wrappers;
         "clientui_print_helpers_run" >:: test_clientui_print_helpers_run;
         "interface_display_helpers" >:: test_interface_display_helpers;
         "interface_paint_suit_branches" >:: test_interface_paint_suit_branches;
         "server_helpers_parse_card_token_failures"
         >:: test_server_helpers_parse_card_token_failures;
         "server_helpers_parse_action_broadcast_empty"
         >:: test_server_helpers_parse_action_broadcast_empty;
         "server_helpers_player_public_text"
         >:: test_server_helpers_player_public_text;
         "server_helpers_hand_score_and_pick_solo"
         >:: test_server_helpers_hand_score_and_pick_solo;
         "server_helpers_no_active_showdown_raises"
         >:: test_server_helpers_no_active_showdown_raises;
         "server_helpers_turn_river_step"
         >:: test_server_helpers_turn_river_step;
         "server_helpers_drop_prefix_full"
         >:: test_server_helpers_drop_prefix_full;
         "gamerunning_amount_to_call" >:: test_gamerunning_amount_to_call;
       ]

let () = run_test_tt_main suite
