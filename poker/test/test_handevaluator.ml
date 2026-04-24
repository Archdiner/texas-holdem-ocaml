open OUnit2
open Poker
open Gamestates
open Handevaluator

let test_straight_flush _ =
  let cards =
    [
      { rank = Ace; suit = Heart };
      { rank = King; suit = Heart };
      { rank = Queen; suit = Heart };
      { rank = Jack; suit = Heart };
      { rank = Ten; suit = Heart };
      { rank = Two; suit = Spade };
      { rank = Three; suit = Diamond };
    ]
  in
  let result = evaluator cards in
  match result with
  | StraightFlush r ->
      assert_equal Ace r ~msg:"Expected Ace-high straight flush"
  | _ -> assert_failure "Expected StraightFlush"

let test_four_of_a_kind _ =
  let cards =
    [
      { rank = Ace; suit = Heart };
      { rank = Ace; suit = Spade };
      { rank = Ace; suit = Diamond };
      { rank = Ace; suit = Club };
      { rank = King; suit = Heart };
      { rank = Queen; suit = Spade };
      { rank = Jack; suit = Diamond };
    ]
  in
  let result = evaluator cards in
  match result with
  | FourOfAKind r -> assert_equal Ace r ~msg:"Expected four Aces"
  | _ -> assert_failure "Expected FourOfAKind"

let test_full_house _ =
  let cards =
    [
      { rank = Ace; suit = Heart };
      { rank = Ace; suit = Spade };
      { rank = Ace; suit = Diamond };
      { rank = King; suit = Heart };
      { rank = King; suit = Spade };
      { rank = Queen; suit = Diamond };
      { rank = Jack; suit = Club };
    ]
  in
  let result = evaluator cards in
  match result with
  | FullHouse { three; two } ->
      assert_equal Ace three ~msg:"Expected three Aces";
      assert_equal King two ~msg:"Expected two Kings"
  | _ -> assert_failure "Expected FullHouse"

let suite =
  "Evaluator Tests"
  >::: [
         "straight flush" >:: test_straight_flush;
         "four of a kind" >:: test_four_of_a_kind;
         "full house" >:: test_full_house;
       ]

let () = run_test_tt_main suite
