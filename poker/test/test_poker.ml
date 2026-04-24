open OUnit2
open Poker
open Gamestates
open Interface

let test_card_string _ =
  let c = { rank = Ace; suit = Heart } in
  assert_equal "[A♥]" (Interface.str_of_card c)

let test_fold_parse _ = assert_equal (Some Fold) (Interface.parse_action "fold")

let test_raise_parse _ =
  assert_equal (Some (Raise 50)) (Interface.parse_action "raise 50")

let test_bad_input _ = assert_equal None (Interface.parse_action "pizza")

let suite =
  "Poker Tests"
  >::: [
         "card string" >:: test_card_string;
         "fold parse" >:: test_fold_parse;
         "raise parse" >:: test_raise_parse;
         "bad parse" >:: test_bad_input;
       ]

(* let () = run_test_tt_main suite*)

(* Demo interface: This function is a scripted walkthrough intended to showcase
   terminal rendering, card display, and player prompts. Player actions entered
   during the demo are displayed but do not currently affect game outcome. The
   hand flow and winner are hardcoded purely for interface demonstration
   purposes. To run type: dune exec test/test_poker.exe; In your terminal*)
let print_action_result player_name action =
  print_endline
    (player_name ^ " chose: " ^ Interface.str_of_player_action action)

let pause message =
  print_endline "";
  print_endline message;
  print_endline "Press Enter to continue.";
  ignore (read_line ())

let demo_interface () =
  let kevin_ace = { rank = Ace; suit = Heart } in
  let kevin_king = { rank = King; suit = Spade } in
  let alice_queen = { rank = Queen; suit = Diamond } in
  let alice_queen2 = { rank = Queen; suit = Club } in
  let bob_nine = { rank = Nine; suit = Heart } in
  let bob_nine2 = { rank = Nine; suit = Spade } in

  let kevin =
    {
      name = "Kevin";
      chips = 950;
      money_in_pot = 50;
      hole_cards = (kevin_ace, kevin_king);
      state = InTheHand;
    }
  in
  let alice =
    {
      name = "Alice";
      chips = 950;
      money_in_pot = 50;
      hole_cards = (alice_queen, alice_queen2);
      state = InTheHand;
    }
  in
  let bob =
    {
      name = "Bob";
      chips = 950;
      money_in_pot = 50;
      hole_cards = (bob_nine, bob_nine2);
      state = InTheHand;
    }
  in

  let base_state =
    {
      players = [ kevin; alice; bob ];
      public_cards = [];
      pot = 150;
      current_bet = 50;
      action = Preflop;
      small_blind = 25;
      cards_used = [];
    }
  in

  print_endline "\nStarting demo poker hand...";
  Interface.display_turn base_state kevin;
  let kevin_preflop_action = Interface.prompt_action () in
  print_action_result kevin.name kevin_preflop_action;

  print_endline "Alice calls.";
  print_endline "Bob calls.";
  pause "All players are still in the hand. Dealing the flop...";

  let flop_state =
    {
      base_state with
      public_cards =
        [
          { rank = Ten; suit = Diamond };
          { rank = Jack; suit = Club };
          { rank = Queen; suit = Heart };
        ];
      pot = 225;
      current_bet = 0;
      action = Flop;
    }
  in

  Interface.display_turn flop_state kevin;
  let kevin_flop_action = Interface.prompt_action () in
  print_action_result kevin.name kevin_flop_action;
  print_endline "Alice checks.";
  print_endline "Bob checks.";
  pause "Everyone checks the flop. Dealing the turn...";

  let turn_state =
    {
      flop_state with
      public_cards = flop_state.public_cards @ [ { rank = Two; suit = Spade } ];
      pot = 225;
      current_bet = 0;
      action = Turn;
    }
  in

  Interface.display_turn turn_state kevin;
  let kevin_turn_action = Interface.prompt_action () in
  print_action_result kevin.name kevin_turn_action;
  print_endline "Alice calls.";
  print_endline "Bob folds.";
  pause "Bob folds. Kevin and Alice go to the river...";

  let bob_folded = { bob with state = Folded } in
  let kevin_after_bet = { kevin with chips = 850; money_in_pot = 150 } in
  let alice_after_call = { alice with chips = 850; money_in_pot = 150 } in
  let river_state =
    {
      turn_state with
      players = [ kevin_after_bet; alice_after_call; bob_folded ];
      public_cards = turn_state.public_cards @ [ { rank = Three; suit = Club } ];
      pot = 425;
      current_bet = 0;
      action = River;
    }
  in

  Interface.display_turn river_state kevin_after_bet;
  let kevin_river_action = Interface.prompt_action () in
  print_action_result kevin_after_bet.name kevin_river_action;
  print_endline "Alice checks behind.";
  pause "Showdown time...";

  print_endline "\nShowdown:";
  print_endline "Kevin's hand:";
  Interface.display_cards [ kevin_ace; kevin_king ];
  print_endline "Alice's hand:";
  Interface.display_cards [ alice_queen; alice_queen2 ];
  print_endline "Board:";
  Interface.display_cards river_state.public_cards;
  print_endline "";
  print_endline "Kevin wins with Broadway straight: A-K-Q-J-10!";
  Interface.win kevin_after_bet

let () = demo_interface ()
