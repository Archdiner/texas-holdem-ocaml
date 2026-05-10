(** which betting street the table is on *)
type action =
  | Preflop
  | Flop
  | Turn
  | River

(** suits *)
type suit =
  | Heart
  | Spade
  | Diamond
  | Club

(** ranks (ace sorts high in our evaluator) *)
type rank =
  | Ace
  | Two
  | Three
  | Four
  | Five
  | Six
  | Seven
  | Eight
  | Nine
  | Ten
  | Jack
  | Queen
  | King

(** one playing card

    abstraction: just rank + suit.

    ri: none worth enforcing—any [suit]/[rank] pair is fine. *)
type card = {
  suit : suit;
  rank : rank;
}

(** something the active player can type during betting

    abstraction: the user's intent (fold/check/call/raise).

    ri: for [Raise n], callers should only submit [n > 0] after legality checks.
*)
type player_action =
  | Fold
  | Check
  | Call
  | Raise of int

(** still in the hand or folded out *)
type player_state =
  | Folded
  | InTheHand

(** seat labels—we mostly store order in the player list instead *)
type position =
  | SB
  | BB
  | Dealer
  | UTG
  | UTG1
  | UTG2

(** one person at the table

    abstraction: name, stack, private cards, folded or not, chips put in on this
    street.

    ri (what we try to maintain):

    - [chips >= 0]

    - [money_in_pot >= 0]

    - names should be non-empty in normal lobby setup *)
type player = {
  name : string;
  chips : int;
  hole_cards : card * card;
  state : player_state;
  money_in_pot : int;
}

(** whole table for one hand

    abstraction: everyone's stacks/cards, board, pot, blinds, whose street it
    is.

    ri (intent):

    - [small_blind > 0]

    - [current_bet >= 0]

    - [pot >= 0]

    - player names should be unique *)
type gamestate = {
  players : player list;
  pot : int;
  action : action;
  public_cards : card list;
  small_blind : int;
  current_bet : int;
  dealer_index : int;
}
