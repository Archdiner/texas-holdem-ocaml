type action =
  | Preflop
  | Flop
  | Turn
  | River

type suit =
  | Heart
  | Spade
  | Diamond
  | Club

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

type card = {
  suit : suit;
  rank : rank;
}

type player_action =
  | Fold
  | Check
  | Call
  | Raise of int

(*current position type supports 6-handed poker*)
type position =
  | SB
  | BB
  | Dealer
  | UTG
  | UTG1
  | UTG2

type player = {
  name : string;
  chips : int;
  hole_cards : card * card;
  position : position;
}

type gamestate = {
  players : player list;
  chips_in_pot : int;
  action : action;
  public_cards : card list;
  small_blind : int;
  cards_used : card list;
}
