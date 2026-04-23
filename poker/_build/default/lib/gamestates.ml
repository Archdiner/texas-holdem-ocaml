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

type player = {
  name : string;
  chips : int;
}
