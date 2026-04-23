open Gamestates

type hands =
  (*Rank of highest card in straight*)
  | Straight of rank
  (*Rank of highest card in flush*)
  | Flush of rank
  (*Rank of highest card in straight flush*)
  | StraightFlush of rank
  (*Rank of quads*)
  | FourOfAKind of rank
  (*Ranks of three-of-a-kind and pair, respectively*)
  | FullHouse of {
      three : rank;
      two : rank;
    }
  (*Rank of trips/set and two kickers*)
  | ThreeOfAKind of rank * rank * rank
  (*Rank of pair and three kickers*)
  | Pair of rank * rank * rank * rank
  (*Ranks of two pair and kicker*)
  | TwoPair of rank * rank * rank
  (*Rank of high card and four kickers*)
  | HighCard of rank * rank * rank * rank * rank

let evaluator (cards : card list) : hands = failwith "todo"

(*make a list of combos of 5 cards and list of hands (like type of hand as
  defined above) then if sf in hands then its that or if flush is in hands then
  that etc by ranking then for each person's 7 cards rank them*)
