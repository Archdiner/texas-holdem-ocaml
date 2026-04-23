open Gamestates

type hands =
  (*Rank of highest card in straight*)
  | Straight of rank
  (*Rank of highest card in flush*)
  | Flush of rank
  | Straightflush of rank
