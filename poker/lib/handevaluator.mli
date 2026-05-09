(** [hands] is a variant type representing different poker hands*)
type hands =
  | Straight of Gamestates.rank
  | Flush of
      Gamestates.rank
      * Gamestates.rank
      * Gamestates.rank
      * Gamestates.rank
      * Gamestates.rank
  | StraightFlush of Gamestates.rank
  | FourOfAKind of Gamestates.rank * Gamestates.rank
  | FullHouse of {
      three : Gamestates.rank;
      two : Gamestates.rank;
    }
  | ThreeOfAKind of Gamestates.rank * Gamestates.rank * Gamestates.rank
  | Pair of
      Gamestates.rank * Gamestates.rank * Gamestates.rank * Gamestates.rank
  | TwoPair of Gamestates.rank * Gamestates.rank * Gamestates.rank
  | HighCard of
      Gamestates.rank
      * Gamestates.rank
      * Gamestates.rank
      * Gamestates.rank
      * Gamestates.rank

(** [card_to_rank_value] takes a card and returns an integer based on the card's
    rank. Example: [card_to_rank_value {suit = Heart; rank = Queen}] is 12.*)
val card_to_rank_value : Gamestates.card -> int

(** [rank_to_value] takes a rank and returns an integer based on the rank.
    Example: [rank_to_value Queen] is 12.*)
val rank_to_value : Gamestates.rank -> int

(** [get_rank] takes an integer and returns an rank based on the integer.
    Example: [get_rank 12] is Queen. Requires: [2 <= n <= 14]. Raises: "invalid
    rank"*)
val get_rank : int -> Gamestates.rank

(** [sort_cards] takes a card list and returns a card list sorted by descending
    rank value of each card in the list. *)
val sort_cards : Gamestates.card list -> Gamestates.card list

(** [sorted_card_ranks] sorts a card list by descending rank value and returns
    an int list of ranks. *)
val sorted_card_ranks : Gamestates.card list -> int list

(** [check_straight] checks that all cards in a card list have consecutive rank
    values. Returns: None if the cards do not have consecutive ranks, otherwise
    Some (Straight x), where x is the highest rank. Requires: length of the card
    list is 5.*)
val check_straight : Gamestates.card list -> hands option

(** [check_flush] checks that all cards in a card list are of the same suit.
    Returns: None if the cards are not of the same suit, otherwise Some (Flush
    x1, x2, x3, x4, x5) where x1..x5 are the ranks of the cards. Requires:
    length of card list is 5. *)
val check_flush : Gamestates.card list -> hands option

(** [check_straight_flush] checks that all cards in a card list are of the same
    suit and have consecutive rank values. Returns: None if neither condition is
    met, otherwise Some (StraightFlush x), where x is the highest rank.
    Requires: Length of card list is 5. *)
val check_straight_flush : Gamestates.card list -> hands option

(** [get_card_freqs] returns a hash table mapping card rank to frequency of
    cards with the rank in a card list. Requires: length of card list is 5. *)
val get_card_freqs : Gamestates.card list -> (Gamestates.rank, int) Hashtbl.t

(** [check_kinds] determines the non-straight/flush/highcard hands. Returns an
    option of hands based on a card list, otherwise returns None. Requires:
    length of card list is 5. *)
val check_kinds : Gamestates.card list -> hands option

(** [check_high_card] returns Some (Highcard) if the cards in a card list form a
    poker high card, otherwise returns None. Requires: length of card list is 5.
*)
val check_high_card : Gamestates.card list -> hands option

(** [combinations] returns a list of all possible combinations of poker hands
    that can be formed from a list of n cards. Returns a list of size n
    combinations of cards. Requires: [n >= 0]. *)
val combinations : int -> Gamestates.card list -> Gamestates.card list list

(** [evaluate_5] returns a hands type representing the highest ranking poker
    hand from a list of 5 cards. Requires: length of card list is 5. Raises:
    "error in evaluating hand". *)
val evaluate_5 : Gamestates.card list -> hands

(** [combos_5] returns a hands list of all possible hands combinations of 5
    cards that can be formed from a card list. Requires: length of card list is
    7. *)
val combos_5 : Gamestates.card list -> hands list

(** [rank_hand] returns a list of numerical ranking(s) corresponding to a given
    poker hand.*)
val rank_hand : hands -> int list

(** [compare_lists] compares two 'a lists lexicographically. Returns 0 if the
    lists are equal; returns a negative integer if the first list is less than
    the second; returns a positive integer if the first list is greater than the
    second. *)
val compare_lists : 'a list -> 'a list -> int

(** [compare_hands] compares two hands by the ranks of their cards. Returns 0 if
    the equal; returns a negative integer if the first hand is less than the
    second; returns a positive integer if the first hand is greater than the
    second. *)
val compare_hands : hands -> hands -> int

(** [evaluator] returns the best hand out of a card list. Requires: length of
    card list is 7. *)
val evaluator : Gamestates.card list -> hands
