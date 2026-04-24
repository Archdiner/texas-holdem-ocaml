open Gamestates

type hands =
  (*Rank of highest card in straight*)
  | Straight of rank
  (*Rank of highest card in flush*)
  | Flush of rank * rank * rank * rank * rank
  (*Rank of highest card in straight flush*)
  | StraightFlush of rank
  (*Rank of quads*)
  | FourOfAKind of rank * rank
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

(* given a card, returns a numerical value based on its rank *)
let card_to_rank_value (c : card) : int =
  match c.rank with
  | Two -> 2
  | Three -> 3
  | Four -> 4
  | Five -> 5
  | Six -> 6
  | Seven -> 7
  | Eight -> 8
  | Nine -> 9
  | Ten -> 10
  | Jack -> 11
  | Queen -> 12
  | King -> 13
  | Ace -> 14

(* given a rank, returns a numerical value *)
let rank_to_value (r : rank) : int =
  match r with
  | Two -> 2
  | Three -> 3
  | Four -> 4
  | Five -> 5
  | Six -> 6
  | Seven -> 7
  | Eight -> 8
  | Nine -> 9
  | Ten -> 10
  | Jack -> 11
  | Queen -> 12
  | King -> 13
  | Ace -> 14

(* returns the rank for a given numerical value of a card *)
let get_rank (n : int) : rank =
  match n with
  | 2 -> Two
  | 3 -> Three
  | 4 -> Four
  | 5 -> Five
  | 6 -> Six
  | 7 -> Seven
  | 8 -> Eight
  | 9 -> Nine
  | 10 -> Ten
  | 11 -> Jack
  | 12 -> Queen
  | 13 -> King
  | 14 -> Ace
  | _ -> failwith "invalid rank"

(* sorts a list of cards in descending rank value. returns card list. *)
let sort_cards (cards : card list) =
  List.sort
    (fun c1 c2 -> compare (card_to_rank_value c2) (card_to_rank_value c1))
    cards

(* sorts a list of cards by descending rank value. returns int list (of card
   ranks). *)
let sorted_card_ranks (cards : card list) =
  List.map card_to_rank_value cards |> List.sort (fun c1 c2 -> compare c2 c1)

(* checks that cards are all consecutive rank values. assumes cards is length
   5. *)
let check_straight (cards : card list) : hands option =
  let card_values = sorted_card_ranks cards in
  match card_values with
  | [ 14; 5; 4; 3; 2 ] -> Some (Straight Five)
  | [ c1; c2; c3; c4; c5 ] ->
      if c1 = c2 + 1 && c2 = c3 + 1 && c3 = c4 + 1 && c4 = c5 + 1 then
        Some (Straight (get_rank c1))
      else None
  | _ -> None

(* checks that cards are all of the same suit. assumes cards is length 5. *)
let check_flush (cards : card list) : hands option =
  match cards with
  | [] -> None
  | c :: _ ->
      if List.for_all (fun x -> x.suit = c.suit) cards then
        match sorted_card_ranks cards with
        | [ c1; c2; c3; c4; c5 ] ->
            Some
              (Flush
                 ( get_rank c1,
                   get_rank c2,
                   get_rank c3,
                   get_rank c4,
                   get_rank c5 ))
        | _ -> None
      else None

(* checks that cards are all of the same suit and have consecutive rank values.
   assumes cards is length 5. *)
let check_straight_flush (cards : card list) : hands option =
  match (check_straight cards, check_flush cards) with
  | Some (Straight r), Some _ -> Some (StraightFlush r)
  | _ -> None

(* creates hashtable card rank and frequency *)
let get_card_freqs (cards : card list) =
  let h = Hashtbl.create 10 in
  List.iter
    (fun c ->
      match Hashtbl.find_opt h c.rank with
      | Some x -> Hashtbl.replace h c.rank (x + 1)
      | None -> Hashtbl.add h c.rank 1)
    cards;
  h

(* determines non-straight/flush/highcard hands*)
let check_kinds (cards : card list) : hands option =
  let card_freqs =
    Hashtbl.fold
      (fun rank freq acc -> (rank, freq) :: acc)
      (get_card_freqs cards) []
  in
  let sorted_card_freqs =
    List.sort
      (fun (r1, f1) (r2, f2) ->
        if f1 <> f2 then compare f2 f1
        else compare (rank_to_value r2) (rank_to_value r1))
      card_freqs
  in
  match sorted_card_freqs with
  | [ (r, 4); (k, 1) ] -> Some (FourOfAKind (r, k))
  | [ (r1, 3); (r2, 2) ] -> Some (FullHouse { three = r1; two = r2 })
  | [ (r, 3); (k1, 1); (k2, 1) ] -> Some (ThreeOfAKind (r, k1, k2))
  | [ (r1, 2); (r2, 2); (k, 1) ] -> Some (TwoPair (r1, r2, k))
  | [ (r, 2); (k1, 1); (k2, 1); (k3, 1) ] -> Some (Pair (r, k1, k2, k3))
  | _ -> None

(* high card *)
let check_high_card (cards : card list) : hands option =
  let card_ranks = sorted_card_ranks cards in
  match card_ranks with
  | [ c1; c2; c3; c4; c5 ] ->
      Some
        (HighCard
           (get_rank c1, get_rank c2, get_rank c3, get_rank c4, get_rank c5))
  | _ -> None

(* returns list of all possible combinations of lists of n cards from cards. so
   when n = 5, should get 21 combinations. *)
let rec combinations n (cards : card list) =
  match (n, cards) with
  | 0, _ -> [ [] ]
  | _, [] -> []
  | k, h :: t ->
      let h_combo = List.map (fun l -> h :: l) (combinations (n - 1) t) in
      let no_h_combo = combinations n t in
      h_combo @ no_h_combo

(* returns highest ranking hand from a list of 5 cards *)
let evaluate_5 (cards : card list) : hands =
  match check_straight_flush cards with
  | Some sf -> sf
  | None -> (
      match check_kinds cards with
      | Some kind -> kind
      | None -> (
          match check_flush cards with
          | Some flush -> flush
          | None -> (
              match check_straight cards with
              | Some straight -> straight
              | None -> (
                  match check_high_card cards with
                  | Some hc -> hc
                  | None -> failwith "error in evaluating hand"))))

(* returns list of all possible combinations of 5 cards created from a given
   list of cards*)
let combos_5 (cards : card list) = combinations 5 cards |> List.map evaluate_5

(* returns numerical ranking corresponding to a given hand *)
let rank_hand = function
  | StraightFlush r -> [ 9; rank_to_value r ]
  | FourOfAKind (r, k) -> [ 8; rank_to_value r; rank_to_value k ]
  | FullHouse { three; two } -> [ 7; rank_to_value three; rank_to_value two ]
  | Flush (r1, r2, r3, r4, r5) ->
      [
        6;
        rank_to_value r1;
        rank_to_value r2;
        rank_to_value r3;
        rank_to_value r4;
        rank_to_value r5;
      ]
  | Straight r -> [ 5; rank_to_value r ]
  | ThreeOfAKind (r, k1, k2) ->
      [ 4; rank_to_value r; rank_to_value k1; rank_to_value k2 ]
  | TwoPair (r1, r2, k) ->
      [ 3; rank_to_value r1; rank_to_value r2; rank_to_value k ]
  | Pair (r, k1, k2, k3) ->
      [
        2; rank_to_value r; rank_to_value k1; rank_to_value k2; rank_to_value k3;
      ]
  | HighCard (c1, c2, c3, c4, c5) ->
      [
        1;
        rank_to_value c1;
        rank_to_value c2;
        rank_to_value c3;
        rank_to_value c4;
        rank_to_value c5;
      ]

(* compares two lists *)
let rec compare_lists lst1 lst2 =
  match (lst1, lst2) with
  | [], [] -> 0
  | x1 :: t1, x2 :: t2 ->
      if x1 <> x2 then compare x1 x2 else compare_lists t1 t2
  | [], _ -> -1
  | _, [] -> 1

(* compares two lists of hands *)
let compare_hands h1 h2 = compare_lists (rank_hand h1) (rank_hand h2)

(* returns best hand out of 7 given cards *)
let evaluator (cards : card list) : hands =
  if List.length cards <> 7 then failwith "requires 7 cards"
  else combos_5 cards |> List.sort (fun h1 h2 -> compare_hands h2 h1) |> List.hd

(* make mli file? *)
