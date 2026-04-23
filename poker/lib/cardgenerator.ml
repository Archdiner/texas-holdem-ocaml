open Gamestates

type deck = card list

(*set of suits in a deck*)
let allSuits : suit list = [ Heart; Spade; Diamond; Club ]

(*set of ranks in a deck*)
let allRanks : rank list =
  [
    Ace; Two; Three; Four; Five; Six; Seven; Eight; Nine; Ten; Jack; Queen; King;
  ]

(*takes a new ordered 52 card deck*)
let createDeck () : deck =
  List.flatten
    (List.map
       (fun suit -> List.map (fun rank -> { suit; rank }) allRanks)
       allSuits)

(*randomizes deck order, seed (optional) helpful to test specific scenarios*)
let shuffle ?seed (cards : deck) : deck =
  (match seed with
  | Some s -> Random.init s
  | None -> Random.self_init ());
  let arr = Array.of_list cards in
  for i = Array.length arr - 1 downto 1 do
    let j = Random.int (i + 1) in
    let tmp = arr.(i) in
    arr.(i) <- arr.(j);
    arr.(j) <- tmp
  done;
  Array.to_list arr

(*draws one card from top of deck*)
let draw (cards : deck) : (card * deck) option =
  match cards with
  | [] -> None
  | c :: rest -> Some (c, rest)

(*draws n cards from top of deck, preserves draw order*)
let drawMany (n : int) (cards : deck) : (card list * deck) option =
  if n < 0 then invalid_arg "cannot draw negative cards."
  else
    (*draws cards until n cards drawn, or run out of deck*)
    let rec drawLoop remaining currentDeck acc =
      if remaining = 0 then Some (List.rev acc, currentDeck)
      else
        match draw currentDeck with
        | None -> None
        | Some (c, rest) -> drawLoop (remaining - 1) rest (c :: acc)
    in
    drawLoop n cards []

(*burns top card + returns the remaining deck*)
let burn (cards : deck) : deck option =
  match draw cards with
  | None -> None
  | Some (_, rest) -> Some rest

(*deals two private cards per player in Texas Hold'em dealing order*)
let dealHoleCards numPlayers cards =
  match drawMany numPlayers cards with
  | Some (r1, afterR1) -> (
      match drawMany numPlayers afterR1 with
      | Some (r2, rest) -> Some (List.combine r1 r2, rest)
      | None -> None)
  | None -> None

(*burns top card + deals 3 card flop*)
let dealFlop (cards : deck) : (card list * deck) option =
  match burn cards with
  | None -> None
  | Some afterBurn -> drawMany 3 afterBurn

(*burns top card + deals the turn*)
let dealTurn (cards : deck) : (card * deck) option =
  match burn cards with
  | None -> None
  | Some afterBurn -> draw afterBurn

(*burns top card + deals the river*)
let dealRiver (cards : deck) : (card * deck) option = dealTurn cards
