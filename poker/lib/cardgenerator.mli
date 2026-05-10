(** deck is a list—head draws first *)
type deck = Gamestates.card list

(** fresh 52 cards in a boring deterministic order *)
val createDeck : unit -> deck

(** fisher–yates shuffle—pass [seed] when tests need repeatability *)
val shuffle : ?seed:int -> deck -> deck

(** pop one card *)
val draw : deck -> (Gamestates.card * deck) option

(** pop [n] cards in order *)
val drawMany : int -> deck -> (Gamestates.card list * deck) option

(** burn one *)
val burn : deck -> deck option

(** hold'em hole cards: two passes around the table

    [Some] if the shoe still has enough pasteboards *)
val dealHoleCards :
  int -> deck -> ((Gamestates.card * Gamestates.card) list * deck) option

(** burn + flop *)
val dealFlop : deck -> (Gamestates.card list * deck) option

(** burn + turn *)
val dealTurn : deck -> (Gamestates.card * deck) option

(** burn + river *)
val dealRiver : deck -> (Gamestates.card * deck) option
