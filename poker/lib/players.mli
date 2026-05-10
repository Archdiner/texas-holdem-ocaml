(** [make_player name chips] creates a player record with placeholder hole
    cards.
    callers usually want [chips > 0], we don't enforce it here.

    ends up [InTheHand] with [money_in_pot = 0]. *)
val make_player : string -> int -> Gamestates.player

(** zip players with their two hole cards—lists must line up *)
val set_hole_cards :
  Gamestates.player list ->
  (Gamestates.card * Gamestates.card) list ->
  Gamestates.player list

(** who's still in (not folded) *)
val active_players : Gamestates.gamestate -> Gamestates.player list

(** sb/bb off the front of [players]

    needs at least two humans seated.

    raises [Failure] if the list is too short.

    updates pot + sets [current_bet] to the big blind amount. *)
val post_blinds : Gamestates.gamestate -> Gamestates.gamestate
