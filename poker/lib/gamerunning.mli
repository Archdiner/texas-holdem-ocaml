(** can this person still bet (in the hand and has chips)? *)
val can_act : Gamestates.player -> bool

(** chips needed to catch up to [state.current_bet], never negative *)
val amount_to_call : Gamestates.player -> Gamestates.gamestate -> int

(** fold/check/call/raise as far as rules allow

    [Ok] with fresh state, or [Error] if they're frozen out / illegal move. *)
val apply_player_action :
  Gamestates.player ->
  Gamestates.player_action ->
  Gamestates.gamestate ->
  (Gamestates.gamestate, string) result

(** everyone left who *can* act has matched the current bet *)
val round_done : Gamestates.gamestate -> bool

(** move to the next street—zeros per-player street contributions + current bet
*)
val go_to_next_street :
  Gamestates.gamestate -> Gamestates.action -> Gamestates.gamestate

val action_order : Gamestates.gamestate -> string list
