(** render a suit as a Unicode symbol (depends on terminal) *)
val str_of_suit : Gamestates.suit -> string

(** short rank label ([Ten] prints like ten) *)
val str_of_rank : Gamestates.rank -> string

(** ansi color wrapper so hearts/diamonds pop *)
val paint_suit : Gamestates.card -> string -> string

(** ascii card as a list of lines *)
val card_lines : Gamestates.card -> string list

(** join [card_lines] with newlines *)
val str_of_card : Gamestates.card -> string

(** print several cards in one row *)
val display_cards : Gamestates.card list -> unit

(** label + single card *)
val draw_card : string -> Gamestates.card -> unit

(** label + many cards *)
val draw_cards : string -> Gamestates.card list -> unit

val draw_flop : Gamestates.card list -> unit
val draw_turn : Gamestates.card -> unit
val draw_river : Gamestates.card -> unit
val str_of_action : Gamestates.action -> string
val str_of_player_state : Gamestates.player_state -> string
val str_of_player_action : Gamestates.player_action -> string
val display_hole_cards : Gamestates.player -> unit
val display_public_cards : Gamestates.gamestate -> unit
val display_players : Gamestates.player list -> unit
val display_game_state : Gamestates.gamestate -> unit

(** parse user typing: fold / check / call / raise N *)
val parse_action : string -> Gamestates.player_action option

(** loop until input parses *)
val prompt_action : unit -> Gamestates.player_action

(** big dump of table state + who's up *)
val display_turn : Gamestates.gamestate -> Gamestates.player -> unit

(** shout who won *)
val win : Gamestates.player -> unit
