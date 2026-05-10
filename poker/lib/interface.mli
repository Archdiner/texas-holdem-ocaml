(** [str_of_suit suit] is the one-character display symbol for [suit]. For
    example, [str_of_suit Heart] is ["♥"]. *)
val str_of_suit : Gamestates.suit -> string

(** [str_of_rank rank] is the short display label for [rank]. For example,
    [str_of_rank Ace] is ["A"] and [str_of_rank Ten] is ["10"]. *)
val str_of_rank : Gamestates.rank -> string

(** [paint_suit card text] wraps [text] in ANSI color codes based on
    [card.suit]. Hearts and diamond are red; spades and clubs are black. The
    returned string includes a trailing ANSI reset code. *)
val paint_suit : Gamestates.card -> string -> string

(** [card_lines card] is a seven-line ASCII-art representation of [card]. The
    rank appears in the upper-left and lower-right corners, and the suit appears
    in the center. The suit/rank text is colorized with [paint_suit]. *)
val card_lines : Gamestates.card -> string list

(** [str_of_card card] is [card_lines card] joined with neline characters. *)
val str_of_card : Gamestates.card -> string

(** [display_cards cards] prints [cards] side by side to standard output. If
    [cards] is empty, it prints ["(none)"]. *)
val display_cards : Gamestates.card list -> unit

(** [draw_card label card] prints a blank line, [label], then [card] as ASCII
    representation. *)
val draw_card : string -> Gamestates.card -> unit

(** [draw_cards label cards] prints a blank line, [label], then [cards] side by
    side using [display_cards]. *)
val draw_cards : string -> Gamestates.card list -> unit

(** [draw_flop cards] prints [cards] with the label ["flop:"]. *)
val draw_flop : Gamestates.card list -> unit

(** [draw_turn card] prints [card] with the label ["turn:"]. *)
val draw_turn : Gamestates.card -> unit

(** [draw_river card] prints [card] with the label ["river:"]. *)
val draw_river : Gamestates.card -> unit

(** [str_of_action action] is the display name of a betting street: ["Preflop"],
    ["Flop"], ["Turn"], or ["River"]. *)
val str_of_action : Gamestates.action -> string

(** [str_of_player_state state] is ["Folded"] for [Folded] and ["In hand"] for
    [InTheHand]. *)
val str_of_player_state : Gamestates.player_state -> string

(** [str_of_player_action action] is the command-style display text for
    [action], such as ["fold"], ["check"], ["call"], or ["raise 50"]. *)
val str_of_player_action : Gamestates.player_action -> string

(** [display_hole_cards player] prins ["Your hand:"] followed by the player's
    two hole cards as ASCII representation. *)
val display_hole_cards : Gamestates.player -> unit

(** [display_public_cards state] prints ["Public cards:"] followed by the
    community cards in [state]. If there are no public cards, it prints
    ["(none)"]. *)
val display_public_cards : Gamestates.gamestate -> unit

(** [display_players players] prints a ["Players:"] section. Each player is
    printed on a line of the form:
    - NAME | chips: CHIPS | in pot: MONEY_IN_POT | STATE *)
val display_players : Gamestates.player list -> unit

(** [display_game_state state] prints a table summary to standard output,
    including the current street, pot, current bet, pulic cards, and player
    summaries. The output is headed by ["Texas Hold'em"]. *)
val display_game_state : Gamestates.gamestate -> unit

(** [parse_action input] parses user input into a player action. Accepted inputs
    are case-insensitive and may have surrounding whitespace: ["fold"],
    ["check"], ["call"], and ["raise N"] where [N] is a positive integer.
    Returns [None] for malformed input or nonpositive raise amounts. *)
val parse_action : string -> Gamestates.player_action option

(** [prompt_action ()] repeatedly prits: Available actions: fold, check, call,
    raise [amount]. It reads from standard input until [parse_action] succeeds.
    Invalid input causes this message to be printed: Invalid action. Try
    examples like: fold, call, check, raise 50 *)
val prompt_action : unit -> Gamestates.player_action

(** [display_turn state player] prints [state] with [display_game_state], then
    prints: It is NAME's turn. followed by [player]'s hole cards. *)
val display_turn : Gamestates.gamestate -> Gamestates.player -> unit

(** [win player] prints a winner line: NAME wins the hand!*)
val win : Gamestates.player -> unit
