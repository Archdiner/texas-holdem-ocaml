(** Pure helpers shared by the TCP server implementation and unit tests. *)

open Gamestates

(** Human-readable form of a socket address (Unix path or ip:port). *)
val string_of_sockaddr : Unix.sockaddr -> string

(** Accepts [JOIN name] lines or bare names; returns the trimmed player name. *)
val trim_join_prefix : string -> string

(** Splits on whitespace after trimming; drops empty tokens. *)
val split_words : string -> string list

(** Parses [ifconfig]-style lines like ["inet 192.168.1.1 ..."]. *)
val first_ipv4_token : string -> string option

(** Welcome banner for a player waiting in the lobby. *)
val lobby_lines : string -> int -> string list

val ready_lines : string list
val rematch_ready_lines : string list
val continue_lines : string list

(** Compact rank+suit text using Unicode suit symbols. *)
val card_text : card -> string

(** Space-separated [card_text] values, or ["(none)"] for an empty list. *)
val cards_text : card list -> string

val starts_with : string -> string -> bool
val ends_with : string -> string -> bool

(** [drop_prefix prefix s] assumes [starts_with prefix s]. *)
val drop_prefix : string -> string -> string

(** Parses [WINNER Alice wins the hand!]-style broadcast lines. *)
val parse_winner_name : string -> string option

(** Parses [TURN Alice] lines. *)
val parse_turn_seat : string -> string option

(** Parses [ACTION Alice raise 50]-style lines into [(actor, action_text)]. *)
val parse_action_broadcast : string -> (string * string) option

val rank_of_text : string -> rank option
val suit_of_text : string -> suit option

(** Parses a single [rank+suit] token such as [A♥]. *)
val parse_card_token : string -> card option

(** Parses server lines like [A♥ K♠] or the sentinel [(none)]. *)
val parse_cards_text : string -> card list option

(** Multi-line ASCII card art joined with newlines (side-by-side layout). *)
val cards_art : card list -> string

val player_public_text : player -> string
val state_lines : gamestate -> string list
val private_hand_line : player -> string
val find_player : gamestate -> string -> player option
val active_player_names : gamestate -> string list
val players_needed_to_call : gamestate -> string list
val award_pot_to : gamestate -> player -> gamestate
val hand_score : gamestate -> player -> Handevaluator.hands
val pick_showdown_winner : gamestate -> player

(** Forces [Some] from a draw function or raises [Invalid_argument]. *)
val deal_or_fail : ('a -> ('b * 'a) option) -> 'a -> 'b * 'a

val turn_step : card list -> (card list * card list) option
val river_step : card list -> (card list * card list) option
val reset_player_for_hand : player -> player
val rotate_players : 'a list -> 'a list
