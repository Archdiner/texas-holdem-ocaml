(** ANSI styling and banners for the TCP client and offline rulebook. *)

val bold : string -> string
val dim : string -> string
val green : string -> string
val amber : string -> string
val coral : string -> string
val ice : string -> string
val lavender : string -> string
val print_blank : unit -> unit
val print_rule : ?width:int -> unit -> unit
val print_title : string -> unit
val print_subtitle : string -> unit
val print_bullet : string -> unit
val print_kv : string -> string -> unit
val print_game_start : unit -> unit
val print_turn_announce : string -> unit
val print_action_notice : string -> string -> unit
val print_winner_banner : string -> unit
val print_error_line : string -> unit
val print_your_move_panel : to_call:int -> unit
val print_ready_banner : unit -> unit
val print_continue_banner : unit -> unit
val print_prompt_glyphs : unit -> unit
