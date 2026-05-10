(** Static tutorial copy for [Rulebook.run]. *)

open Gamestates

val section_count : int
val titles : string array
val section_intro : string list
val section_flow : string list
val section_blinds : string list
val section_actions : string list
val section_rankings : string list
val section_client : string list
val sample_hole : unit -> card * card
val sample_flop : unit -> card list
