(** tcp host process: wait for enough clients, run hands in a loop

    keep [player_count] between 2–6, stacks/blinds positive.

    [host] needs to be dotted ipv4 we can feed to [Unix.inet_addr_of_string].

    returns when folks quit or something catastrophic kills the session. *)
val run_server :
  ?host:string ->
  ?port:int ->
  ?player_count:int ->
  ?chips:int ->
  ?small_blind:int ->
  unit ->
  unit

(** connect from another terminal—same host string rules as the server *)
val run_client : ?host:string -> ?port:int -> string -> unit
