(** TCP host: accept [player_count] clients, then run matches in a loop.
    After each match (someone answers “no” to another hand), stacks reset to
    [chips] and everyone types [ready] again on the same connections.

    Keep [player_count] between 2–6; stacks/blinds positive.
    [host] must be dotted IPv4 for [Unix.inet_addr_of_string].

    Runs until Ctrl+C in the server terminal or something catastrophic 
    kills the session. *)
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
