open Gamestates
open Server_helpers

type client_conn = {
  name : string;
  input : Lwt_io.input_channel;
  output : Lwt_io.output_channel;
}

let local_ipv4_addresses () =
  let input = Unix.open_process_in "ifconfig" in
  let rec read acc =
    match input_line input with
    | line -> (
        match first_ipv4_token line with
        | Some ip when ip <> "127.0.0.1" -> read (ip :: acc)
        | _ -> read acc)
    | exception End_of_file ->
        ignore (Unix.close_process_in input);
        List.rev acc
  in
  read []

let server_help_lines port =
  let wifi_ips = local_ipv4_addresses () in
  [
    "----------------------------------------";
    "How to connect:";
    Printf.sprintf
      "  Same computer: dune exec --root . bin/main.exe client 127.0.0.1 %d \
       YourName"
      port;
  ]
  @ List.map
      (fun ip ->
        Printf.sprintf
          "  Same WiFi:     dune exec --root . bin/main.exe client %s %d \
           TheirName"
          ip port)
      wifi_ips
  @ [
      (if wifi_ips = [] then
         "  Same WiFi:     No WiFi IP found. Try: ifconfig | grep \"inet[^6]\""
       else "Give one of the Same WiFi commands to your partner.");
      "----------------------------------------";
    ]

let send conn msg = Lwt_io.write_line conn.output msg
let send_many conn lines = Lwt_list.iter_s (fun line -> send conn line) lines
let broadcast clients msg = Lwt_list.iter_s (fun conn -> send conn msg) clients

let broadcast_many clients lines =
  Lwt_list.iter_s (fun line -> broadcast clients line) lines

let display_card_group label cards =
  Lwt_io.printl ("\n" ^ label ^ "\n" ^ cards_art cards)

let display_client_line ~pending_to_call line =
  if line = "YOUR_TURN" || line = "READY_PROMPT" || line = "CONTINUE_PROMPT"
  then Lwt.return_unit
  else if starts_with "TURN_INFO " line then (
    let raw = drop_prefix "TURN_INFO " line |> String.trim in
    (match int_of_string_opt raw with
    | Some n -> pending_to_call := Some n
    | None -> ());
    Lwt.return_unit)
  else if line = "GAME_START" then (
    Clientui.print_game_start ();
    Lwt.return_unit)
  else if line = "Hand complete." then (
    print_newline ();
    Lwt_io.printl (Clientui.dim ("  " ^ line)))
  else if starts_with "WINNER " line then
    match parse_winner_name line with
    | Some name ->
        Clientui.print_winner_banner name;
        Lwt.return_unit
    | None -> Lwt_io.printl line
  else if starts_with "TURN " line then
    match parse_turn_seat line with
    | Some name ->
        Clientui.print_turn_announce name;
        Lwt.return_unit
    | None -> Lwt_io.printl line
  else if starts_with "ACTION " line then
    match parse_action_broadcast line with
    | Some (actor, action_text) ->
        Clientui.print_action_notice actor action_text;
        Lwt.return_unit
    | None -> Lwt_io.printl line
  else if starts_with "ERROR " line then (
    Clientui.print_error_line (drop_prefix "ERROR " line);
    Lwt.return_unit)
  else if String.trim line = "Texas Hold'em Poker" then (
    Clientui.print_title "Texas Hold'em — Lobby";
    Lwt.return_unit)
  else if starts_with "Available actions:" line then Lwt.return_unit
  else if starts_with "Your hand: " line then
    let text = drop_prefix "Your hand: " line in
    match parse_cards_text text with
    | Some cards -> display_card_group "Your hand:" cards
    | None -> Lwt_io.printl line
  else if starts_with "BOARD " line then
    match String.split_on_char ':' line with
    | label :: rest -> (
        let text = String.concat ":" rest |> String.trim in
        match parse_cards_text text with
        | Some cards -> display_card_group (label ^ ":") cards
        | None -> Lwt_io.printl line)
    | _ -> Lwt_io.printl line
  else Lwt_io.printl line

let find_client (clients : client_conn list) name =
  List.find_opt (fun c -> c.name = name) clients

let rec read_legal_action ?(show_context = true) conn player state =
  let to_call = Gamerunning.amount_to_call player state in
  let prompt =
    if to_call = 0 then "Available actions: check, raise [amount], fold"
    else
      Printf.sprintf
        "Available actions: call, raise [amount], fold. Amount to call: %d"
        to_call
  in
  let%lwt () =
    if show_context then
      let%lwt () = send_many conn (state_lines state) in
      send conn (private_hand_line player)
    else Lwt.return_unit
  in
  let%lwt () = send conn prompt in
  let%lwt () = send conn (Printf.sprintf "TURN_INFO %d" to_call) in
  let%lwt () = send conn "YOUR_TURN" in
  let%lwt line = Lwt_io.read_line conn.input in
  let line = String.trim line in
  let action_text =
    let prefix = "ACTION " in
    let prefix_len = String.length prefix in
    if String.length line >= prefix_len && String.sub line 0 prefix_len = prefix
    then String.sub line prefix_len (String.length line - prefix_len)
    else line
  in
  match Interface.parse_action action_text with
  | None ->
      let%lwt () =
        send conn
          "ERROR Could not understand that action. Try fold (f), check (k), \
           call (c), raise 50 (r 50)."
      in
      read_legal_action ~show_context:false conn player state
  | Some action -> (
      match Gamerunning.apply_player_action player action state with
      | Ok state -> Lwt.return (action, state)
      | Error msg ->
          let%lwt () = send conn ("ERROR " ^ msg) in
          read_legal_action ~show_context:false conn player state)

let rec betting_round clients state queue =
  match Players.active_players state with
  | [] ->
      let%lwt () =
        broadcast clients
          "ERROR Internal error: no active players remain during betting."
      in
      Lwt.fail (Failure "no active players during betting")
  | [ winner ] -> Lwt.return (award_pot_to state winner, Some winner)
  | _ -> (
      match queue with
      | [] ->
          if Gamerunning.round_done state then Lwt.return (state, None)
          else betting_round clients state (players_needed_to_call state)
      | name :: rest -> (
          match (find_player state name, find_client clients name) with
          | Some player, Some conn when Gamerunning.can_act player ->
              let%lwt () =
                broadcast clients (Printf.sprintf "TURN %s" player.name)
              in
              let old_bet = state.current_bet in
              let%lwt action, state' = read_legal_action conn player state in
              let%lwt () =
                broadcast clients
                  (Printf.sprintf "ACTION %s %s" player.name
                     (Interface.str_of_player_action action))
              in
              let next_queue =
                if state'.current_bet > old_bet then
                  active_player_names state'
                  |> List.filter (fun player_name -> player_name <> name)
                else rest
              in
              betting_round clients state' next_queue
          | _ -> betting_round clients state rest))

let rec wait_for_ready conn =
  let%lwt line = Lwt_io.read_line conn.input in
  if String.lowercase_ascii (String.trim line) = "ready" then
    send conn "Ready confirmed."
  else
    let%lwt () = send conn "Please type ready when you are ready to begin." in
    let%lwt () = send conn "READY_PROMPT" in
    wait_for_ready conn

let wait_for_all_ready ~intro_lines clients =
  let%lwt () = broadcast_many clients intro_lines in
  let%lwt () = Lwt_list.iter_p wait_for_ready clients in
  broadcast clients "All players are ready. Starting hand."

let rec wait_for_continue conn =
  let%lwt line = Lwt_io.read_line conn.input in
  match String.lowercase_ascii (String.trim line) with
  | "yes" | "y" ->
      let%lwt () = send conn "Your yes was recorded." in
      Lwt.return true
  | "no" | "n" ->
      let%lwt () = send conn "You chose to stop after this hand." in
      Lwt.return false
  | _ ->
      let%lwt () = send conn "Please type yes or no." in
      let%lwt () = send conn "CONTINUE_PROMPT" in
      wait_for_continue conn

let ask_continue clients =
  let%lwt () = broadcast_many clients continue_lines in
  let%lwt choices = Lwt_list.map_p wait_for_continue clients in
  Lwt.return (List.for_all Fun.id choices)

let run_hand clients players small_blind =
  let players = List.map reset_player_for_hand players in
  let deck = Cardgenerator.createDeck () |> Cardgenerator.shuffle in
  let%lwt holes, deck =
    match Cardgenerator.dealHoleCards (List.length players) deck with
    | Some pair -> Lwt.return pair
    | None ->
        let%lwt () =
          broadcast clients
            "ERROR Could not deal hole cards (unexpected deck state)."
        in
        Lwt.fail (Failure "could not deal hole cards")
  in
  let state =
    {
      players = Players.set_hole_cards players holes;
      pot = 0;
      action = Preflop;
      public_cards = [];
      small_blind;
      current_bet = 0;
      dealer_index = 0;
    }
    |> Players.post_blinds
  in
  let%lwt () = broadcast clients "GAME_START" in
  let%lwt state, winner =
    betting_round clients state (Gamerunning.action_order state)
  in
  let streets =
    [ (Flop, Cardgenerator.dealFlop); (Turn, turn_step); (River, river_step) ]
  in
  let%lwt state, _deck, winner =
    Lwt_list.fold_left_s
      (fun (state, deck, winner) (street, deal) ->
        match winner with
        | Some _ -> Lwt.return (state, deck, winner)
        | None ->
            if state.pot = 0 || List.length (Players.active_players state) <= 1
            then Lwt.return (state, deck, winner)
            else
              let cards, deck' = deal_or_fail deal deck in
              let state =
                {
                  (Gamerunning.go_to_next_street state street) with
                  public_cards = state.public_cards @ cards;
                }
              in
              let%lwt () =
                broadcast clients
                  (Printf.sprintf "BOARD %s: %s"
                     (Interface.str_of_action street)
                     (cards_text state.public_cards))
              in
              let%lwt state, winner =
                betting_round clients state (active_player_names state)
              in
              Lwt.return (state, deck', winner))
      (state, deck, winner) streets
  in
  let state, winner =
    match winner with
    | Some winner -> (state, winner)
    | None ->
        let winner = pick_showdown_winner state in
        (award_pot_to state winner, winner)
  in
  let%lwt () =
    broadcast clients (Printf.sprintf "WINNER %s wins the hand!" winner.name)
  in
  let%lwt () = broadcast_many clients (state_lines state) in
  let%lwt () = broadcast clients "Hand complete." in
  Lwt.return state.players

let rec run_session clients players small_blind =
  let active_players = List.filter (fun p -> p.chips > 0) players in
  match active_players with
  | [] ->
      let%lwt () =
        broadcast clients "No players with chips remaining. Game over."
      in
      Lwt.return_unit
  | [ winner ] ->
      let%lwt () =
        broadcast clients
          (Printf.sprintf "WINNER %s wins the match!" winner.name)
      in
      Lwt.return_unit
  | _ ->
      let%lwt players = run_hand clients active_players small_blind in
      let%lwt continue = ask_continue clients in
      if continue then
        let%lwt () =
          broadcast clients "All players chose yes. Starting next hand."
        in
        run_session clients (rotate_players players) small_blind
      else
        let%lwt () =
          broadcast clients "At least one player chose no, this match is over."
        in
        Lwt.return_unit

let run_server ?(host = "0.0.0.0") ?(port = 5000) ?(player_count = 2)
    ?(chips = 1000) ?(small_blind = 10) () =
  let clients = ref [] in
  let server_address = Unix.ADDR_INET (Unix.inet_addr_of_string host, port) in
  let client_handler client_socket_address (client_in, client_out) =
    let%lwt join_line = Lwt_io.read_line client_in in
    let name = trim_join_prefix join_line in
    if name = "" then Lwt_io.write_line client_out "ERROR Empty player name"
    else if List.exists (fun c -> c.name = name) !clients then
      Lwt_io.write_line client_out "ERROR Name already taken"
    else if List.length !clients >= player_count then
      Lwt_io.write_line client_out "ERROR Game is full"
    else
      let conn = { name; input = client_in; output = client_out } in
      clients := !clients @ [ conn ];
      let%lwt () =
        Lwt_io.printlf "Player %s connected from %s." name
          (string_of_sockaddr client_socket_address)
      in
      let%lwt () = send_many conn (lobby_lines name player_count) in
      let never_resolved, _resolver = Lwt.wait () in
      never_resolved
  in
  let server () =
    let%lwt _running_server =
      Lwt_io.establish_server_with_client_address server_address client_handler
    in
    let%lwt () =
      Lwt_io.printlf "Poker server listening on %s:%d. Waiting for %d players."
        host port player_count
    in
    let%lwt () = Lwt_list.iter_s Lwt_io.printl (server_help_lines port) in
    let rec wait_for_players () =
      if List.length !clients >= player_count then Lwt.return_unit
      else
        let%lwt () = Lwt_unix.sleep 0.1 in
        wait_for_players ()
    in
    let%lwt () = wait_for_players () in
    let game_clients = !clients in
    let rec match_loop ~first_match =
      let intro = if first_match then ready_lines else rematch_ready_lines in
      let%lwt () = wait_for_all_ready ~intro_lines:intro game_clients in
      let players =
        List.map (fun conn -> Players.make_player conn.name chips) game_clients
      in
      let%lwt () = run_session game_clients players small_blind in
      match_loop ~first_match:false
    in
    let%lwt () =
      Lwt_io.printl
        "Tip: press Ctrl+C here to stop the server (clients will disconnect)."
    in
    Lwt.catch
      (fun () -> match_loop ~first_match:true)
      (function
        | End_of_file ->
            Lwt_io.eprintl
              "A client disconnected (connection closed). Restart the server \
               for a new table."
        | exn -> Lwt.fail exn)
  in
  Lwt_main.run (server ())

let run_client ?(host = "127.0.0.1") ?(port = 5000) name =
  let server_address = Unix.ADDR_INET (Unix.inet_addr_of_string host, port) in
  let client () =
    let pending_to_call = ref None in
    let%lwt server_in, server_out = Lwt_io.open_connection server_address in
    let%lwt () = Lwt_io.write_line server_out ("JOIN " ^ name) in
    let rec listen () =
      let%lwt line = Lwt_io.read_line server_in in
      let%lwt () = display_client_line ~pending_to_call line in
      if line = "YOUR_TURN" then (
        let to_call = Option.value ~default:0 !pending_to_call in
        pending_to_call := None;
        Clientui.print_your_move_panel ~to_call;
        Clientui.print_prompt_glyphs ();
        let%lwt action = Lwt_io.read_line Lwt_io.stdin in
        let%lwt () = Lwt_io.write_line server_out ("ACTION " ^ action) in
        listen ())
      else if line = "READY_PROMPT" then (
        Clientui.print_ready_banner ();
        Clientui.print_prompt_glyphs ();
        let%lwt ready = Lwt_io.read_line Lwt_io.stdin in
        let%lwt () = Lwt_io.write_line server_out ready in
        listen ())
      else if line = "CONTINUE_PROMPT" then (
        Clientui.print_continue_banner ();
        Clientui.print_prompt_glyphs ();
        let%lwt answer = Lwt_io.read_line Lwt_io.stdin in
        let%lwt () = Lwt_io.write_line server_out answer in
        listen ())
      else if line = "SESSION_OVER" then Lwt.return_unit
      else listen ()
    in
    Lwt.catch listen (function
      | End_of_file -> Lwt_io.printl "Disconnected from server."
      | exn -> Lwt.fail exn)
  in
  Lwt_main.run (client ())
