(* Offline interactive Texas Hold'em guide for [main.exe guide]. *)

include (struct
  open Gamestates

  (* ----- terminal navigation (arrow keys) ----- *)

let section_count = 7

let titles =
  [|
    "What is this game?";
    "Order of play";
    "Blinds & chips";
    "Your choices each turn";
    "Winning hands";
    "Server & client";
    "What the card pictures look like";
  |]

let clear_screen () =
  print_string "\027[2J\027[H";
  flush stdout

let read_byte () =
  let b = Bytes.create 1 in
  match Unix.read Unix.stdin b 0 1 with
  | 0 -> raise End_of_file
  | _ -> Bytes.get b 0

let with_raw_stdin f =
  let fd = Unix.stdin in
  let saved = Unix.tcgetattr fd in
  let raw =
    {
      saved with
      Unix.c_icanon = false;
      Unix.c_echo = false;
      Unix.c_isig = false;
      Unix.c_vmin = 1;
      Unix.c_vtime = 0;
    }
  in
  Unix.tcsetattr fd Unix.TCSANOW raw;
  Fun.protect ~finally:(fun () -> Unix.tcsetattr fd Unix.TCSADRAIN saved) f

(* Arrow keys and letter fallbacks; unknown keys are ignored. *)
let rec read_nav_key () =
  match read_byte () with
  | '\027' -> (
      match read_byte () with
      | '[' -> (
          match read_byte () with
          | 'A' | 'D' -> `Prev (* up / left *)
          | 'B' | 'C' -> `Next (* down / right *)
          | _ -> read_nav_key ())
      | 'O' -> (
          (* some terminals: ESC O A *)
          match read_byte () with
          | 'A' | 'D' -> `Prev
          | 'B' | 'C' -> `Next
          | _ -> read_nav_key ())
      | _ -> read_nav_key ())
  | 'q' | 'Q' | '\003' (* Ctrl+C as byte when ISIG off *) -> `Quit
  | 'p' | 'P' -> `Prev
  | 'n' | 'N' -> `Next
  | '\r' | '\n' -> `Next
  | '\004' -> `Quit
  | _ -> read_nav_key ()

let sample_hole () =
  ({ rank = Ace; suit = Heart }, { rank = Ace; suit = Diamond })

let sample_flop () =
  [
    { rank = King; suit = Spade };
    { rank = Nine; suit = Heart };
    { rank = Seven; suit = Club };
  ]

let section_intro =
  [
    "If you have never played poker: think of it as a turn-taking game with";
    "pretend money (chips). Everyone starts with the same number of chips.";
    "";
    "Each HAND is a mini-contest. All bets from that hand go into one pile in";
    "the middle called the POT. Whoever wins the hand takes the whole pot.";
    "";
    "You never show your cards to opponents unless the hand goes all the way to";
    "the end (showdown). Instead you get:";
    "  • two PRIVATE cards only you see — your HOLE CARDS;";
    "  • later, up to five SHARED cards in the middle everyone can use — the";
    "    BOARD.";
    "";
    "When the dust settles, each remaining player makes the best five-card hand";
    "they can, using ANY mix of private + shared cards (you do not have to use";
    "both hole cards). Best hand wins the pot.";
    "";
    "You can also win without the best cards: if everyone else QUITS the hand";
    "(folds), you win the pot alone and keep your cards hidden.";
  ]

let section_flow =
  [
    "One hand, step by step (names sound weird — they are just poker slang):";
    "";
    "START — Two players pay small forced bets (blinds) so the pot is not \
     empty.";
    "Then everyone gets two secret hole cards.";
    "";
    "PREFLOP — First betting round while only hole cards exist. Going around";
    "the table, each player either folds, matches the bet (call), or increases";
    "it (raise). Betting stops when anyone who stayed in has matched the same";
    "amount for this round.";
    "";
    "FLOP — Three shared cards appear on the board. Another betting round.";
    "";
    "TURN — One more shared card. Another betting round.";
    "";
    "RIVER — The fifth and last shared card. Final betting round.";
    "";
    "SHOWDOWN — If two or more players are still in after that, cards are";
    "compared; strongest poker hand wins the pot. If only one person is left";
    "because everyone else folded earlier, that person wins automatically.";
    "";
    "Our game follows this order; small rule details may differ from a casino,";
    "but the flow is the same idea.";
  ]

let section_blinds =
  [
    "Why force two people to bet before cards? So there is always something in";
    "the pot worth fighting over — otherwise everyone could wait forever.";
    "";
    "SMALL BLIND and BIG BLIND are two mandatory bets (the big one is larger,";
    "usually double the small). Who pays rotates each hand so it is fair.";
    "";
    "Your CHIP count is how much money you have left to play with. When you";
    "bet during a round, chips move toward the pot on screen as \"in pot\" for";
    "that betting round; after the round ends, those amounts are cleared before";
    "the next shared cards — think of it as bookkeeping per round, not losing";
    "your chips twice.";
    "";
    "In this project the computer posts blinds for you using the game's small";
    "blind setting; you mainly decide fold / check / call / raise during play.";
  ]

let section_actions =
  [
    "When it is YOUR MOVE you choose ONE of these (plain English first):";
    "";
    "FOLD — \"I give up this hand.\" You lose anything you already put in this";
    "hand, but you stop paying. You cannot win the pot.";
    "";
    "CHECK — \"I stay in but I do not add chips.\" Only allowed when nobody has";
    "bet more than you this round — there is \"nothing to call.\"";
    "";
    "CALL — \"I match the current bet to stay in.\" Pay exactly enough chips so";
    "your contribution for this round equals everyone else's.";
    "";
    "RAISE <number> — \"I match the bet AND add extra chips.\" That raises the";
    "price for anyone who wants to stay in. Example: raise 50 means you pay";
    "what you owe plus 50 more on top.";
    "";
    "Typical beginner mistake: trying to CHECK when someone already bet — you";
    "must CALL or FOLD (or RAISE) instead.";
  ]

let section_rankings =
  [
    "At showdown we compare hands. You always use exactly five cards — your";
    "seven candidates are your two hole cards plus five board cards; pick the";
    "best five.";
    "";
    "From strongest to weakest category (within one category, tie-breakers use";
    "card ranks — higher beats lower):";
    "";
    "  Straight flush — five cards in a row, same suit.";
    "  Four of a kind — four cards share one rank.";
    "  Full house — three of one rank plus a pair of another.";
    "  Flush — any five cards same suit, not necessarily in order.";
    "  Straight — five cards in a row, mixed suits OK.";
    "  Three of a kind — three of one rank.";
    "  Two pair — two different pairs.";
    "  One pair — a single pair.";
    "  High card — none of the above; best single cards decide.";
    "";
    "Real casinos use detailed tie rules; our program uses standard Hold'em";
    "logic to pick the winner automatically.";
  ]

let section_client =
  [
    "This course project runs as SERVER + CLIENT terminals talking over TCP.";
    "";
    "One machine starts the server (example from the poker folder):";
    "  dune exec bin/main.exe server [host] port players chips small_blind";
    "";
    "Each player opens a client:";
    "  dune exec bin/main.exe client host port YourName";
    "";
    "When you see YOUR MOVE, type exactly one command (sent to the server):";
    "  fold    check    call    raise <number>";
    "Shortcuts:  f    k    c    r <number>";
    "";
    "Everyone sees the board and who acted; only you see your hole cards.";
    "Open this guide anytime in another terminal:";
    "  dune exec bin/main.exe guide";
  ]

let print_paragraph lines = List.iter print_endline lines

let print_sample_cards_section () =
  print_endline "  Below: two PRIVATE cards only you would see in play.";
  let c1, c2 = sample_hole () in
  print_newline ();
  Interface.display_cards [ c1; c2 ];
  print_newline ();
  print_endline "  Below: three SHARED board cards after the flop.";
  Interface.display_cards (sample_flop ());
  print_newline ()

let render_section idx =
  clear_screen ();
  Clientui.print_title "Texas Hold'em — Rulebook";
  Printf.printf "  %s\n\n"
    (Clientui.dim (Printf.sprintf "Section %d / %d" (idx + 1) section_count));
  Clientui.print_subtitle titles.(idx);
  Clientui.print_rule ();
  print_newline ();
  (match idx with
  | 0 -> print_paragraph section_intro
  | 1 -> print_paragraph section_flow
  | 2 -> print_paragraph section_blinds
  | 3 -> print_paragraph section_actions
  | 4 -> print_paragraph section_rankings
  | 5 -> print_paragraph section_client
  | 6 -> print_sample_cards_section ()
  | _ -> ());
  print_newline ();
  Clientui.print_rule ();
  print_endline
    (Clientui.dim
       "  Keys: Left / Up = previous section   Right / Down / Enter = next");
  print_endline
    (Clientui.dim "        P / N = previous / next   Q or Ctrl+C = quit");
  flush stdout

let rec viewer_loop idx =
  render_section idx;
  match read_nav_key () with
  | `Quit ->
      clear_screen ();
      print_endline "Good luck at the tables.";
      flush stdout
  | `Prev -> viewer_loop ((idx - 1 + section_count) mod section_count)
  | `Next -> viewer_loop ((idx + 1) mod section_count)

(* Numbered menu when stdin is not an interactive terminal (or Unix tty API
   fails). *)
let rec legacy_menu () =
  clear_screen ();
  Clientui.print_title "Texas Hold'em — Rulebook";
  print_endline "  (Arrow keys unavailable here — type a number.)";
  Clientui.print_rule ();
  print_endline "  1  What is this game? (start here)";
  print_endline "  2  Order of play: deal, rounds, showdown";
  print_endline "  3  Blinds & chips (the starting bets)";
  print_endline "  4  Your choices each turn: fold / check / call / raise";
  print_endline "  5  Winning hands explained (what beats what)";
  print_endline "  6  How to run this project's server & client";
  print_endline "  7  What the card pictures look like";
  print_endline "  q  Quit";
  Clientui.print_rule ();
  Clientui.print_prompt_glyphs ();
  match read_line () |> String.trim |> String.lowercase_ascii with
  | "1" ->
      render_section 0;
      legacy_pause ()
  | "2" ->
      render_section 1;
      legacy_pause ()
  | "3" ->
      render_section 2;
      legacy_pause ()
  | "4" ->
      render_section 3;
      legacy_pause ()
  | "5" ->
      render_section 4;
      legacy_pause ()
  | "6" ->
      render_section 5;
      legacy_pause ()
  | "7" ->
      render_section 6;
      legacy_pause ()
  | "q" | "quit" | "exit" -> print_endline "Good luck at the tables."
  | _ ->
      print_endline "Unknown choice — try 1-7 or q.";
      legacy_pause ()

and legacy_pause () =
  print_endline "";
  print_endline (Clientui.dim "  Press Enter to return to the menu...");
  Clientui.print_prompt_glyphs ();
  ignore (read_line ());
  legacy_menu ()

let run_arrow_viewer () =
  if not (Unix.isatty Unix.stdin) then legacy_menu ()
  else
    try with_raw_stdin (fun () -> viewer_loop 0)
    with Invalid_argument _ ->
      (* Windows or unsupported tty *)
      legacy_menu ()

let run () = try run_arrow_viewer () with End_of_file -> print_newline ()
end : sig
  val run : unit -> unit
end)
