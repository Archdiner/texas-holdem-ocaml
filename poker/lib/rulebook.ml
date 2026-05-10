(* Offline interactive Texas Hold'em guide for [main.exe guide]. *)

open Rulebook_data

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
