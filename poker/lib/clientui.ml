(* Terminal styling for the multiplayer client and offline guide. *)

include (struct
  let esc codes = "\027[" ^ codes ^ "m"
  let reset = esc "0"
  let bold s = esc "1" ^ s ^ reset
  let dim s = esc "2" ^ s ^ reset
  let fg r g b s = esc (Printf.sprintf "38;2;%d;%d;%d" r g b) ^ s ^ reset
  let stylize s ~r ~g ~b = fg r g b s
  let green s = stylize s ~r:120 ~g:200 ~b:140
  let amber s = stylize s ~r:230 ~g:190 ~b:90
  let coral s = stylize s ~r:240 ~g:140 ~b:120
  let ice s = stylize s ~r:150 ~g:200 ~b:230
  let lavender s = stylize s ~r:190 ~g:170 ~b:230

  let hr ?(ch = '=') width =
    let b = Buffer.create width in
    for _ = 1 to width do
      Buffer.add_char b ch
    done;
    Buffer.contents b

  let print_blank () = print_newline ()
  let print_rule ?(width = 62) () = print_endline (dim ("  " ^ hr ~ch:'-' width))

  let print_title text =
    print_blank ();
    print_endline (ice ("  " ^ hr ~ch:'=' 62));
    Printf.printf "  %s\n" (bold (ice text));
    print_endline (ice ("  " ^ hr ~ch:'=' 62))

  let print_subtitle text = print_endline (amber ("  >> " ^ text))
  let print_bullet text = Printf.printf "  %s %s\n" (dim "*") text
  let print_kv label value = Printf.printf "  %s %s\n" (dim (label ^ ":")) value

  let print_game_start () =
    print_blank ();
    print_endline (green ("  " ^ hr ~ch:'#' 62));
    print_endline (green ("  " ^ bold "NEW HAND"));
    print_endline (green ("  " ^ hr ~ch:'#' 62))

  let print_turn_announce name =
    print_blank ();
    Printf.printf "  %s %s\n" (dim "Seat") (bold (coral name))

  let print_action_notice actor action_text =
    Printf.printf "  %s %s %s\n" (dim "->") (bold actor) (dim action_text)

  let print_winner_banner name =
    print_blank ();
    print_endline (green ("  " ^ hr 62));
    Printf.printf "  %s\n" (bold (green ("WINNER: " ^ name)));
    print_endline (green ("  " ^ hr 62))

  let print_error_line msg = Printf.eprintf "  %s %s\n" (bold (coral "!!")) msg

  let print_your_move_panel ~to_call =
    print_blank ();
    print_endline (lavender ("  " ^ hr ~ch:'.' 62));
    print_endline (bold (lavender "  YOUR MOVE"));
    if to_call = 0 then
      print_endline (dim "  No bet to call -- check, raise <chips>, or fold.")
    else
      Printf.printf "%s\n"
        (dim
           (Printf.sprintf
              "  Facing a bet -- call (%d chips), raise <extra>, or fold." to_call));
    print_endline
      (dim
         "  Commands: check | call | fold | raise <n>   shortcuts: k | c | f | \
          r <n>");
    print_endline (lavender ("  " ^ hr ~ch:'.' 62))

  let print_ready_banner () =
    print_blank ();
    print_endline (amber ("  " ^ hr ~ch:'-' 62));
    print_endline (bold (amber "  TABLE READY"));
    print_endline
      (dim "  Everyone connected -- type ready when you want to deal.");
    print_endline (amber ("  " ^ hr ~ch:'-' 62))

  let print_continue_banner () =
    print_blank ();
    print_endline (ice ("  " ^ hr ~ch:'-' 62));
    print_endline (bold (ice "  HAND FINISHED"));
    print_endline (dim "  Play another?  yes / no  (y/n)");
    print_endline (ice ("  " ^ hr ~ch:'-' 62))

  let print_prompt_glyphs () = print_string (bold (green "> "))
end : sig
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
end)
