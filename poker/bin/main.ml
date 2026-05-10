open Poker

let usage () =
  print_endline "Usage:";
  print_endline "  dune exec bin/main.exe server";
  print_endline "  dune exec bin/main.exe client";
  print_endline "  dune exec bin/main.exe guide";
  print_endline "";
  print_endline "Optional:";
  print_endline
    "  dune exec bin/main.exe server [port] [players] [chips] [small blind]";
  print_endline
    "  dune exec bin/main.exe server [host] [port] [players] [chips] [small \
     blind]";
  print_endline "  dune exec bin/main.exe client [host] [port] [name]";
  print_endline "";
  print_endline "Defaults:";
  print_endline "  server host: 0.0.0.0";
  print_endline "  client host: 127.0.0.1";
  print_endline "  port: 5000, players: 2, chips: 1000, small blind: 10"

let arg_or i default =
  if Array.length Sys.argv > i then Sys.argv.(i) else default

let parse_int_arg i default =
  match int_of_string_opt (arg_or i "") with
  | Some n -> n
  | None -> default

let arg_is_int i = int_of_string_opt (arg_or i "") <> None

let prompt_name () =
  print_string "Player name: ";
  match read_line () |> String.trim with
  | "" -> "Player"
  | name -> name

let inet_addr_of_string_friendly kind host =
  try Ok (Unix.inet_addr_of_string host)
  with Failure _ ->
    Error
      (Printf.sprintf
         "Invalid %s address %S. Try an IPv4 address like 127.0.0.1 or 0.0.0.0."
         kind host)

let run_server_from_args () =
  let host, port_idx =
    if Array.length Sys.argv > 2 && not (arg_is_int 2) then (Sys.argv.(2), 3)
    else ("0.0.0.0", 2)
  in
  let port = parse_int_arg port_idx 5000 in
  let player_count = parse_int_arg (port_idx + 1) 2 in
  let chips = parse_int_arg (port_idx + 2) 1000 in
  let small_blind = parse_int_arg (port_idx + 3) 10 in
  if player_count < 2 || player_count > 6 || chips <= 0 || small_blind <= 0 then
    usage ()
  else
    match inet_addr_of_string_friendly "server bind" host with
    | Error msg ->
        Printf.eprintf "Error: %s\n" msg;
        usage ()
    | Ok _addr -> (
        try
          Clientserver.run_server ~host ~port ~player_count ~chips ~small_blind
            ()
        with
        | Failure msg -> Printf.eprintf "Server error: %s\n" msg
        | exn -> Printf.eprintf "Server error: %s\n" (Printexc.to_string exn))

let run_client_from_args () =
  let host = arg_or 2 "127.0.0.1" in
  let port = parse_int_arg 3 5000 in
  let name =
    if Array.length Sys.argv > 4 then Sys.argv.(4) |> String.trim
    else prompt_name ()
  in
  let name = if name = "" then "Player" else name in
  match inet_addr_of_string_friendly "server" host with
  | Error msg ->
      Printf.eprintf "Error: %s\n" msg;
      usage ()
  | Ok _addr -> (
      try Clientserver.run_client ~host ~port name with
      | Failure msg -> Printf.eprintf "Client error: %s\n" msg
      | exn -> Printf.eprintf "Client error: %s\n" (Printexc.to_string exn))

let () =
  if Array.length Sys.argv < 2 then usage ()
  else
    match Sys.argv.(1) with
    | "server" -> run_server_from_args ()
    | "client" -> run_client_from_args ()
    | "guide" | "rulebook" -> (
        try Rulebook.run () with
        | Failure msg -> Printf.eprintf "Guide error: %s\n" msg
        | exn -> Printf.eprintf "Guide error: %s\n" (Printexc.to_string exn))
    | _ -> usage ()
