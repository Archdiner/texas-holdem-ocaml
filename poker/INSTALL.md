# Install

Instructions for building, testing, and running this project from a clean machine. All commands assume a Unix-like shell.

## Prerequisites

- OCaml and [opam](https://opam.ocaml.org/) with a switch that matches your course environment (OCaml 5.x is typical for CS 3110).
- Network permission if you run the TCP server and clients on different hosts.

## Dependencies

From this directory (`poker/`), install packages required by `poker.opam` and tests:

```bash
opam update
opam install -y dune ounit2 lwt lwt_ppx bisect_ppx
```

(`lwt` / `lwt_ppx` match `lib/dune`, `ounit2` is for tests, `bisect_ppx` is for coverage.)

Alternatively, with opam 2.1+:

```bash
opam install . --deps-only --with-test
```

(run inside `poker/` where `poker.opam` lives).

## Build, test, and run

Always run Dune with this folder as the project root:

```bash
cd poker
dune build --root .
dune test --root .
```

### TCP multiplayer

Start the server in one terminal (defaults: bind `0.0.0.0`, port `5000`, 2 players, 1000 chips, small blind 10):

```bash
dune exec --root . bin/main.exe server
```

Or pass **port**, **players**, **chips**, and **small blind** (big blind is twice the small blind in-game):

```bash
dune exec --root . bin/main.exe server 5001 2 1000 10
```

Or pass an explicit **IPv4 bind address** first, then port and the rest:

```bash
dune exec --root . bin/main.exe server 0.0.0.0 5001 2 1000 10
```

Each player runs a client (replace host/port/name as needed):

```bash
dune exec --root . bin/main.exe client 127.0.0.1 5001 Alice
```

When the lobby fills, everyone types `ready` to start. During play you can use full words or shortcuts: `fold` / `f`, `check` / `k` or `ch`, `call` / `c`, `raise N` / `r N`.

After a match ends because someone answers **no** to another hand, the **same** TCP connections stay open: stacks reset to the starting chip count and players type `ready` again for the next match. Stop the server with Ctrl+C in the server terminal.

### Offline rulebook (no server)

Interactive tutorial and rules (arrow keys in a real terminal; numbered menu if stdin is not a TTY):

```bash
dune exec --root . bin/main.exe guide
```

(`rulebook` is an alias for `guide`.)

## Bisect coverage (graders)

The test suite is run with:

```bash
dune test --root .
```

For **Bisect**-instrumented runs (needed to measure coverage of `lib/`), building and executing the test binary under instrumentation is reliable across Dune versions:

```bash
cd poker
dune exec --root . --instrument-with bisect_ppx --force -- ./_build/default/test/test_poker.exe
bisect-ppx-report summary --per-file
bisect-ppx-report html   # optional HTML report in ./_coverage/
```

Optional cleanup of raw traces:

```bash
rm -f bisect*.coverage
```

## Project metadata

See `AUTHORS.md` in this directory for authors and acknowledgements (including tooling such as generative AI, if applicable).
