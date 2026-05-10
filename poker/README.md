# Texas Hold'em CLI (CS 3110 Team Project)

A from-scratch OCaml implementation of multi-player Texas Hold'em poker. A
TCP server hosts a 2–6 player table; each player runs a terminal client that
sees the board, hole cards, and chip stacks rendered as colored ASCII art.
An offline interactive rulebook (`dune exec bin/main.exe guide`) explains
the game step by step.

See `INSTALL.md` for build and run instructions and `AUTHORS.md` for the
team roster, citations, and generative-AI usage.

## Quick start

```bash
cd poker
dune build
dune test

# server (default 0.0.0.0:5000, 2 players, 1000 chips, small blind 10):
dune exec --root . bin/main.exe server

# client:
dune exec --root . bin/main.exe client 127.0.0.1 5000 Alice

# offline tutorial:
dune exec --root . bin/main.exe guide
```

## Repository layout

- `poker/lib/` — library modules (each with an OCamldoc `.mli`).
- `poker/bin/main.ml` — driver that dispatches `server` / `client` / `guide`.
- `poker/test/test_poker.ml` — OUnit2 test suite (`dune test`).
- `poker/INSTALL.md`, `poker/AUTHORS.md`, `poker/RepoURL.txt`,
  `poker/gallery.yaml` — submission deliverables.
