# install

for someone grading from a clean machine.

## deps

```bash
opam update
opam install -y dune ounit2 lwt bisect_ppx
```

(`lwt` matches `lib/dune`, `ounit2` is for tests, `bisect_ppx` is for coverage.)

## build / run / test

```bash
cd poker
dune build --root .
dune exec --root . bin/main.exe server 5001 2 1000 10
dune exec --root . bin/main.exe client 127.0.0.1 5001 yourname
dune test --root .
```

## bisect coverage

plain `dune runtest --instrument-with bisect_ppx` sometimes never drops `*.coverage`
files depending on dune version—running the test binary directly is reliable:

```bash
dune exec --root . --instrument-with bisect_ppx --force -- ./_build/default/test/test_poker.exe
bisect-ppx-report summary --per-file
bisect-ppx-report html
```

optional cleanup:

```bash
rm -f bisect*.coverage
```
