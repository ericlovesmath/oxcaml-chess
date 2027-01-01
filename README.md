# OxCaml Chess

![Cutechess playing against OxCaml Chess](./cutechess.png)

An experiment writing a chess engine in [OxCaml](https://oxcaml.org/).

## Features

- Bitboard movegen, checked against known `perft` values
- Alpha-beta search with iterative deepening, MVV-LVA move ordering, and minimal eval
- [UCI](https://en.wikipedia.org/wiki/Universal_Chess_Interface) support
- No heap allocation during search!

## Running Locally

With Nix, `nix develop` gives all that is needed.

Otherwise, with opam:

```bash
# Installing OxCaml
opam repository add ox git+https://github.com/oxcaml/opam-repository.git --dont-select
opam switch create oxcaml-chess --repos ox,default ocaml-variants.5.4.0+ox
eval $(opam env --switch=oxcaml-chess)
opam install . --deps-only --with-test --with-dev-setup

# Build and Test
dune build --profile release
dune runtest
```

## Play

Add `_build/default/bin/main.exe` as an engine in a UCI GUI, such as [cutechess](https://cutechess.com/).

Or talk to it directly through UCI:

```bash
printf 'position startpos moves e2e4 e7e5\ndisp\ngo\nquit\n' | ./_build/default/bin/main.exe
```

We can measure ELO against an older version or Stockfish using fastchess:

```bash
scripts/match HEAD
scripts/match -n 400 main~2
scripts/match -t "5+0.05" stockfish:1800
```
