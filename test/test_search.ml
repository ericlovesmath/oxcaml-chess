open Core
open Ox
open Oxcaml_chess
open Common

let%expect_test "mates, stalemate and winning a queen" =
  let row (case, fen) =
    let #{ Search.score; move; _ } = Search.search (Fen.to_position_exn fen) ~depth:#4L in
    [%sexp
      { case : string; fen : string; move = (san_or_none move : string); score : I64.t }]
  in
  [ "mate in 1", "6k1/5ppp/8/8/8/8/8/R3K3 w Q - 0 1"
  ; "hanging queen", "4k3/8/8/3q4/4B3/8/8/4K3 w - - 0 1"
  ; "stalemate", "7k/5Q2/6K1/8/8/8/8/8 b - - 0 1"
  ; "checkmate", "R5k1/5ppp/8/8/8/8/8/6K1 b - - 0 1"
  ; "black mates in 1", "r3k3/8/8/8/8/8/5PPP/6K1 b q - 0 1"
  ; "mated in 1", "8/8/8/8/8/1k6/7r/K7 w - - 0 1"
  ; "only move is Kf7", "6k1/6P1/7K/8/8/8/8/8 b - - 0 1"
  ]
  |> List.map ~f:row
  |> Expectable.print;
  [%expect
    {|
    ┌──────────────────┬───────────────────────────────────┬──────┬─────────┐
    │ case             │ fen                               │ move │ score   │
    ├──────────────────┼───────────────────────────────────┼──────┼─────────┤
    │ mate in 1        │ 6k1/5ppp/8/8/8/8/8/R3K3 w Q - 0 1 │ Ra8  │   99999 │
    │ hanging queen    │ 4k3/8/8/3q4/4B3/8/8/4K3 w - - 0 1 │ Bxd5 │     330 │
    │ stalemate        │ 7k/5Q2/6K1/8/8/8/8/8 b - - 0 1    │ none │       0 │
    │ checkmate        │ R5k1/5ppp/8/8/8/8/8/6K1 b - - 0 1 │ none │ -100000 │
    │ black mates in 1 │ r3k3/8/8/8/8/8/5PPP/6K1 b q - 0 1 │ Ra1  │   99999 │
    │ mated in 1       │ 8/8/8/8/8/1k6/7r/K7 w - - 0 1     │ Kb1  │  -99998 │
    │ only move is Kf7 │ 6k1/6P1/7K/8/8/8/8/8 b - - 0 1    │ Kf7  │    -860 │
    └──────────────────┴───────────────────────────────────┴──────┴─────────┘
    |}]
;;

let%expect_test "deepening plays the last depth that finished" =
  let position = Fen.to_position_exn Fens.kiwipete in
  let row stop_at_check =
    let checks = ref 0 in
    let #(#{ Search.score; move; nodes }, ~depth) =
      Search.iterative_deepening position ~max_depth:#4L ~should_stop:(fun () ->
        incr checks;
        !checks = stop_at_check)
    in
    [%sexp
      { stop_at_check : int
      ; depth : I64.t
      ; move = (san_or_none move : string)
      ; score : I64.t
      ; nodes : I64.t
      }]
  in
  [ row 1; row 500; row 1_000_000 ] |> Expectable.print;
  [%expect
    {|
    ┌───────────────┬───────┬──────┬───────┬───────┐
    │ stop_at_check │ depth │ move │ score │ nodes │
    ├───────────────┼───────┼──────┼───────┼───────┤
    │       1       │ 1     │ Bxa6 │ 415   │   49  │
    │     500       │ 3     │ Bxa6 │ 400   │ 2263  │
    │ 1000000       │ 4     │ Bxa6 │  70   │ 6191  │
    └───────────────┴───────┴──────┴───────┴───────┘
    |}]
;;
