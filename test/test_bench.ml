(* Tests for node efficiency and GC allocations *)

open Core
open Ox
open Oxcaml_chess
open Common

(* [Gc.allocated_words] is [major - promoted + minor]. *)
let measure name fen ~depth =
  let position = Fen.to_position_exn fen in
  let before = Gc.allocated_words () in
  let (#{ score; move; nodes } : Search.result) = Search.search position ~depth in
  let words = Gc.allocated_words () - before in
  [%sexp
    { position = (name : string)
    ; depth : i64
    ; nodes : i64
    ; words : int
    ; score : i64
    ; move = (san_or_none move : string)
    }]
;;

let%expect_test "search work per position" =
  Fens.
    [ measure "startpos" startpos ~depth:#4L
    ; measure "kiwipete" kiwipete ~depth:#4L
    ; measure "midgame" midgame ~depth:#4L
    ; measure "endgame" endgame ~depth:#5L
    ; measure "promotions" promotions ~depth:#4L
    ; measure "tricky" tricky ~depth:#4L
    ]
  |> Expectable.print;
  [%expect
    {|
    ┌────────────┬───────┬────────┬───────┬───────┬────────┐
    │ position   │ depth │ nodes  │ words │ score │ move   │
    ├────────────┼───────┼────────┼───────┼───────┼────────┤
    │ startpos   │ 4     │  27948 │ 0     │    0  │ Nc3    │
    │ kiwipete   │ 4     │  71973 │ 0     │   65  │ Bxa6   │
    │ midgame    │ 4     │ 153591 │ 0     │   25  │ Nd5    │
    │ endgame    │ 5     │  10625 │ 0     │   95  │ Rxf4   │
    │ promotions │ 4     │   6953 │ 0     │ -460  │ c5     │
    │ tricky     │ 4     │  16637 │ 0     │  495  │ dxc8=Q │
    └────────────┴───────┴────────┴───────┴───────┴────────┘
    |}]
;;
