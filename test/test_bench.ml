(* Tests for node efficiency and GC allocations *)

open Core
open Ox
open Unboxed_datatypes
open Oxcaml_chess

let san (move : (Move.t Option_u.t[@kind bits64])) =
  match move with
  | T #(None, _) -> "none"
  | T #(Some, move) -> Move.san move
;;

(* [Gc.allocated_words] is [major - promoted + minor]. The only words expected are the
   movelists, one for each ply. *)
let measure (name, fen, depth) =
  let position = Fen.to_position_exn fen in
  let before = Gc.allocated_words () in
  let #{ Search.score; move; nodes } = Search.search position ~depth in
  let words = Gc.allocated_words () - before in
  [%sexp
    { position = (name : string)
    ; depth : int
    ; nodes : I64.t
    ; words : int
    ; score : I64.t
    ; move = (san move : string)
    }]
;;

let%expect_test "search work per position" =
  Test_positions.
    [ "startpos", startpos, 4
    ; "kiwipete", kiwipete, 4
    ; "midgame", midgame, 4
    ; "endgame", endgame, 5
    ]
  |> List.map ~f:measure
  |> Expectable.print;
  [%expect
    {|
    ┌──────────┬───────┬───────┬───────┬───────┬──────┐
    │ position │ depth │ nodes │ words │ score │ move │
    ├──────────┼───────┼───────┼───────┼───────┼──────┤
    │ startpos │ 4     │ 25332 │ 2069  │   0   │ Nc3  │
    │ kiwipete │ 4     │  6191 │ 2069  │  70   │ Bxa6 │
    │ midgame  │ 4     │ 16398 │ 2069  │ -90   │ Nd5  │
    │ endgame  │ 5     │  7760 │ 2586  │ 110   │ Rxf4 │
    └──────────┴───────┴───────┴───────┴───────┴──────┘
    |}]
;;
