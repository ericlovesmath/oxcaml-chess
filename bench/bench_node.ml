(** Times each part of a search over the same moves

    {v
     dune build --profile release
     taskset -c 2 ./_build/default/bench/bench_node.exe
    v} *)

open Core
open Ox
open Oxcaml_chess
open Oxcaml_chess_test.Common
open Core_bench

let kiwipete = Fen.to_position_exn Fens.kiwipete

let moves =
  let moves = Movelist.create () in
  Movegen.generate kiwipete ~into:moves;
  moves
;;

let is_legal () =
  Movelist.iter moves ~f:(fun move ->
    ignore (Sys.opaque_identity (Position.is_legal kiwipete move)))
;;

let make_move () =
  Movelist.iter moves ~f:(fun move ->
    ignore (Sys.opaque_identity ((Position.make_move [@alloc stack]) kiwipete move)))
;;

let eval () =
  Movelist.iter moves ~f:(fun move ->
    ignore (Sys.opaque_identity (Eval.delta kiwipete move)))
;;

let test name f = Bench.Test.create ~name f

let tests =
  let scratch = Movelist.create () in
  let generate () = Movegen.generate kiwipete ~into:scratch in
  let generate_and_sort () =
    generate ();
    Movelist.sort scratch ~score:Move_order.score
  in
  [ test "generate" generate
  ; test "generate + sort" generate_and_sort
  ; test "is_legal" is_legal
  ; test "make_move" make_move
  ; test "eval" eval
  ]
;;

let () = Command_unix.run (Bench.make_command tests)
