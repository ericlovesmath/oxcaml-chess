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

let kiwipete_eval = Eval.of_position kiwipete

let eval () =
  Movelist.iter moves ~f:(fun move ->
    ignore (Sys.opaque_identity (Eval.make_move kiwipete_eval move)))
;;

let test name f = Bench.Test.create ~name f

let tests =
  let scratch = Movelist.create () in
  let generate () = Movegen.generate kiwipete ~into:scratch in
  let noisy_and_sort () =
    Movegen.generate_noisy kiwipete ~into:scratch;
    Movelist.sort scratch ~score:Move_order.score
  in
  let quiets () = Movegen.generate_quiets kiwipete ~into:scratch in
  [ test "generate" generate
  ; test "noisy + sort" noisy_and_sort
  ; test "quiets" quiets
  ; test "is_legal" is_legal
  ; test "make_move" make_move
  ; test "eval" eval
  ]
;;

let () = Command_unix.run (Bench.make_command tests)
