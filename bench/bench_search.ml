(** Times entire engine

    {v
     dune build --profile release
     taskset -c 2 ./_build/default/bench/bench_search.exe

     perf record -o /tmp/perf.data ./_build/default/bench/bench_search.exe -quota 2
     perf report -i /tmp/perf.data
    v} *)

open Core
open Ox
open Oxcaml_chess
open Oxcaml_chess_test.Common
open Core_bench

let search_bench name fen ~depth =
  let position = Fen.to_position_exn fen in
  let run () = I64.to_int_trunc (Search.search position ~depth).#nodes in
  Bench.Test.create ~name:[%string "%{name} (%{run ()#Int} nodes)"] run
;;

let tests =
  Fens.
    [ search_bench "startpos" startpos ~depth:#4L
    ; search_bench "kiwipete" kiwipete ~depth:#4L
    ; search_bench "midgame" midgame ~depth:#4L
    ; search_bench "endgame" endgame ~depth:#5L
    ]
;;

let () = Command_unix.run (Bench.make_command tests)
