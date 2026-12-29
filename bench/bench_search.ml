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

let tests =
  Fens.
    [ "startpos", startpos, 4
    ; "kiwipete", kiwipete, 4
    ; "midgame", midgame, 4
    ; "endgame", endgame, 5
    ]
  |> List.map ~f:(fun (name, fen, depth) ->
    let position = Fen.to_position_exn fen in
    let nodes () = I64.to_int_trunc (Search.search position ~depth).#nodes in
    Bench.Test.create ~name:[%string "%{name} (%{nodes ()#Int} nodes)"] nodes)
;;

let () = Command_unix.run (Bench.make_command tests)
