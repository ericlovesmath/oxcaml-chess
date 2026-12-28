open Core
open Oxcaml_chess

(* Perft counts the number of legal moves at a given state after a certain depth.
   [https://chessprogramming.org/Perft_Results] provides us a table of known counts for
   legal moves, and we will use it as a reference to validate that our pseudo legal move
   generation and attack filtering works correctly. *)

type counts =
  { mutable nodes : int
  ; mutable captures : int
  ; mutable en_passant : int
  ; mutable castles : int
  ; mutable promotions : int
  ; mutable checks : int
  ; mutable checkmates : int
  }

let init () =
  { nodes = 0
  ; captures = 0
  ; en_passant = 0
  ; castles = 0
  ; promotions = 0
  ; checks = 0
  ; checkmates = 0
  }
;;

let has_legal_move (position @ local) ~movelists =
  let moves = Iarray.get movelists 0 in
  Movegen.generate position ~into:moves;
  Movelist.exists moves ~f:(fun move ->
    move |> (Position.make_move [@alloc stack]) position |> Position.mover_in_check |> not)
  [@nontail]
;;

let record counts move (after @ local) ~movelists =
  counts.nodes <- counts.nodes + 1;
  if Move.is_capture move then counts.captures <- counts.captures + 1;
  (match Move.kind move with
   | En_passant -> counts.en_passant <- counts.en_passant + 1
   | Castle -> counts.castles <- counts.castles + 1
   | Normal | Double_push -> ());
  (match Move.promotion move with
   | Null -> ()
   | This _ -> counts.promotions <- counts.promotions + 1);
  if Position.in_check after
  then (
    counts.checks <- counts.checks + 1;
    if not (has_legal_move after ~movelists)
    then counts.checkmates <- counts.checkmates + 1)
;;

(* A move is legal exactly when it does not leave its own king attacked. [movelists] is
   indexed by the depth left, where 0 is for [has_legal_move]. *)
let rec walk (position @ local) depth counts ~movelists =
  let moves = Iarray.get movelists depth in
  Movegen.generate position ~into:moves;
  visit position moves 0 depth counts ~movelists

and visit (position @ local) moves i depth counts ~movelists =
  if i < Movelist.length moves
  then (
    let move = Movelist.get moves i in
    let after = (Position.make_move [@alloc stack]) position move in
    if not (Position.mover_in_check after)
    then
      if depth = 1
      then record counts move after ~movelists
      else walk after (depth - 1) counts ~movelists;
    visit position moves (i + 1) depth counts ~movelists)
;;

let table fen ~depths =
  let position = Fen.to_position_exn fen in
  List.init depths ~f:(fun i ->
    let depth = i + 1 in
    let counts = init () in
    let movelists = Iarray.init (depth + 1) ~f:(fun _ -> Movelist.create ()) in
    walk position depth counts ~movelists;
    [%sexp
      { depth : int
      ; nodes = (counts.nodes : int)
      ; captures = (counts.captures : int)
      ; en_passant = (counts.en_passant : int)
      ; castles = (counts.castles : int)
      ; promotions = (counts.promotions : int)
      ; checks = (counts.checks : int)
      ; checkmates = (counts.checkmates : int)
      }])
  |> Expectable.print
;;

let%expect_test "perft from startpos" =
  table Test_positions.startpos ~depths:5;
  [%expect
    {|
    ┌───────┬─────────┬──────────┬────────────┬─────────┬────────────┬────────┬────────────┐
    │ depth │ nodes   │ captures │ en_passant │ castles │ promotions │ checks │ checkmates │
    ├───────┼─────────┼──────────┼────────────┼─────────┼────────────┼────────┼────────────┤
    │ 1     │      20 │     0    │   0        │ 0       │ 0          │     0  │   0        │
    │ 2     │     400 │     0    │   0        │ 0       │ 0          │     0  │   0        │
    │ 3     │    8902 │    34    │   0        │ 0       │ 0          │    12  │   0        │
    │ 4     │  197281 │  1576    │   0        │ 0       │ 0          │   469  │   8        │
    │ 5     │ 4865609 │ 82719    │ 258        │ 0       │ 0          │ 27351  │ 347        │
    └───────┴─────────┴──────────┴────────────┴─────────┴────────────┴────────┴────────────┘
    |}]
;;

let%expect_test "perft from kiwipete" =
  table Test_positions.kiwipete ~depths:4;
  [%expect
    {|
    ┌───────┬─────────┬──────────┬────────────┬─────────┬────────────┬────────┬────────────┐
    │ depth │ nodes   │ captures │ en_passant │ castles │ promotions │ checks │ checkmates │
    ├───────┼─────────┼──────────┼────────────┼─────────┼────────────┼────────┼────────────┤
    │ 1     │      48 │      8   │    0       │      2  │     0      │     0  │  0         │
    │ 2     │    2039 │    351   │    1       │     91  │     0      │     3  │  0         │
    │ 3     │   97862 │  17102   │   45       │   3162  │     0      │   993  │  1         │
    │ 4     │ 4085603 │ 757163   │ 1929       │ 128013  │ 15172      │ 25523  │ 43         │
    └───────┴─────────┴──────────┴────────────┴─────────┴────────────┴────────┴────────────┘
    |}]
;;

let%expect_test "perft from endgame" =
  table Test_positions.endgame ~depths:4;
  [%expect
    {|
    ┌───────┬───────┬──────────┬────────────┬─────────┬────────────┬────────┬────────────┐
    │ depth │ nodes │ captures │ en_passant │ castles │ promotions │ checks │ checkmates │
    ├───────┼───────┼──────────┼────────────┼─────────┼────────────┼────────┼────────────┤
    │ 1     │    14 │    1     │   0        │ 0       │ 0          │    2   │  0         │
    │ 2     │   191 │   14     │   0        │ 0       │ 0          │   10   │  0         │
    │ 3     │  2812 │  209     │   2        │ 0       │ 0          │  267   │  0         │
    │ 4     │ 43238 │ 3348     │ 123        │ 0       │ 0          │ 1680   │ 17         │
    └───────┴───────┴──────────┴────────────┴─────────┴────────────┴────────┴────────────┘
    |}]
;;

let%expect_test "perft from promotions" =
  table Test_positions.promotions ~depths:4;
  [%expect
    {|
    ┌───────┬────────┬──────────┬────────────┬─────────┬────────────┬────────┬────────────┐
    │ depth │ nodes  │ captures │ en_passant │ castles │ promotions │ checks │ checkmates │
    ├───────┼────────┼──────────┼────────────┼─────────┼────────────┼────────┼────────────┤
    │ 1     │      6 │      0   │ 0          │    0    │     0      │     0  │  0         │
    │ 2     │    264 │     87   │ 0          │    6    │    48      │    10  │  0         │
    │ 3     │   9467 │   1021   │ 4          │    0    │   120      │    38  │ 22         │
    │ 4     │ 422333 │ 131393   │ 0          │ 7795    │ 60032      │ 15492  │  5         │
    └───────┴────────┴──────────┴────────────┴─────────┴────────────┴────────┴────────────┘
    |}]
;;

let%expect_test "perft from tricky" =
  table Test_positions.tricky ~depths:4;
  [%expect
    {|
    ┌───────┬─────────┬──────────┬────────────┬─────────┬────────────┬────────┬────────────┐
    │ depth │ nodes   │ captures │ en_passant │ castles │ promotions │ checks │ checkmates │
    ├───────┼─────────┼──────────┼────────────┼─────────┼────────────┼────────┼────────────┤
    │ 1     │      44 │      6   │ 0          │    1    │    4       │      0 │   0        │
    │ 2     │    1486 │    222   │ 0          │    0    │    0       │    117 │   0        │
    │ 3     │   62379 │   8517   │ 0          │ 1081    │ 5068       │   1201 │  44        │
    │ 4     │ 2103487 │ 296153   │ 0          │    0    │    0       │ 158486 │ 240        │
    └───────┴─────────┴──────────┴────────────┴─────────┴────────────┴────────┴────────────┘
    |}]
;;

let%expect_test "perft from midgame" =
  table Test_positions.midgame ~depths:4;
  [%expect
    {|
    ┌───────┬─────────┬──────────┬────────────┬─────────┬────────────┬────────┬────────────┐
    │ depth │ nodes   │ captures │ en_passant │ castles │ promotions │ checks │ checkmates │
    ├───────┼─────────┼──────────┼────────────┼─────────┼────────────┼────────┼────────────┤
    │ 1     │      46 │      4   │ 0          │ 0       │ 0          │     1  │ 0          │
    │ 2     │    2079 │    203   │ 0          │ 0       │ 0          │    40  │ 0          │
    │ 3     │   89890 │   9470   │ 0          │ 0       │ 0          │  1783  │ 0          │
    │ 4     │ 3894594 │ 440388   │ 0          │ 0       │ 0          │ 68985  │ 0          │
    └───────┴─────────┴──────────┴────────────┴─────────┴────────────┴────────┴────────────┘
    |}]
;;
