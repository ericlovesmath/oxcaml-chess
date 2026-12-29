open Core
open Ox
open Oxcaml_chess
open Common

let%expect_test "delta gives the score after the move" =
  let row (kind, fen, uci) =
    let position = Fen.to_position_exn fen in
    let move = move position uci in
    [%sexp
      { kind : string
      ; move = (Move.san move : string)
      ; before = (Eval.score position : I64.t)
      ; delta = (Eval.delta position move : I64.t)
      ; after = (Eval.score (Position.make_move position move) : I64.t)
      }]
  in
  Fens.
    [ "quiet", startpos, "g1f3"
    ; "double push", startpos, "e2e4"
    ; "capture", kiwipete, "e2a6"
    ; "castle kingside", kiwipete, "e1g1"
    ; "castle queenside", kiwipete, "e1c1"
    ]
  |> List.map ~f:row
  |> Expectable.print;
  [%expect
    {|
    ┌──────────────────┬───────┬────────┬───────┬───────┐
    │ kind             │ move  │ before │ delta │ after │
    ├──────────────────┼───────┼────────┼───────┼───────┤
    │ quiet            │ Nf3   │   0    │  50   │  -50  │
    │ double push      │ e4    │   0    │  40   │  -40  │
    │ capture          │ Bxa6  │ 105    │ 310   │ -415  │
    │ castle kingside  │ O-O   │ 105    │  30   │ -135  │
    │ castle queenside │ O-O-O │ 105    │  15   │ -120  │
    └──────────────────┴───────┴────────┴───────┴───────┘
    |}]
;;
