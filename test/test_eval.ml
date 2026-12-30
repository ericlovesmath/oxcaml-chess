open Core
open Ox
open Oxcaml_chess
open Common

let score position = Eval.score (Eval.of_position position)

let%expect_test "make_move gives the score after the move" =
  let row (kind, fen, uci) =
    let position = Fen.to_position_exn fen in
    let move = move position uci in
    let after = Position.make_move position move in
    let updated = Eval.make_move (Eval.of_position position) move in
    [%sexp
      { kind : string
      ; move = (Move.san move : string)
      ; before = (score position : I64.t)
      ; updated = (Eval.score updated : I64.t)
      ; from_scratch = (score after : I64.t)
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
    ┌──────────────────┬───────┬────────┬─────────┬──────────────┐
    │ kind             │ move  │ before │ updated │ from_scratch │
    ├──────────────────┼───────┼────────┼─────────┼──────────────┤
    │ quiet            │ Nf3   │   0    │  -50    │  -50         │
    │ double push      │ e4    │   0    │  -40    │  -40         │
    │ capture          │ Bxa6  │ 105    │ -415    │ -415         │
    │ castle kingside  │ O-O   │ 105    │ -135    │ -135         │
    │ castle queenside │ O-O-O │ 105    │ -120    │ -120         │
    └──────────────────┴───────┴────────┴─────────┴──────────────┘
    |}]
;;
