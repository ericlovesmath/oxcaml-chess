open Core
open Oxcaml_chess
open Common

let%expect_test "start" =
  print_endline (Position.to_string Position.start);
  [%expect
    {|
    8 r n b q k b n r   White to move
    7 p p p p p p p p   castling KQkq
    6 . . . . . . . .   en passant -
    5 . . . . . . . .   halfmove 0
    4 . . . . . . . .   fullmove 1
    3 . . . . . . . .
    2 P P P P P P P P
    1 R N B Q K B N R
      a b c d e f g h
    |}]
;;

let%expect_test "invariant rejects illegal states" =
  [ "legal", "4k3/8/8/8/8/8/8/4K3 w - - 0 1"
  ; "negative clock", "4k3/8/8/8/8/8/8/4K3 w - - -1 1"
  ; "fullmove 0", "4k3/8/8/8/8/8/8/4K3 w - - 0 0"
  ; "ep on wrong rank", "4k3/8/8/8/8/8/8/4K3 w - e3 0 1"
  ; "ep with no pawn", "4k3/8/8/8/8/8/8/4K3 w - e6 0 1"
  ; "ep on a piece", "4k3/8/4n3/8/8/8/8/4K3 w - e6 0 1"
  ; "castling with no rook", "4k3/8/8/8/8/8/8/4K3 w KQkq - 0 1"
  ; "castling with a moved king", "4k3/8/8/8/8/8/8/R2K3R w KQkq - 0 1"
  ; "no kings", "8/8/8/8/8/8/8/8 w - - 0 1"
  ; "nine promotions", "4k3/8/8/8/QQQQQ3/QQQQQ3/8/4K3 w - - 0 1"
  ; "two white kings", "4k3/8/8/8/8/8/8/3KK3 w - - 0 1"
  ; "pawn on rank 8", "P3k3/8/8/8/8/8/8/4K3 w - - 0 1"
  ]
  |> List.map ~f:(fun (case, fen) ->
    [%sexp { case : string; result = (verdict fen : string) }])
  |> Expectable.print;
  [%expect
    {|
    ┌────────────────────────────┬─────────────────────────────────────────────────────┐
    │ case                       │ result                                              │
    ├────────────────────────────┼─────────────────────────────────────────────────────┤
    │ legal                      │ Accepted                                            │
    │ negative clock             │ Position: halfmove clock is negative                │
    │ fullmove 0                 │ Position: fullmove number is below 1                │
    │ ep on wrong rank           │ Position: en passant square e3 is on the wrong rank │
    │ ep with no pawn            │ Position: no pawn on e5 to be captured en passant   │
    │ ep on a piece              │ Position: en passant square e6 is occupied          │
    │ castling with no rook      │ Position: castling right K needs R on h1            │
    │ castling with a moved king │ Position: castling right K needs K on e1            │
    │ no kings                   │ Position: K has 0 kings                             │
    │ nine promotions            │ Position: more promoted pieces than missing pawns   │
    │ two white kings            │ Position: K has 2 kings                             │
    │ pawn on rank 8             │ Position: a pawn is on rank 1 or rank 8             │
    └────────────────────────────┴─────────────────────────────────────────────────────┘
    |}]
;;
