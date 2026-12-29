open Core
open Oxcaml_chess
open Common

let show ~color moves = print_endline (Diagram.moves ~color moves)

let%expect_test "names of every kind of move" =
  let row kind move =
    [%sexp
      { kind : string
      ; san = (Move.san move : string)
      ; uci = (Move.to_string move : string)
      }]
  in
  [ row "quiet" (Move.quiet ~moved:Knight ~from:(sq "g1") ~to_:(sq "f3"))
  ; row
      "capture"
      (Move.capture ~moved:Knight ~captured:Pawn ~from:(sq "g1") ~to_:(sq "f3"))
  ; row "double_push" (Move.double_push ~from:(sq "e2"))
  ; row "en_passant" (Move.en_passant ~from:(sq "e5") ~to_:(sq "d6"))
  ; row "castle kingside" (Move.castle ~color:White ~side:Kingside)
  ; row "castle queenside" (Move.castle ~color:White ~side:Queenside)
  ; row
      "promote"
      (Move.promote ~to_kind:Queen ~captured:Null ~from:(sq "a7") ~to_:(sq "a8"))
  ; row
      "promote capture"
      (Move.promote ~to_kind:Queen ~captured:(This Rook) ~from:(sq "a7") ~to_:(sq "b8"))
  ]
  |> Expectable.print;
  [%expect
    {|
    ┌──────────────────┬────────┬───────┐
    │ kind             │ san    │ uci   │
    ├──────────────────┼────────┼───────┤
    │ quiet            │ Nf3    │ g1f3  │
    │ capture          │ Nxf3   │ g1f3  │
    │ double_push      │ e4     │ e2e4  │
    │ en_passant       │ exd6   │ e5d6  │
    │ castle kingside  │ O-O    │ e1g1  │
    │ castle queenside │ O-O-O  │ e1c1  │
    │ promote          │ a8=Q   │ a7a8q │
    │ promote capture  │ axb8=Q │ a7b8q │
    └──────────────────┴────────┴───────┘
    |}]
;;

let%expect_test "castle derives both squares" =
  show
    ~color:White
    [ Move.castle ~color:White ~side:Kingside
    ; Move.castle ~color:White ~side:Queenside
    ; Move.castle ~color:Black ~side:Kingside
    ; Move.castle ~color:Black ~side:Queenside
    ];
  [%expect
    {|
    8 . . * . K . * .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 . . * . K . * .
      a b c d e f g h
    |}]
;;

let%expect_test "double_push derives the destination" =
  show
    ~color:White
    [ Move.double_push ~from:(sq "a2")
    ; Move.double_push ~from:(sq "e2")
    ; Move.double_push ~from:(sq "h2")
    ; Move.double_push ~from:(sq "b7")
    ; Move.double_push ~from:(sq "g7")
    ];
  [%expect
    {|
    8 . . . . . . . .
    7 . P . . . . P .
    6 . . . . . . . .
    5 . * . . . . * .
    4 * . . . * . . *
    3 . . . . . . . .
    2 P . . . P . . P
    1 . . . . . . . .
      a b c d e f g h
    |}]
;;

let%expect_test "en passant takes the pawn beside the origin" =
  show ~color:White [ Move.en_passant ~from:(sq "e5") ~to_:(sq "d6") ];
  show ~color:Black [ Move.en_passant ~from:(sq "d4") ~to_:(sq "e3") ];
  [%expect
    {|
    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . * . . . .
    5 . . . x P . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h

    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . p x . . .
    3 . . . . * . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h
    |}]
;;
