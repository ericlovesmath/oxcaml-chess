open Core
open Ox
open Oxcaml_chess
open Common

let%expect_test "captures and promotions first, ties in the order generated" =
  let moves = Movelist.create () in
  (List.iter [@kind bits64])
    ~f:(Movelist.push moves)
    [ Move.quiet ~moved:Knight ~from:(sq "g1") ~to_:(sq "f3")
    ; Move.capture ~moved:Queen ~captured:Pawn ~from:(sq "d1") ~to_:(sq "d7")
    ; Move.capture ~moved:Pawn ~captured:Queen ~from:(sq "e4") ~to_:(sq "d5")
    ; Move.capture ~moved:Rook ~captured:Queen ~from:(sq "d1") ~to_:(sq "d8")
    ; Move.capture ~moved:King ~captured:Pawn ~from:(sq "e1") ~to_:(sq "e2")
    ; Move.en_passant ~from:(sq "e5") ~to_:(sq "d6")
    ; Move.promote ~to_kind:Queen ~captured:Null ~from:(sq "a7") ~to_:(sq "a8")
    ; Move.castle ~color:White ~side:Kingside
    ];
  Movelist.sort moves ~score:Move_order.score;
  list_of_movelist moves
  |> (List.map [@kind bits64 value_or_null]) ~f:(fun move ->
    [%sexp { move = (Move.san move : string); score = (Move_order.score move : I64.t) }])
  |> Expectable.print;
  [%expect
    {|
    ┌──────┬───────┐
    │ move │ score │
    ├──────┼───────┤
    │ exd5 │ 899   │
    │ Rxd8 │ 896   │
    │ a8=Q │ 800   │
    │ Kxe2 │ 100   │
    │ exd6 │  99   │
    │ Qxd7 │  95   │
    │ Nf3  │   0   │
    │ O-O  │   0   │
    └──────┴───────┘
    |}]
;;
