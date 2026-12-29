open Core
open Unboxed_datatypes
open Oxcaml_chess
open Common

let rights = List.cartesian_product Piece.Color.all Castling.Side.all

let%expect_test "each right is its rook's corner" =
  let lost square (color, side) =
    not Castling.(mem (revoke all (Bitboard.of_square square)) color side)
  in
  let symbol square =
    match List.find rights ~f:(lost square) with
    | Some (color, side) -> Char.of_string Castling.(to_string (add none color side))
    | None -> '.'
  in
  print_endline (String.concat_lines (Square.diagram ~f:symbol));
  [%expect
    {|
    8 q . . . . . . k
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 Q . . . . . . K
      a b c d e f g h
    |}]
;;

let%expect_test "revoke drops the rights of the given corners" =
  let show squares = print_endline Castling.(to_string (revoke all squares)) in
  show Bitboard.empty;
  show (Bitboard.of_square (sq "h1"));
  show (Bitboard.rank_mask 0);
  show (Bitboard.lnot Bitboard.empty);
  [%expect {|
    KQkq
    Qkq
    kq
    -
    |}]
;;

let%expect_test "of_string accepts only what to_string prints" =
  let valid input = (Option_u.is_some [@kind bits64]) (Castling.of_string input) in
  [ "KQkq"; "Kq"; "-"; "q"; "qk"; "KQkqx"; "X"; ""; "KK" ]
  |> List.map ~f:(fun input -> [%sexp { input : string; valid = (valid input : bool) }])
  |> Expectable.print;
  [%expect
    {|
    ┌───────┬───────┐
    │ input │ valid │
    ├───────┼───────┤
    │ KQkq  │ true  │
    │ Kq    │ true  │
    │ -     │ true  │
    │ q     │ true  │
    │ qk    │ false │
    │ KQkqx │ false │
    │ X     │ false │
    │       │ false │
    │ KK    │ false │
    └───────┴───────┘
    |}]
;;
