open Core
open Ox
open Chess_primitives
open Chess_rules
open I64.O
module B = Bitboard

[@@@ocamlformat "disable"]

(* [Simple evaluation tables](https://chessprogramming.org/Simplified_Evaluation_Function),
   written from the perspective of white *)

let pawn_table =
  [:   0;   0;   0;   0;   0;   0;   0;   0
   ;  50;  50;  50;  50;  50;  50;  50;  50
   ;  10;  10;  20;  30;  30;  20;  10;  10
   ;   5;   5;  10;  25;  25;  10;   5;   5
   ;   0;   0;   0;  20;  20;   0;   0;   0
   ;   5;  -5; -10;   0;   0; -10;  -5;   5
   ;   5;  10;  10; -20; -20;  10;  10;   5
   ;   0;   0;   0;   0;   0;   0;   0;   0
  :]
;;

let knight_table =
  [: -50; -40; -30; -30; -30; -30; -40; -50
   ; -40; -20;   0;   0;   0;   0; -20; -40
   ; -30;   0;  10;  15;  15;  10;   0; -30
   ; -30;   5;  15;  20;  20;  15;   5; -30
   ; -30;   0;  15;  20;  20;  15;   0; -30
   ; -30;   5;  10;  15;  15;  10;   5; -30
   ; -40; -20;   0;   5;   5;   0; -20; -40
   ; -50; -40; -30; -30; -30; -30; -40; -50
  :]
;;

let bishop_table =
  [: -20; -10; -10; -10; -10; -10; -10; -20
   ; -10;   0;   0;   0;   0;   0;   0; -10
   ; -10;   0;   5;  10;  10;   5;   0; -10
   ; -10;   5;   5;  10;  10;   5;   5; -10
   ; -10;   0;  10;  10;  10;  10;   0; -10
   ; -10;  10;  10;  10;  10;  10;  10; -10
   ; -10;   5;   0;   0;   0;   0;   5; -10
   ; -20; -10; -10; -10; -10; -10; -10; -20
  :]
;;

let rook_table =
  [:   0;   0;   0;   0;   0;   0;   0;   0
   ;   5;  10;  10;  10;  10;  10;  10;   5
   ;  -5;   0;   0;   0;   0;   0;   0;  -5
   ;  -5;   0;   0;   0;   0;   0;   0;  -5
   ;  -5;   0;   0;   0;   0;   0;   0;  -5
   ;  -5;   0;   0;   0;   0;   0;   0;  -5
   ;  -5;   0;   0;   0;   0;   0;   0;  -5
   ;   0;   0;   0;   5;   5;   0;   0;   0
  :]
;;

let queen_table =
  [: -20; -10; -10;  -5;  -5; -10; -10; -20
   ; -10;   0;   0;   0;   0;   0;   0; -10
   ; -10;   0;   5;   5;   5;   5;   0; -10
   ;  -5;   0;   5;   5;   5;   5;   0;  -5
   ;   0;   0;   5;   5;   5;   5;   0;  -5
   ; -10;   5;   5;   5;   5;   5;   0; -10
   ; -10;   0;   5;   0;   0;   0;   0; -10
   ; -20; -10; -10;  -5;  -5; -10; -10; -20
  :]
;;

(* TODO: Should only be used for middle game *)
let king_table =
  [: -30; -40; -40; -50; -50; -40; -40; -30
   ; -30; -40; -40; -50; -50; -40; -40; -30
   ; -30; -40; -40; -50; -50; -40; -40; -30
   ; -30; -40; -40; -50; -50; -40; -40; -30
   ; -20; -30; -30; -40; -40; -30; -30; -20
   ; -10; -20; -20; -20; -20; -20; -20; -10
   ;  20;  20;   0;   0;   0;   0;  20;  20
   ;  20;  30;  10;   0;   0;  10;  30;  20
  :]
;;
[@@@ocamlformat "enable"]

let piece_value (piece : Piece.Kind.t) =
  match piece with
  | Pawn -> #100L
  | Knight -> #300L
  | Bishop -> #330L
  | Rook -> #500L
  | Queen -> #900L
  | King -> #2000L (* The two kings cancel so the value is arbitrarily large *)
;;

let with_value kind table =
  (Iarray.init [@kind bits64]) (Iarray.length table) ~f:(fun i ->
    piece_value kind + I64.of_int (Iarray.get table i))
;;

let tables =
  [: with_value Pawn pawn_table
   ; with_value Knight knight_table
   ; with_value Bishop bishop_table
   ; with_value Rook rook_table
   ; with_value Queen queen_table
   ; with_value King king_table
  :]
;;

let table kind = Iarray.unsafe_get tables (I64.to_int_trunc (Piece.Kind.to_index kind))

(** Value to its owner of a [color] piece on [square] *)
let[@inline] value table (color : Piece.Color.t) square =
  let square =
    match color with
    | White -> Square.flip_rank square
    | Black -> square
  in
  [%addr.imm.unsafe !(table.(Square.to_i64 square))]
;;

let sum_squares color kind squares =
  let table = table kind in
  let mutable squares = squares in
  let mutable total = #0L in
  while not (B.is_empty squares) do
    total <- total + value table color (B.lowest_square squares);
    squares <- B.remove_lowest squares
  done;
  total
;;

let sum_pieces board color =
  let[@inline] sum kind =
    sum_squares color kind (Board.piece_board board #{ color; kind })
  in
  sum Pawn + sum Knight + sum Bishop + sum Rook + sum Queen + sum King
;;

let score (position @ local) =
  let board = Position.board position in
  let us = Position.to_move position in
  sum_pieces board us - sum_pieces board (Piece.Color.flip us)
;;

let delta (position @ local) move =
  let color = Position.to_move position in
  let moved = Move.moved move in
  let arrived = Or_null.value (Move.promotion move) ~default:moved in
  let taken =
    match Move.captured move with
    | Null -> #0L
    | This kind -> value (table kind) (Piece.Color.flip color) (Move.captured_square move)
  in
  let[@inline] ours kind square = value (table kind) color square in
  let rook =
    match Move.kind move with
    | Castle ->
      let #(rook_from, rook_to) = Move.castle_rook move in
      ours Rook rook_to - ours Rook rook_from
    | Normal | Double_push | En_passant -> #0L
  in
  ours arrived (Move.to_ move) - ours moved (Move.from move) + taken + rook
;;

let%expect_test "delta vs score check" =
  let row (kind, fen, uci) =
    let position = Fen.to_position_exn fen in
    match Movegen.find position uci with
    | T #(None, _) -> failwith [%string "%{uci} is not legal in %{fen}"]
    | T #(Some, move) ->
      let before = score position in
      let delta = delta position move in
      [%sexp
        { kind : string
        ; move = (Move.san move : string)
        ; before : I64.t
        ; delta : I64.t
        ; after = (-(before + delta) : I64.t)
        }]
  in
  Test_positions.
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
