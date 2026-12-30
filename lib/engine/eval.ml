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

let with_value kind table =
  (Iarray.init [@kind bits64]) (Iarray.length table) ~f:(fun i ->
    Piece.Kind.value kind + I64.of_int (Iarray.get table i))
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

(** Value to its owner of a [color] piece on [square] *)
let[@inline] value (color : Piece.Color.t) kind square =
  let table = Iarray.unsafe_get tables (I64.to_int_trunc (Piece.Kind.to_index kind)) in
  let square =
    match color with
    | White -> Square.flip_rank square
    | Black -> square
  in
  [%addr.imm.unsafe !(table.(Square.to_i64 square))]
;;

type t =
  #{ to_move : Piece.Color.t
   ; score : i64
   }

let sum_pieces board color =
  let mutable squares = Board.color_board board color in
  let mutable total = #0L in
  while not (B.is_empty squares) do
    let square = B.lowest_square squares in
    (match Board.kind_at board square with
     | Null -> ()
     | This kind -> total <- total + value color kind square);
    squares <- B.remove_lowest squares
  done;
  total
;;

let of_position (position @ local) =
  let board = Position.board position in
  let us = Position.to_move position in
  let them = Piece.Color.flip us in
  #{ to_move = us; score = sum_pieces board us - sum_pieces board them }
;;

let make_move t move =
  let us = t.#to_move in
  let them = Piece.Color.flip us in
  let moved = Move.moved move in
  let arrived = Or_null.value (Move.promotion move) ~default:moved in
  let taken =
    match Move.captured move with
    | Null -> #0L
    | This kind -> value them kind (Move.captured_square move)
  in
  let rook =
    match Move.kind move with
    | Castle ->
      let #(rook_from, rook_to) = Move.castle_rook move in
      value us Rook rook_to - value us Rook rook_from
    | Normal | Double_push | En_passant -> #0L
  in
  let gain =
    value us arrived (Move.to_ move) - value us moved (Move.from move) + taken + rook
  in
  #{ to_move = them; score = -(t.#score + gain) }
;;

let score t = t.#score
