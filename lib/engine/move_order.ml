open Ox
open Chess_primitives
open I64.O

let aggressor_value (piece : Piece.Kind.t) =
  match piece with
  | Pawn -> #1L
  | Knight -> #2L
  | Bishop -> #3L
  | Rook -> #4L
  | Queen -> #5L
  | King -> #0L
;;

let score move =
  let capture =
    match Move.captured move with
    | Null -> #0L
    | This victim -> Eval.piece_value victim - aggressor_value (Move.moved move)
  in
  let promotion =
    match Move.promotion move with
    | Null -> #0L
    | This kind -> Eval.piece_value kind - Eval.piece_value Pawn
  in
  capture + promotion
;;
