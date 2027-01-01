open Ox
open Chess_primitives
open Chess_rules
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
    | This victim -> Piece.Kind.value victim - aggressor_value (Move.moved move)
  in
  let promotion =
    match Move.promotion move with
    | Null -> #0L
    | This kind -> Piece.Kind.value kind - Piece.Kind.value Pawn
  in
  capture + promotion
;;

let sort (moves @ local) =
  for%loop.I64 i = #0L to (Movelist.length moves [@for.exclusive]) do
    Movelist.set_score moves i ~score:(score (Movelist.get moves i))
  done;
  Movelist.sort moves
;;
