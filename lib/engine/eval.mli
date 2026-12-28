(** Static evaluation of board in centipawns, positive for the side to move *)

open Ox
open Chess_primitives
open Chess_rules

(** Value of a position *)
val score : Position.t @ local -> i64 [@@zero_alloc strict]

(** Change in [score] after [move] is applied to [position] *)
val delta : Position.t @ local -> Move.t -> i64
[@@zero_alloc strict]

(** Material values in centipawns *)
val piece_value : Piece.Kind.t -> i64
[@@zero_alloc strict]
