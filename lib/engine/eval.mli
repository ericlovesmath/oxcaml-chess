(** Static evaluation of a position *)

open Ox
open Chess_primitives
open Chess_rules

(** Evaluation of one position, updated move by move *)
type t : immediate & bits64

val of_position : Position.t @ local -> t [@@zero_alloc strict]

(** Evaluation after a move by the side to move *)
val make_move : t -> Move.t -> t
[@@zero_alloc strict]

(** Centipawns, positive for the side to move *)
val score : t -> i64 [@@zero_alloc strict]
