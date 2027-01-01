open Ox
open Chess_primitives
open Chess_rules

(** Scoring function for move order, higher scores should be evaluated first.

    Uses MVV-LVA (captures ranked by most valuable victim then least valuable aggressor). *)
val score : Move.t -> i64
[@@zero_alloc strict]

(** Stable sort in place, with highest [score] first *)
val sort : Movelist.t @ local -> unit
[@@zero_alloc strict]
