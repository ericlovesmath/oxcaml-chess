(** Pseudolegal move generation *)

open Chess_primitives

(** Replaces the contents of [into] with the pseudolegal moves for the side to move *)
val generate : Position.t @ local -> into:Movelist.t @ local -> unit
[@@zero_alloc strict]

(** Find move associated with UCI move at given position *)
val find : Position.t @ local -> string -> Move.t or_null
