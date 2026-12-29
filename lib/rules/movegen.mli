(** Pseudolegal move generation *)

open Unboxed_datatypes
open Chess_primitives

(** Replaces the contents of [into] with the pseudolegal moves for the side to move *)
val generate : Position.t @ local -> into:Movelist.t @ local -> unit
[@@zero_alloc strict]

(** [generate] with only captures and promotions *)
val generate_noisy : Position.t @ local -> into:Movelist.t @ local -> unit
[@@zero_alloc strict]

(** [generate] with only the quiet moves (non captures and promotions) *)
val generate_quiets : Position.t @ local -> into:Movelist.t @ local -> unit
[@@zero_alloc strict]

(** Find move associated with UCI move at given position *)
val find : Position.t @ local -> string -> (Move.t Option_u.t[@kind bits64])
