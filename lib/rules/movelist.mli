(** Reusable array of pseudolegal moves. Search keeps one per ply and refills every node. *)

open Chess_primitives

type t

(** Empty list with room for any theoretically reachable position *)
val create : unit -> t

val clear : t @ local -> unit [@@zero_alloc strict]

(** Raises if the list is full *)
val push : t @ local -> Move.t -> unit
[@@zero_alloc strict]

(** How many moves were generated *)
val length : t @ local read -> int
[@@zero_alloc strict]

(** Raises if out of bounds *)
val get : t @ local read -> int -> Move.t
[@@zero_alloc strict]

val find : t @ local read -> f:(Move.t -> bool) @ local -> Move.t or_null
val exists : t @ local read -> f:(Move.t -> bool) @ local -> bool

(** Stable sort in place, with highest [score] first *)
val sort : t @ local -> score:(Move.t -> int) @ local -> unit
