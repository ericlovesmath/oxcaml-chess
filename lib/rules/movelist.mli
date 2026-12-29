(** Reusable array of pseudolegal moves *)

open Ox
open Unboxed_datatypes
open Chess_primitives

type t

(** Empty list with room for any theoretically reachable position *)
val%template create : unit -> t @ m
[@@alloc a @ m = (heap @ global, stack @ local)]

val clear : t @ local -> unit [@@zero_alloc strict]

(** Raises if the list is full *)
val push : t @ local -> Move.t -> unit
[@@zero_alloc strict]

(** How many moves were generated *)
val length : t @ local read -> i64
[@@zero_alloc strict]

(** Raises if out of bounds *)
val get : t @ local read -> i64 -> Move.t
[@@zero_alloc strict]

val iter : t @ local read -> f:(Move.t -> unit) @ local -> unit

(** The first match *)
val find
  :  t @ local read
  -> f:(Move.t -> bool) @ local
  -> (Move.t Option_u.t[@kind bits64])

val exists : t @ local read -> f:(Move.t -> bool) @ local -> bool

(** Stable sort in place, with highest [score] first *)
val sort : t @ local -> score:(Move.t -> i64) @ local -> unit
