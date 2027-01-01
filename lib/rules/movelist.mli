(** Reusable array of pseudolegal moves *)

(* TODO: Once [Slice.t] supports [bits64 & bits64] use it as the interface *)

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

(** Moves score 0 until set. Raises if out of bounds *)
val set_score : t @ local -> i64 -> score:i64 -> unit
[@@zero_alloc strict]

(** Stable sort in place, with highest score first *)
val sort : t @ local -> unit
[@@zero_alloc strict]
