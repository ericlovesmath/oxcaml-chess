(** Hands out the legal moves of one position, most promising first *)

open Unboxed_datatypes
open Chess_primitives
open Chess_rules

type t

(** Only captures and promotions *)
val noisy : Position.t @ local -> t @ local

(** Quiets are only generated if the noisy moves run out *)
val all : Position.t @ local -> t @ local

(** The next legal move, or [None] once they run out *)
val next : t @ local -> (Move.t Option_u.t[@kind bits64])
[@@zero_alloc strict]
