open Ox
open Unboxed_datatypes
open Chess_primitives
open Chess_rules

(** Search result *)
type result =
  #{ score : i64 (** Centipawns, positive for the side to move *)
   ; move : (Move.t Option_u.t[@kind bits64]) (** [None] on checkmate or stalemate *)
   ; nodes : i64 (** Positions visited (including leaves) *)
   ; leaves : i64 (** Leaf positions in search tree *)
   }

(** Choosing a move for the side to move *)
val search : Position.t @ local -> depth:int -> result
