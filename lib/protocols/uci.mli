(** The Universal Chess Interface *)

open Ox
open Unboxed_datatypes
open Chess_primitives
open Chess_rules

(** Search result *)
type report =
  #{ score : i64 (** Centipawns, positive for the side to move *)
   ; move : (Move.t Option_u.t[@kind bits64]) (** [None] on checkmate or stalemate *)
   ; nodes : i64 (** Positions visited (including leaves) *)
   }

(** UCI Engine *)
val run
  :  read_line:(unit -> string option)
  -> write_line:(string -> unit)
  -> choose:(Position.t @ local -> depth:i64 -> report)
  -> unit
