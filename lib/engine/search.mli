open Ox
open Unboxed_datatypes
open Chess_primitives
open Chess_rules

(** Search result *)
type result =
  #{ score : i64 (** Centipawns, positive for the side to move *)
   ; move : (Move.t Option_u.t[@kind bits64])
   (** [None] on checkmate or stalemate, or if depth 0 stands pat *)
   ; nodes : i64 (** Positions visited (including leaves) *)
   }

(** Best move for the side to move, looking [depth] half-moves ahead, then only at
    captures, promotions and ways out of check until the position is quiet *)
val search : Position.t @ local -> depth:i64 -> result

(** Searches up to [max_depth], and returns the last one that finished before
    [should_stop] said so, with its depth. Depth 1 always finishes, so that there is a
    move to play. After that, [should_stop] is called at every node that tries any moves. *)
val iterative_deepening
  :  Position.t @ local
  -> max_depth:i64
  -> should_stop:(unit -> bool) @ local
  -> #(result * depth:i64)
