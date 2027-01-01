(** Complete game state *)

open Ox
open Unboxed_datatypes
open Chess_primitives

(* NOTE: Boxed on purpose, with [local] allocations keeping it off the heap. Unboxing it
   was measured and lost: search is recursive and can't be inlined, so every call had to
   spill and reload all 20 components. *)

type t

val start : t

(** Creates [Position.t], raises failure if [invariant] fails *)
val create_exn
  :  board:Board.t
  -> to_move:Piece.Color.t
  -> castling:Castling.t
  -> en_passant:(Square.t Option_u.t[@kind bits64])
  -> halfmove_clock:i64
  -> fullmove_number:i64
  -> t

val board : t @ local -> Board.t [@@zero_alloc strict]
val to_move : t @ local -> Piece.Color.t [@@zero_alloc strict]
val castling : t @ local -> Castling.t [@@zero_alloc strict]

(** The square a capturing pawn moves to, *not* the square of the pawn it captures. Empty
    unless a pawn can legally capture there. *)
val en_passant : t @ local -> Bitboard.t
[@@zero_alloc strict]

(** The en passant FEN field, a square or ["-"] *)
val en_passant_to_string : t @ local -> string

val halfmove_clock : t @ local -> i64 [@@zero_alloc strict]
val fullmove_number : t @ local -> i64 [@@zero_alloc strict]

(** Validates legal game, *doesn't check if the position is reachable* in the first place *)
val invariant : t @ local -> unit

(** Does the opponent attack [square]? *)
val is_attacked : t @ local -> Square.t -> bool
[@@zero_alloc strict]

(** Is side to move in check? *)
val in_check : t @ local -> bool [@@zero_alloc strict]

(** Does a pseudolegal move keep its own king safe? Answers without making the move. *)
val is_legal : t @ local -> Move.t -> bool
[@@zero_alloc strict]

(** Has this position occurred before, in the moves made since [create_exn]? *)
val is_repetition : t @ local -> bool
[@@zero_alloc strict]

(** Applies [move], no checking invariants. The search uses [[@alloc stack]], while the
    heap version is for a position that has to be kept. *)
val%template make_move : t @ m -> Move.t -> t @ m
[@@zero_alloc_if_stack a] [@@alloc a @ m = (heap @ global, stack @ local)]

val to_string : t @ local -> string
