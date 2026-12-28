(** The squares a piece attacks *)

open Chess_primitives

(** NOTE: Takes a set rather than a square because move generation steps every pawn at
    once and recovers each origin by stepping back *)
val pawn : Piece.Color.t -> Bitboard.t -> Bitboard.t
[@@zero_alloc strict]

val knight : Square.t -> Bitboard.t [@@zero_alloc strict]
val bishop : occupancy:Bitboard.t -> Square.t -> Bitboard.t [@@zero_alloc strict]
val rook : occupancy:Bitboard.t -> Square.t -> Bitboard.t [@@zero_alloc strict]
val queen : occupancy:Bitboard.t -> Square.t -> Bitboard.t [@@zero_alloc strict]
val king : Square.t -> Bitboard.t [@@zero_alloc strict]
