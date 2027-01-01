(** The placement of pieces on the board, kind-major layout *)

open Ox

(* NOTE: [private] just to avoid having to write out kind annotation *)
type t = private
  #{ pawns : Bitboard.t
   ; knights : Bitboard.t
   ; bishops : Bitboard.t
   ; rooks : Bitboard.t
   ; queens : Bitboard.t
   ; kings : Bitboard.t
   ; white : Bitboard.t
   ; black : Bitboard.t
   ; occupancy : Bitboard.t
   }

type placed =
  { piece : Piece.t
  ; square : Square.t
  }

(** Undefined if two pieces share a square *)
val of_pieces : placed list -> t

(** Squares holding a piece of [kind] *)
val kind_board : t -> Piece.Kind.t -> Bitboard.t
[@@zero_alloc strict]

(** Squares holding a piece of [color] *)
val color_board : t -> Piece.Color.t -> Bitboard.t
[@@zero_alloc strict]

(** squares holding exactly [piece] *)
val piece_board : t -> Piece.t -> Bitboard.t
[@@zero_alloc strict]

(** All occupied squares *)
val occupancy : t -> Bitboard.t [@@zero_alloc strict]

val equal : t -> t -> bool [@@zero_alloc strict]
val kind_at : t -> Square.t -> Piece.Kind.t or_null [@@zero_alloc strict]

(** The FEN letter of the piece on a square, or ['.'] when it is empty *)
val char_at : t -> Square.t -> char
[@@zero_alloc strict]

val king_square : t -> Piece.Color.t -> Square.t [@@zero_alloc strict]

(** Plays a pseudolegal move by the given color, changing the board in place *)
val make_move : t Addr.t @ local -> Piece.Color.t -> Move.t -> unit
[@@zero_alloc strict]

(** Checks that the cached aggregates agree with the six kind boards *)
val invariant : t -> unit

val to_string : t -> string

(** The standard opening position *)
val start : t
