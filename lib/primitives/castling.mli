(** The castling rights, as the set of corners whose rook may still castle *)

open Unboxed_datatypes

module Side : sig
  type t =
    | Kingside
    | Queenside
  [@@deriving enumerate, equal]
end

type t : bits64 mod everything [@@deriving equal ~zero_alloc:strict]

(** The rank that a color's king and rooks start on *)
val home_rank : Piece.Color.t -> int
[@@zero_alloc strict]

val none : t
val all : t
val mem : t -> Piece.Color.t -> Side.t -> bool [@@zero_alloc strict]
val add : t -> Piece.Color.t -> Side.t -> t [@@zero_alloc strict]

(** Revokes the rights of every corner in the set *)
val revoke : t -> Bitboard.t -> t
[@@zero_alloc strict]

(** FEN field ["KQkq"] or ["-"] *)
val to_string : t -> string

val of_string : string -> (t Option_u.t[@kind bits64])
