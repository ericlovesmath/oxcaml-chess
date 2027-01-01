(** Unboxed colored piece *)

open Ox

module Color : sig
  type t =
    | White
    | Black
  [@@deriving enumerate, equal ~zero_alloc:strict]

  val flip : t -> t [@@zero_alloc strict]

  (** FEN field ["w"] or ["b"] *)
  val to_string : t -> string

  val of_string : string -> t option
end

module Kind : sig
  type t =
    | Pawn
    | Knight
    | Bishop
    | Rook
    | Queen
    | King
  [@@deriving enumerate, equal ~zero_alloc:strict]

  (** Lowercase FEN letter ['pnbrqk'] *)
  val to_char : t -> char [@@zero_alloc strict]

  (** Case-insensitive, [None] for invalid FEN *)
  val of_char : char -> t option

  (** Material value in centipawns *)
  val value : t -> i64 [@@zero_alloc strict]

  (** [Pawn = 0] up to [King = 5] *)
  val to_index : t -> i64 [@@zero_alloc strict]

  (** NOTE: Does not bounds check *)
  val unsafe_of_index : i64 -> t [@@zero_alloc strict]
end

type t =
  #{ color : Color.t
   ; kind : Kind.t
   }

(** FEN letter, uppercase for White, lowercase for Black *)
val to_char : t -> char
[@@zero_alloc strict]
