(** A square on the board, indexed [rank * 8 + file], so a1 = 0, h1 = 7, a8 = 56 and h8
    = 63. This is the indexing [Bitboard] uses for its bits. *)

open Core
open Ox
open Unboxed_datatypes

type t : bits64 mod everything [@@deriving equal ~zero_alloc:strict]

val all : (t List.t[@kind bits64])

(** [create ~rank:3 ~file:4] is [e4]. NOTE: No bounds check. *)
val create : rank:int -> file:int -> t
[@@zero_alloc strict]

(** [rank (create ~rank ~file) = rank] *)
val rank : t -> int [@@zero_alloc strict]

(** [file (create ~rank ~file) = file] *)
val file : t -> int [@@zero_alloc strict]

(** The same file seen from the other side, so e4 is e5 *)
val flip_rank : t -> t
[@@zero_alloc strict]

val unsafe_of_i64 : i64 -> t [@@zero_alloc strict]

(** The index, from 0 to 63 *)
val to_i64 : t -> i64 [@@zero_alloc strict]

(** Moves by a [Bitboard.Direction.delta] *)
val unsafe_offset : t -> i64 -> t
[@@zero_alloc strict]

(** The letter of the file, ['a'] to ['h'] *)
val file_char : t -> char

(** Algebraic notation, such as ["e4"] *)
val to_string : t -> string

val of_string : string -> (t Option_u.t[@kind bits64])
val of_string_exn : string -> t

(** The lines of a board drawn from White's side, with [f] choosing each square's symbol *)
val diagram : f:(t -> char) -> string list
