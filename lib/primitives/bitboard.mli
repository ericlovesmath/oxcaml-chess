(** Unboxed bitboard, representing a set of squares on the board *)

open Ox

type t : bits64 mod everything

val empty : t

(** Bitboard with only [square] set *)
val of_square : Square.t -> t [@@zero_alloc strict]

(** Checks if [square] is set in bitboard [t] *)
val mem : t -> Square.t -> bool
[@@zero_alloc strict]

(** Sets bit [square] on bitboard [t] *)
val set : t -> Square.t -> t [@@zero_alloc strict]

(** Intersection *)
val ( land ) : t -> t -> t [@@zero_alloc strict]

(** Union *)
val ( lor ) : t -> t -> t [@@zero_alloc strict]

(** Symmetric difference *)
val ( lxor ) : t -> t -> t [@@zero_alloc strict]

(** Difference *)
val ( - ) : t -> t -> t [@@zero_alloc strict]

(** Complement *)
val lnot : t -> t [@@zero_alloc strict]

val equal : t -> t -> bool [@@zero_alloc strict]
val is_empty : t -> bool [@@zero_alloc strict]

(** Number of squares in board ([popcnt]) *)
val count : t -> i64 [@@zero_alloc strict]

(** Member nearest to a1 (least significant bit), does not check empty *)
val lowest_square : t -> Square.t
[@@zero_alloc strict]

(** Member nearest to h8 ([most significant bit]), does not check empty *)
val highest_square : t -> Square.t
[@@zero_alloc strict]

(** Clears the member nearest to a1, leaves [empty] alone *)
val remove_lowest : t -> t
[@@zero_alloc strict]

(** Every square on rank [r]. NOTE: No bounds check, assumes [0 <= r < 8] *)
val rank_mask : int -> t
[@@zero_alloc strict]

(** Every square on file [f]. NOTE: No bounds check, assumes [0 <= f < 8] *)
val file_mask : int -> t
[@@zero_alloc strict]

module Direction : sig
  type t =
    | North
    | South
    | East
    | West
    | North_east
    | North_west
    | South_east
    | South_west
  [@@deriving enumerate]

  (** The square-index change [shift] makes in this direction *)
  val delta : t -> i64
  [@@zero_alloc strict]

  (** The way a pawn of this color pushes *)
  val forward : Piece.Color.t -> t
  [@@zero_alloc strict]
end

(** Takes one step in given direction *)
val shift : t -> Direction.t -> t
[@@zero_alloc strict]

(** Renders the board as eight ranks, rank 8 first, ['x'] for a member square and ['.']
    for an empty one, with rank and file legends. There is no trailing newline, so
    [print_endline (to_string t)] prints exactly nine lines. Debugging aid: cold path,
    allocates. *)
val to_string : t -> string
