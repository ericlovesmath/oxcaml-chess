open Core
open Ox
open I64.O

type kind =
  | Normal
  | Double_push
  | En_passant
  | Castle
[@@deriving enumerate]

type t = i64

(* Bit layout: from 6 | to_ 6 | moved 3 | captured 3 | promotion 3 | kind 2 *)

let to_shift = 6
let moved_shift = 12
let captured_shift = 15
let promotion_shift = 18
let kind_shift = 21
let absent = #6L

let index_of_move_kind = function
  | Normal -> #0L
  | Double_push -> #1L
  | En_passant -> #2L
  | Castle -> #3L
;;

let kind_by_index = Iarray.of_list all_of_kind

let[@inline] move_kind_of_index index =
  Iarray.unsafe_get kind_by_index (I64.to_int_trunc index)
;;

(* Field Accessors *)

let field t shift ~mask = (t lsr shift) land mask
let from t = Square.unsafe_of_i64 (field t 0 ~mask:#0x3FL)
let to_ t = Square.unsafe_of_i64 (field t to_shift ~mask:#0x3FL)
let[@inline] kind t = move_kind_of_index (field t kind_shift ~mask:#0x3L)

(** The three bits at [shift], holds piece kind or [absent] *)
let kind_index t shift = field t shift ~mask:#0x7L

let[@inline] moved t = Piece.Kind.unsafe_of_index (kind_index t moved_shift)

let[@inline] kind_field t shift : Piece.Kind.t or_null =
  let index = kind_index t shift in
  if index = absent then Null else This (Piece.Kind.unsafe_of_index index)
;;

let[@inline] captured t = kind_field t captured_shift
let[@inline] promotion t = kind_field t promotion_shift

let[@inline] captured_square t =
  match kind t with
  | En_passant -> Square.create ~rank:(Square.rank (from t)) ~file:(Square.file (to_ t))
  | Normal | Double_push | Castle -> to_ t
;;

(** Which way the king went on castle *)
let castle_side t : Castling.Side.t =
  match Square.file (to_ t) with
  | 6 -> Kingside
  | _ -> Queenside
;;

let castle_rook t =
  let rank = Square.rank (to_ t) in
  match castle_side t with
  | Kingside -> #(Square.create ~rank ~file:7, Square.create ~rank ~file:5)
  | Queenside -> #(Square.create ~rank ~file:0, Square.create ~rank ~file:3)
;;

(* [absent] where there is no piece *)
let[@inline] index_of_piece = function
  | Null -> absent
  | This kind -> Piece.Kind.to_index kind
;;

let[@inline] create ~from ~to_ ~moved ~captured ~promotion ~kind =
  Square.to_i64 from
  lor (Square.to_i64 to_ lsl to_shift)
  lor (Piece.Kind.to_index moved lsl moved_shift)
  lor (index_of_piece captured lsl captured_shift)
  lor (index_of_piece promotion lsl promotion_shift)
  lor (index_of_move_kind kind lsl kind_shift)
;;

(* Constructors *)

let[@inline] quiet ~moved ~from ~to_ =
  create ~from ~to_ ~moved ~captured:Null ~promotion:Null ~kind:Normal
;;

let[@inline] capture ~moved ~captured ~from ~to_ =
  create ~from ~to_ ~moved ~captured:(This captured) ~promotion:Null ~kind:Normal
;;

let double_push ~from =
  let rank =
    match Square.rank from with
    | 1 -> 3
    | _ -> 4
  in
  let to_ = Square.create ~rank ~file:(Square.file from) in
  create ~from ~to_ ~moved:Pawn ~captured:Null ~promotion:Null ~kind:Double_push
;;

let en_passant ~from ~to_ =
  create ~from ~to_ ~moved:Pawn ~captured:(This Pawn) ~promotion:Null ~kind:En_passant
;;

let castle ~color ~(side : Castling.Side.t) =
  let rank = Castling.home_rank color in
  let to_file =
    match side with
    | Kingside -> 6
    | Queenside -> 2
  in
  create
    ~from:(Square.create ~rank ~file:4)
    ~to_:(Square.create ~rank ~file:to_file)
    ~moved:King
    ~captured:Null
    ~promotion:Null
    ~kind:Castle
;;

let promote ~to_kind ~captured ~from ~to_ =
  create ~from ~to_ ~moved:Pawn ~captured ~promotion:(This to_kind) ~kind:Normal
;;

let is_capture t = kind_index t captured_shift <> absent

let to_string t =
  let promotion =
    match promotion t with
    | Null -> ""
    | This kind -> String.of_char (Piece.Kind.to_char kind)
  in
  [%string "%{from t#Square}%{to_ t#Square}%{promotion}"]
;;

(* Standard algebraic notation *)
let san move =
  match kind move with
  | Castle ->
    (match castle_side move with
     | Kingside -> "O-O"
     | Queenside -> "O-O-O")
  | Normal | Double_push | En_passant ->
    let mover =
      match moved move with
      | Pawn ->
        if is_capture move then String.of_char (Square.file_char (from move)) else ""
      | kind -> String.of_char (Char.uppercase (Piece.Kind.to_char kind))
    in
    let promotion =
      match promotion move with
      | Null -> ""
      | This kind -> [%string "=%{Char.uppercase (Piece.Kind.to_char kind)#Char}"]
    in
    let takes = if is_capture move then "x" else "" in
    [%string "%{mover}%{takes}%{to_ move#Square}%{promotion}"]
;;
