open Core
open Ox
module B = Bitboard

type t =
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

let of_pieces pieces =
  let squares ~f =
    (List.fold [@kind value_or_null bits64])
      pieces
      ~init:B.empty
      ~f:(fun squares placed ->
        if f placed.piece then B.set squares placed.square else squares)
  in
  let kind kind = squares ~f:(fun piece -> Piece.Kind.equal piece.#kind kind) in
  let color color = squares ~f:(fun piece -> Piece.Color.equal piece.#color color) in
  #{ pawns = kind Pawn
   ; knights = kind Knight
   ; bishops = kind Bishop
   ; rooks = kind Rook
   ; queens = kind Queen
   ; kings = kind King
   ; white = color White
   ; black = color Black
   ; occupancy = squares ~f:(fun _ -> true)
   }
;;

let[@inline] kind_board t (kind : Piece.Kind.t) =
  match kind with
  | Pawn -> t.#pawns
  | Knight -> t.#knights
  | Bishop -> t.#bishops
  | Rook -> t.#rooks
  | Queen -> t.#queens
  | King -> t.#kings
;;

let[@inline] color_board t (color : Piece.Color.t) =
  match color with
  | White -> t.#white
  | Black -> t.#black
;;

let[@inline] piece_board t (piece : Piece.t) =
  B.(kind_board t piece.#kind land color_board t piece.#color)
;;

let[@inline] occupancy t = t.#occupancy

let equal a b =
  B.equal a.#white b.#white
  && B.equal a.#pawns b.#pawns
  && B.equal a.#knights b.#knights
  && B.equal a.#bishops b.#bishops
  && B.equal a.#rooks b.#rooks
  && B.equal a.#queens b.#queens
  && B.equal a.#kings b.#kings
;;

let[@inline] kind_at t square : Piece.Kind.t or_null =
  if not (B.mem t.#occupancy square)
  then Null
  else if B.mem t.#pawns square
  then This Pawn
  else if B.mem t.#knights square
  then This Knight
  else if B.mem t.#bishops square
  then This Bishop
  else if B.mem t.#rooks square
  then This Rook
  else if B.mem t.#queens square
  then This Queen
  else This King
;;

let[@inline] king_square t color = B.lowest_square (piece_board t #{ color; kind = King })

let[@inline] kind_addr (board : t Addr.t @ local) (kind : Piece.Kind.t) = exclave_
  match kind with
  | Pawn -> [%addr board.#pawns] [@mode local]
  | Knight -> [%addr board.#knights] [@mode local]
  | Bishop -> [%addr board.#bishops] [@mode local]
  | Rook -> [%addr board.#rooks] [@mode local]
  | Queen -> [%addr board.#queens] [@mode local]
  | King -> [%addr board.#kings] [@mode local]
;;

let[@inline] color_addr (board : t Addr.t @ local) (color : Piece.Color.t) = exclave_
  match color with
  | White -> [%addr board.#white] [@mode local]
  | Black -> [%addr board.#black] [@mode local]
;;

(** Flips the squares in [mask] on a single bitboard *)
let[@inline] flip (addr : B.t Addr.t @ local) mask = [%addr addr := B.( lxor ) !addr mask]

(** Adds or removes [piece] on every square in [mask], so a [mask] of two squares moves it *)
let[@inline] toggle (board : t Addr.t @ local) (piece : Piece.t) mask =
  flip (kind_addr board piece.#kind) mask;
  flip (color_addr board piece.#color) mask;
  flip ([%addr board.#occupancy] [@mode local]) mask [@nontail]
;;

let[@inline] make_move (board : t Addr.t @ local) (us : Piece.Color.t) move =
  let[@inline] ours kind mask = toggle board #{ color = us; kind } mask in
  let from = B.of_square (Move.from move) in
  let to_ = B.of_square (Move.to_ move) in
  let moved = Move.moved move in
  (match Move.captured move with
   | Null -> ()
   | This kind ->
     let captured = B.of_square (Move.captured_square move) in
     toggle board #{ color = Piece.Color.flip us; kind } captured);
  (match Move.promotion move with
   | Null -> ours moved B.(from lor to_)
   | This promoted ->
     ours moved from;
     ours promoted to_);
  match Move.kind move with
  | Normal | Double_push | En_passant -> ()
  | Castle ->
    let #(rook_from, rook_to) = Move.castle_rook move in
    ours Rook B.(of_square rook_from lor of_square rook_to) [@nontail]
;;

let invariant t =
  let check condition message =
    if not condition then failwith [%string "Board.invariant: %{message}"]
  in
  let covered =
    (List.fold [@kind value_or_null bits64])
      Piece.Kind.all
      ~init:B.empty
      ~f:(fun acc kind -> B.(acc lor kind_board t kind))
  in
  let count =
    (List.fold [@kind value_or_null bits64]) Piece.Kind.all ~init:#0L ~f:(fun acc kind ->
      I64.O.(acc + B.count (kind_board t kind)))
  in
  check (B.is_empty B.(t.#white land t.#black)) "a square is both white and black";
  check
    (B.equal t.#occupancy B.(t.#white lor t.#black))
    "occupancy is not white lor black";
  check
    (B.equal covered t.#occupancy)
    "the kind boards do not cover exactly the occupied squares";
  check I64.O.(count = B.count t.#occupancy) "two kinds share a square"
;;

let char_at t square =
  match kind_at t square with
  | Null -> '.'
  | This kind ->
    Piece.to_char #{ color = (if B.mem t.#white square then White else Black); kind }
;;

let to_string t = String.concat_lines (Square.diagram ~f:(char_at t))

let start =
  let ranks a b = B.(rank_mask a lor rank_mask b) in
  let back_files a b = B.(ranks 0 7 land (file_mask a lor file_mask b)) in
  #{ pawns = ranks 1 6
   ; knights = back_files 1 6
   ; bishops = back_files 2 5
   ; rooks = back_files 0 7
   ; queens = back_files 3 3
   ; kings = back_files 4 4
   ; white = ranks 0 1
   ; black = ranks 6 7
   ; occupancy = B.(ranks 0 1 lor ranks 6 7)
   }
;;
