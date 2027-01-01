open Core
open Ox
open Unboxed_datatypes
open Chess_primitives

(* NOTE: [board] is only mutable so that [make_move] can update its fresh copy in place *)
type t =
  { mutable board : Board.t
  ; to_move : Piece.Color.t
  ; castling : Castling.t
  ; en_passant : Bitboard.t
  ; halfmove_clock : i64
  ; fullmove_number : i64
  ; previous : t or_null (** [Null] after an irreversible move *)
  }

(* TODO: Maybe I just expose [t] and also make the fields mutable *)
let[@inline] board (t @ local) = t.board
let[@inline] to_move (t @ local) = t.to_move
let[@inline] castling (t @ local) = t.castling
let[@inline] en_passant (t @ local) = t.en_passant
let[@inline] halfmove_clock (t @ local) = t.halfmove_clock
let[@inline] fullmove_number (t @ local) = t.fullmove_number

(* NOTE: Shortcircuiting the attack set computations actually doesn't help that much
   because of (what I assume to be) branch prediction failures, since the filter is almost
   always just showing unattacked positions. Measured no performance loss, not worth. *)

(** [occupancy] is not taken from [t], so that [is_legal] can look past a move *)
let attackers_to (t @ local) ~occupancy square ~by =
  let open Bitboard in
  let diagonal = Attacks.bishop ~occupancy square in
  let straight = Attacks.rook ~occupancy square in
  let[@inline] kind_board kind = Board.kind_board t.board kind in
  let attackers =
    (* NOTE: the pawn direction is inverted on purpose. The White pawns attacking [square]
       are the ones a Black pawn standing on [square] would attack. *)
    Attacks.pawn (Piece.Color.flip by) (of_square square)
    land kind_board Pawn
    lor (Attacks.king square land kind_board King)
    lor (Attacks.knight square land kind_board Knight)
    lor (diagonal land (kind_board Bishop lor kind_board Queen))
    lor (straight land (kind_board Rook lor kind_board Queen))
  in
  attackers land Board.color_board t.board by
;;

let attacked_by (t @ local) square ~by =
  let occupancy = Board.occupancy t.board in
  not (Bitboard.is_empty (attackers_to t ~occupancy square ~by))
;;

let is_attacked (t @ local) square = attacked_by t square ~by:(Piece.Color.flip t.to_move)
let in_check (t @ local) = is_attacked t (Board.king_square t.board t.to_move)

let is_legal (t @ local) move =
  let from = Move.from move in
  let to_ = Move.to_ move in
  let captured = Bitboard.of_square (Move.captured_square move) in
  let occupancy =
    Bitboard.(set (Board.occupancy t.board - of_square from - captured) to_)
  in
  let king =
    match Move.moved move with
    | King -> to_
    | Pawn | Knight | Bishop | Rook | Queen -> Board.king_square t.board t.to_move
  in
  let attackers = attackers_to t ~occupancy king ~by:(Piece.Color.flip t.to_move) in
  (* The board still holds the captured piece *)
  Bitboard.(is_empty (attackers - captured))
;;

(** Keeps [target] only if [capturer] can legally capture en passant there. [t] is from
    before or after the double push. *)
let legal_en_passant (t @ local) ~capturer target =
  let pusher = Piece.Color.flip capturer in
  let king = Board.king_square t.board capturer in
  let pawns = Board.piece_board t.board #{ color = capturer; kind = Pawn } in
  let capturers = Bitboard.(Attacks.pawn pusher target land pawns) in
  let push_squares = Bitboard.(shift target North lor shift target South) in
  let is_safe from =
    let open Bitboard in
    let occupancy =
      (Board.occupancy t.board - push_squares - of_square from) lor target
    in
    is_empty (attackers_to t ~occupancy king ~by:pusher - push_squares)
  in
  let is_legal =
    (not (Bitboard.is_empty capturers))
    && (is_safe (Bitboard.lowest_square capturers)
        || is_safe (Bitboard.highest_square capturers))
  in
  if is_legal then target else Bitboard.empty
;;

let fail message = failwith [%string "Position: %{message}"]

(** Checks position only has potentially valid number of pieces *)
let check_piece_counts board color =
  let beyond initial kind =
    I64.(max #0L O.(Bitboard.count (Board.piece_board board #{ color; kind }) - initial))
  in
  let pawns_used =
    I64.O.(
      beyond #0L Pawn
      + beyond #2L Knight
      + beyond #2L Bishop
      + beyond #2L Rook
      + beyond #1L Queen)
  in
  if I64.O.(pawns_used > #8L) then fail "more promoted pieces than missing pawns"
;;

let check_en_passant board (to_move : Piece.Color.t) square =
  let target_rank, pawn_rank, pawn_color =
    match to_move with
    | White -> 5, 4, Piece.Color.Black
    | Black -> 2, 3, White
  in
  if Square.rank square <> target_rank
  then fail [%string "en passant square %{square#Square} is on the wrong rank"];
  if Bitboard.mem (Board.occupancy board) square
  then fail [%string "en passant square %{square#Square} is occupied"];
  let pawn = Square.create ~rank:pawn_rank ~file:(Square.file square) in
  if not
       (Bitboard.mem (Board.piece_board board #{ color = pawn_color; kind = Pawn }) pawn)
  then fail [%string "no pawn on %{pawn#Square} to be captured en passant"]
;;

(* NOTE: Castling doesn't check if the king/rook has already moved *)
let check_castling board castling =
  let%with.tilde color = List.iter Piece.Color.all in
  let%with.tilde side = List.iter Castling.Side.all in
  let needs kind square =
    let piece : Piece.t = #{ color; kind } in
    if not (Bitboard.mem (Board.piece_board board piece) square)
    then (
      let right = Castling.(add none color side) in
      let letter = Piece.to_char piece in
      fail
        [%string
          "castling right %{right#Castling} needs %{letter#Char} on %{square#Square}"])
  in
  if Castling.mem castling color side
  then (
    let castle = Move.castle ~color ~side in
    let #(rook, _) = Move.castle_rook castle in
    needs King (Move.from castle);
    needs Rook rook)
;;

let invariant (t @ local) =
  let board = t.board in
  let to_move = t.to_move in
  Board.invariant board;
  List.iter Piece.Color.all ~f:(fun color ->
    let kings = Bitboard.count (Board.piece_board board #{ color; kind = King }) in
    if I64.O.(kings <> #1L)
    then (
      let letter = Piece.to_char #{ color; kind = King } in
      fail [%string "%{letter#Char} has %{kings#I64} kings"]);
    check_piece_counts board color);
  let back_ranks = Bitboard.(rank_mask 0 lor rank_mask 7) in
  if not (Bitboard.is_empty Bitboard.(Board.kind_board board Pawn land back_ranks))
  then fail "a pawn is on rank 1 or rank 8";
  if I64.O.(t.halfmove_clock < #0L) then fail "halfmove clock is negative";
  if I64.O.(t.fullmove_number < #1L) then fail "fullmove number is below 1";
  if attacked_by t (Board.king_square board (Piece.Color.flip to_move)) ~by:to_move
  then fail "the side that just moved left its king in check";
  if not (Bitboard.is_empty t.en_passant)
  then check_en_passant board to_move (Bitboard.lowest_square t.en_passant);
  check_castling board t.castling
;;

(* TODO: Expose an unchecked version? *)
let create_exn ~board ~to_move ~castling ~en_passant ~halfmove_clock ~fullmove_number =
  let en_passant =
    match (en_passant : (Square.t Option_u.t[@kind bits64])) with
    | T #(None, _) -> Bitboard.empty
    | T #(Some, square) -> Bitboard.of_square square
  in
  let t =
    { board
    ; to_move
    ; castling
    ; en_passant
    ; halfmove_clock
    ; fullmove_number
    ; previous = Null
    }
  in
  invariant t;
  { t with en_passant = legal_en_passant t ~capturer:to_move en_passant }
;;

let start =
  create_exn
    ~board:Board.start
    ~to_move:White
    ~castling:Castling.all
    ~en_passant:((Option_u.none [@kind bits64]) ())
    ~halfmove_clock:#0L
    ~fullmove_number:#1L
;;

let is_same (a @ local) (b @ local) =
  Piece.Color.equal a.to_move b.to_move
  && Board.equal a.board b.board
  && Castling.equal a.castling b.castling
  && Bitboard.equal a.en_passant b.en_passant
;;

let is_repetition (t @ local) =
  let rec is_among (previous : t or_null @ local) =
    match previous with
    | Null -> false
    | This earlier -> is_same t earlier || is_among earlier.previous
  in
  is_among t.previous [@nontail]
;;

let%template make_move (t @ m) move =
  let us = t.to_move in
  let from = Move.from move in
  let to_ = Move.to_ move in
  let moved = Move.moved move in
  let left =
    match moved with
    | King -> Bitboard.rank_mask (Castling.home_rank us)
    | Pawn | Knight | Bishop | Rook | Queen -> Bitboard.of_square from
  in
  let en_passant =
    match Move.kind move with
    | Double_push ->
      Bitboard.(shift (of_square from) (Direction.forward us))
      |> legal_en_passant t ~capturer:(Piece.Color.flip us)
    | Normal | En_passant | Castle -> Bitboard.empty
  in
  let is_irreversible = Piece.Kind.equal moved Pawn || Move.is_capture move in
  let halfmove_clock = if is_irreversible then #0L else I64.O.(t.halfmove_clock + #1L) in
  let previous = if is_irreversible then Null else This t in
  let fullmove_number =
    match us with
    | White -> t.fullmove_number
    | Black -> I64.O.(t.fullmove_number + #1L)
  in
  let castling = Castling.revoke t.castling (Bitboard.set left to_) in
  let to_move = Piece.Color.flip us in
  (let after =
     { t with to_move; castling; en_passant; halfmove_clock; fullmove_number; previous }
   in
   Board.make_move ([%addr after.board] [@mode local]) us move;
   after)
  [@exclave_if_local m ~reasons:[ May_return_local ]]
[@@alloc a @ m = (heap @ global, stack @ local)]
;;

let color_name (color : Piece.Color.t) =
  match color with
  | White -> "White"
  | Black -> "Black"
;;

let en_passant_to_string (t @ local) =
  if Bitboard.is_empty t.en_passant
  then "-"
  else Square.to_string (Bitboard.lowest_square t.en_passant)
;;

let to_string (t @ local) =
  let annotations =
    [ [%string "%{color_name t.to_move} to move"]
    ; [%string "castling %{t.castling#Castling}"]
    ; [%string "en passant %{en_passant_to_string t}"]
    ; [%string "halfmove %{t.halfmove_clock#I64}"]
    ; [%string "fullmove %{t.fullmove_number#I64}"]
    ]
  in
  let #(annotated, rest) =
    List.split_n (Square.diagram ~f:(Board.char_at t.board)) (List.length annotations)
  in
  let annotate line annotation = [%string "%{line}   %{annotation}"] in
  String.concat_lines (List.map2_exn annotated annotations ~f:annotate @ rest)
;;
