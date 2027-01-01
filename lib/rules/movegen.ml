open Core
open Ox
open Chess_primitives
open I64.O
module B = Bitboard
module D = Bitboard.Direction

let[@inline] step (position @ local) ~moved ~from ~to_ =
  match Board.kind_at (Position.board position) to_ with
  | Null -> Move.quiet ~moved ~from ~to_
  | This captured -> Move.capture ~moved ~captured ~from ~to_
;;

(* TODO: [Pawn] is unreachable, probably should handle that properly... *)
let[@inline] attacks_of ~occupancy ~kind square =
  match (kind : Piece.Kind.t) with
  | Knight -> Attacks.knight square
  | Bishop -> Attacks.bishop ~occupancy square
  | Rook -> Attacks.rook ~occupancy square
  | Queen -> Attacks.queen ~occupancy square
  | King -> Attacks.king square
  | Pawn -> B.empty
;;

let[@inline] emit_kind (position @ local) (moves @ local) ~targets kind =
  let board = Position.board position in
  let color = Position.to_move position in
  let occupancy = Board.occupancy board in
  let mutable pieces = Board.piece_board board #{ color; kind } in
  while not (B.is_empty pieces) do
    let from = B.lowest_square pieces in
    let mutable reached = B.(attacks_of ~occupancy ~kind from land targets) in
    while not (B.is_empty reached) do
      let to_ = B.lowest_square reached in
      Movelist.push moves (step position ~moved:kind ~from ~to_);
      reached <- B.remove_lowest reached
    done;
    pieces <- B.remove_lowest pieces
  done
;;

(** Every move but the pawns' and castling that lands in [targets] *)
let emit_pieces (position @ local) (moves @ local) ~targets =
  emit_kind position moves ~targets Knight;
  emit_kind position moves ~targets Bishop;
  emit_kind position moves ~targets Rook;
  emit_kind position moves ~targets Queen;
  emit_kind position moves ~targets King
;;

(** A pawn never moves backwards, so reaching either back rank is a promotion *)
let back_ranks = B.(rank_mask 0 lor rank_mask 7)

let emit_promotions (position @ local) (moves @ local) ~from ~to_ =
  let captured = Board.kind_at (Position.board position) to_ in
  let[@inline] promote to_kind =
    Movelist.push moves (Move.promote ~to_kind ~captured ~from ~to_)
  in
  promote Queen;
  promote Rook;
  promote Bishop;
  promote Knight [@nontail]
;;

(** Pawns move as a set, so each origin is found by stepping [delta] back *)
let emit_pawns (position @ local) (moves @ local) arrived ~delta =
  let mutable arrived = arrived in
  while not (B.is_empty arrived) do
    let to_ = B.lowest_square arrived in
    let from = Square.unsafe_offset to_ (-delta) in
    if B.mem back_ranks to_
    then emit_promotions position moves ~from ~to_
    else if B.mem (Position.en_passant position) to_
    then Movelist.push moves (Move.en_passant ~from ~to_)
    else if I64.abs delta = #16L
    then Movelist.push moves (Move.double_push ~from)
    else Movelist.push moves (step position ~moved:Pawn ~from ~to_);
    arrived <- B.remove_lowest arrived
  done
;;

let emit_noisy_pawns (position @ local) (moves @ local) =
  let board = Position.board position in
  let to_move = Position.to_move position in
  let pawns = Board.piece_board board #{ color = to_move; kind = Pawn } in
  let them = Board.color_board board (Piece.Color.flip to_move) in
  let capturable = B.(them lor Position.en_passant position) in
  let forward = D.forward to_move in
  let ahead = D.delta forward in
  let advanced = B.shift pawns forward in
  let promoted = B.((advanced land back_ranks) - Board.occupancy board) in
  let east = B.(shift advanced D.East land capturable) in
  let west = B.(shift advanced D.West land capturable) in
  emit_pawns position moves promoted ~delta:ahead;
  emit_pawns position moves east ~delta:(ahead + D.delta D.East);
  emit_pawns position moves west ~delta:(ahead + D.delta D.West)
;;

let emit_quiet_pawns (position @ local) (moves @ local) =
  let board = Position.board position in
  let to_move = Position.to_move position in
  let pawns = Board.piece_board board #{ color = to_move; kind = Pawn } in
  let vacant = B.lnot (Board.occupancy board) in
  let forward = D.forward to_move in
  let ahead = D.delta forward in
  let staging =
    match (to_move : Piece.Color.t) with
    | White -> 2
    | Black -> 5
  in
  (* Push twice and keep what lands rather than testing home ranks *)
  let pushed = B.(shift pawns forward land vacant) in
  let pushed_twice = B.(shift (pushed land rank_mask staging) forward land vacant) in
  emit_pawns position moves B.(pushed - back_ranks) ~delta:ahead;
  emit_pawns position moves pushed_twice ~delta:(ahead * #2L)
;;

let rec none_attacked (position @ local) squares =
  B.is_empty squares
  || ((not (Position.is_attacked position (B.lowest_square squares)))
      && none_attacked position (B.remove_lowest squares))
;;

let file_b = B.file_mask 1
let file_c = B.file_mask 2
let file_d = B.file_mask 3
let file_e = B.file_mask 4
let file_f = B.file_mask 5
let file_g = B.file_mask 6

let emit_castle (position @ local) moves ~side =
  let to_move = Position.to_move position in
  let #(between, crossed) =
    match (side : Castling.Side.t) with
    | Kingside -> #(B.(file_f lor file_g), B.(file_e lor file_f lor file_g))
    | Queenside -> #(B.(file_b lor file_c lor file_d), B.(file_c lor file_d lor file_e))
  in
  let back = B.rank_mask (Castling.home_rank to_move) in
  if Castling.mem (Position.castling position) to_move side
     && B.is_empty B.(between land back land Board.occupancy (Position.board position))
     && none_attacked position B.(crossed land back)
  then Movelist.push moves (Move.castle ~color:to_move ~side)
;;

let emit_quiets (position @ local) (moves @ local) =
  let vacant = B.lnot (Board.occupancy (Position.board position)) in
  emit_quiet_pawns position moves;
  emit_pieces position moves ~targets:vacant;
  emit_castle position moves ~side:Kingside;
  emit_castle position moves ~side:Queenside
;;

let generate_noisy position ~into:moves =
  let them = Piece.Color.flip (Position.to_move position) in
  let targets = Board.color_board (Position.board position) them in
  Movelist.clear moves;
  emit_noisy_pawns position moves;
  emit_pieces position moves ~targets
;;

let generate_quiets position ~into:moves =
  Movelist.clear moves;
  emit_quiets position moves
;;

(* TODO: Generate legally, not pseudolegally, which would be faster... *)
let generate position ~into:moves =
  generate_noisy position ~into:moves;
  emit_quiets position moves
;;

let find (position @ local) token =
  let moves = Movelist.create () in
  generate position ~into:moves;
  Movelist.find moves ~f:(fun move ->
    String.equal (Move.to_string move) token && Position.is_legal position move)
  [@nontail]
;;
