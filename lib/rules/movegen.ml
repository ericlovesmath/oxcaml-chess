open Core
open Ox
open Chess_primitives
open I64.O
module B = Bitboard
module D = Bitboard.Direction

let[@inline] iter squares ~(f @ local) =
  let mutable squares = squares in
  while not (B.is_empty squares) do
    f (B.lowest_square squares);
    squares <- B.remove_lowest squares
  done
;;

let[@inline] step board ~moved ~from ~to_ =
  match Board.kind_at board to_ with
  | Null -> Move.quiet ~moved ~from ~to_
  | This captured -> Move.capture ~moved ~captured ~from ~to_
;;

(* TODO: [Pawn] is unreachable, probably should handle that properly... *)
let attacks_of ~occupancy ~kind square =
  match (kind : Piece.Kind.t) with
  | Knight -> Attacks.knight square
  | Bishop -> Attacks.bishop ~occupancy square
  | Rook -> Attacks.rook ~occupancy square
  | Queen -> Attacks.queen ~occupancy square
  | King -> Attacks.king square
  | Pawn -> B.empty
;;

(** Every move but the pawns' and castling that lands in [targets] *)
let emit_pieces (position @ local) ~targets (moves @ local) =
  let board = Position.board position in
  let color = Position.to_move position in
  let occupancy = Board.occupancy board in
  let emit_from kind from =
    iter
      B.(attacks_of ~occupancy ~kind from land targets)
      ~f:(fun to_ -> Movelist.push moves (step board ~moved:kind ~from ~to_)) [@nontail]
  in
  let emit kind =
    iter
      (Board.piece_board board #{ color; kind })
      ~f:(fun from -> emit_from kind from) [@nontail]
  in
  emit Knight;
  emit Bishop;
  emit Rook;
  emit Queen;
  emit King [@nontail]
;;

(* A pawn never moves backwards, so reaching either back rank is a promotion *)
let back_ranks = B.(rank_mask 0 lor rank_mask 7)

let emit_noisy_pawns (position @ local) (moves @ local) =
  let board = Position.board position in
  let to_move = Position.to_move position in
  let en_passant = Position.en_passant position in
  let pawns = Board.piece_board board #{ color = to_move; kind = Pawn } in
  let them = Board.color_board board (Piece.Color.flip to_move) in
  let forward = D.forward to_move in
  (* Destinations *)
  let advanced = B.shift pawns forward in
  let east = B.shift advanced D.East
  and west = B.shift advanced D.West in
  (* Step back to each origin *)
  let ahead = D.delta forward in
  let ahead_east = ahead + D.delta D.East
  and ahead_west = ahead + D.delta D.West in
  let advance delta to_ =
    let from = Square.unsafe_offset to_ (-delta) in
    if B.mem back_ranks to_
    then (
      let captured = Board.kind_at board to_ in
      let promote to_kind =
        Movelist.push moves (Move.promote ~to_kind ~captured ~from ~to_)
      in
      (* Trying Queen promotion first because... that seems reasonably better *)
      promote Queen;
      promote Rook;
      promote Bishop;
      promote Knight [@nontail])
    else Movelist.push moves (step board ~moved:Pawn ~from ~to_)
  in
  let pass delta to_ =
    Movelist.push moves (Move.en_passant ~from:(Square.unsafe_offset to_ (-delta)) ~to_)
  in
  iter
    B.((advanced land back_ranks) - Board.occupancy board)
    ~f:(fun to_ -> advance ahead to_);
  iter B.(east land them) ~f:(fun to_ -> advance ahead_east to_);
  iter B.(west land them) ~f:(fun to_ -> advance ahead_west to_);
  iter B.(east land en_passant) ~f:(fun to_ -> pass ahead_east to_);
  iter B.(west land en_passant) ~f:(fun to_ -> pass ahead_west to_) [@nontail]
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
  iter
    B.(pushed - back_ranks)
    ~f:(fun to_ ->
      let from = Square.unsafe_offset to_ (-ahead) in
      Movelist.push moves (Move.quiet ~moved:Pawn ~from ~to_));
  iter pushed_twice ~f:(fun to_ ->
    let from = Square.unsafe_offset to_ (-(ahead * #2L)) in
    Movelist.push moves (Move.double_push ~from))
  [@nontail]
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

let emit_castle (position @ local) ~side moves =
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
  emit_pieces position ~targets:vacant moves;
  emit_castle position ~side:Kingside moves;
  emit_castle position ~side:Queenside moves
;;

let generate_noisy position ~into:moves =
  let them = Piece.Color.flip (Position.to_move position) in
  Movelist.clear moves;
  emit_noisy_pawns position moves;
  emit_pieces position ~targets:(Board.color_board (Position.board position) them) moves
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
  Movelist.find moves ~f:(fun move -> String.equal (Move.to_string move) token) [@nontail]
;;
