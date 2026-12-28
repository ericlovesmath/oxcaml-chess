open Core
open Unboxed_datatypes
open Chess_primitives

type t =
  { board : Board.t
  ; to_move : Piece.Color.t
  ; castling : Castling.t
  ; en_passant : (Square.t Option_u.t[@kind bits64]) @@ global
  ; halfmove_clock : int
  ; fullmove_number : int
  }

(* TODO: Maybe I just expose [t] and also make the fields mutable *)
let board (t @ local) = t.board
let to_move (t @ local) = t.to_move
let castling (t @ local) = t.castling
let en_passant (t @ local) = t.en_passant
let halfmove_clock (t @ local) = t.halfmove_clock
let fullmove_number (t @ local) = t.fullmove_number

(* NOTE: Shortcircuiting the attack set computations actually doesn't help that much
   because of (what I assume to be) branch prediction failures, since the filter is almost
   always just showing unattacked positions. Measured no performance loss, not worth. *)

(** [occupancy] is not taken from [board], so that [is_legal] can look past a move *)
let attackers_to board ~occupancy square ~by =
  let[@inline] kind_board kind = Board.kind_board board kind in
  let open Bitboard in
  let diagonal = kind_board Bishop lor kind_board Queen in
  let straight = kind_board Rook lor kind_board Queen in
  let attackers =
    (* NOTE: the pawn direction is inverted on purpose. The White pawns attacking [square]
       are the ones a Black pawn standing on [square] would attack. *)
    Attacks.pawn (Piece.Color.flip by) (of_square square)
    land kind_board Pawn
    lor (Attacks.king square land kind_board King)
    lor (Attacks.knight square land kind_board Knight)
    lor (Attacks.bishop ~occupancy square land diagonal)
    lor (Attacks.rook ~occupancy square land straight)
  in
  attackers land Board.color_board board by
;;

let attacked_by board square ~by =
  let occupancy = Board.occupancy board in
  not (Bitboard.is_empty (attackers_to board ~occupancy square ~by))
;;

let is_attacked (t @ local) square =
  attacked_by t.board square ~by:(Piece.Color.flip t.to_move)
;;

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
  let attackers = attackers_to t.board ~occupancy king ~by:(Piece.Color.flip t.to_move) in
  (* The board still holds the captured piece *)
  Bitboard.(is_empty (attackers - captured))
;;

let fail message = failwith [%string "Position: %{message}"]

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
    if kings <> 1
    then (
      let letter = Piece.to_char #{ color; kind = King } in
      fail [%string "%{letter#Char} has %{kings#Int} kings"]));
  let back_ranks = Bitboard.(rank_mask 0 lor rank_mask 7) in
  if not (Bitboard.is_empty Bitboard.(Board.kind_board board Pawn land back_ranks))
  then fail "a pawn is on rank 1 or rank 8";
  if t.halfmove_clock < 0 then fail "halfmove clock is negative";
  if t.fullmove_number < 1 then fail "fullmove number is below 1";
  if attacked_by board (Board.king_square board (Piece.Color.flip to_move)) ~by:to_move
  then fail "the side that just moved left its king in check";
  (match t.en_passant with
   | T #(None, _) -> ()
   | T #(Some, square) -> check_en_passant board to_move square);
  check_castling board t.castling
;;

(* TODO: Expose an unchecked version? *)
let create_exn ~board ~to_move ~castling ~en_passant ~halfmove_clock ~fullmove_number =
  let t = { board; to_move; castling; en_passant; halfmove_clock; fullmove_number } in
  invariant t;
  t
;;

let start =
  create_exn
    ~board:Board.start
    ~to_move:White
    ~castling:Castling.all
    ~en_passant:((Option_u.none [@kind bits64]) ())
    ~halfmove_clock:0
    ~fullmove_number:1
;;

(* The square a double push passes over, one step ahead of where the pawn began *)
let skipped_square (color : Piece.Color.t) ~from =
  let forward : Bitboard.Direction.t =
    match color with
    | White -> North
    | Black -> South
  in
  Square.unsafe_offset from (Bitboard.Direction.delta forward)
;;

(* A move touching a corner (as origin or destination) removed castling rights there *)
let revoke_at castling square =
  match Square.rank square, Square.file square with
  | 0, 0 -> Castling.remove castling White Queenside
  | 0, 7 -> Castling.remove castling White Kingside
  | 7, 0 -> Castling.remove castling Black Queenside
  | 7, 7 -> Castling.remove castling Black Kingside
  | _, _ -> castling
;;

let%template make_move (t @ local) move =
  let us = t.to_move in
  let them = Piece.Color.flip us in
  let from = Move.from move in
  let to_ = Move.to_ move in
  let moved = Move.moved move in
  let board =
    match Move.captured move with
    | Null -> t.board
    | This kind ->
      Board.toggle_piece t.board #{ color = them; kind } (Move.captured_square move)
  in
  let board =
    match Move.promotion move with
    | Null -> Board.move_piece board #{ color = us; kind = moved } ~from ~to_
    | This promoted ->
      (* A promotion changes the piece's kind, so it cannot go through [move_piece] *)
      let board = Board.toggle_piece board #{ color = us; kind = moved } from in
      Board.toggle_piece board #{ color = us; kind = promoted } to_
  in
  let board =
    match Move.kind move with
    | Castle ->
      let #(rook_from, rook_to) = Move.castle_rook move in
      Board.move_piece board #{ color = us; kind = Rook } ~from:rook_from ~to_:rook_to
    | Normal | Double_push | En_passant -> board
  in
  { board
  ; to_move = them
  ; castling =
      (let castling =
         match moved with
         | King -> Castling.remove_color t.castling us
         | Pawn | Knight | Bishop | Rook | Queen -> t.castling
       in
       revoke_at (revoke_at castling from) to_)
  ; en_passant =
      (match Move.kind move with
       | Double_push -> (Option_u.some [@kind bits64]) (skipped_square us ~from)
       | Normal | En_passant | Castle -> (Option_u.none [@kind bits64]) ())
  ; halfmove_clock =
      (if Piece.Kind.equal moved Pawn || Move.is_capture move
       then 0
       else t.halfmove_clock + 1)
  ; fullmove_number =
      (t.fullmove_number
       +
       match us with
       | White -> 0
       | Black -> 1)
  }
  [@exclave_if_stack a]
[@@alloc a = (heap, stack)]
;;

let color_name (color : Piece.Color.t) =
  match color with
  | White -> "White"
  | Black -> "Black"
;;

let en_passant_name (target : (Square.t Option_u.t[@kind bits64])) =
  match target with
  | T #(None, _) -> "-"
  | T #(Some, square) -> Square.to_string square
;;

let to_string (t @ local) =
  let annotations =
    [ [%string "%{color_name t.to_move} to move"]
    ; [%string "castling %{t.castling#Castling}"]
    ; [%string "en passant %{en_passant_name t.en_passant}"]
    ; [%string "halfmove %{t.halfmove_clock#Int}"]
    ; [%string "fullmove %{t.fullmove_number#Int}"]
    ]
  in
  let #(annotated, rest) =
    List.split_n (Square.diagram ~f:(Board.char_at t.board)) (List.length annotations)
  in
  let annotate line annotation = [%string "%{line}   %{annotation}"] in
  String.concat_lines (List.map2_exn annotated annotations ~f:annotate @ rest)
;;

let put board color kind square =
  Board.toggle_piece board #{ color; kind } (Square.of_string_exn square)
;;

let bare_kings = put (put Board.empty White King "e1") Black King "e8"

let%expect_test "start" =
  print_endline (to_string start);
  [%expect
    {|
    8 r n b q k b n r   White to move
    7 p p p p p p p p   castling KQkq
    6 . . . . . . . .   en passant -
    5 . . . . . . . .   halfmove 0
    4 . . . . . . . .   fullmove 1
    3 . . . . . . . .
    2 P P P P P P P P
    1 R N B Q K B N R
      a b c d e f g h
    |}]
;;

let%expect_test "invariant rejects illegal states" =
  let attempt
    name
    ~board
    ?(castling = Castling.none)
    ?(ep = "-")
    ?(half = 0)
    ?(full = 1)
    ()
    =
    let result =
      try
        ignore
          (create_exn
             ~board
             ~to_move:White
             ~castling
             ~en_passant:(Square.of_string ep)
             ~halfmove_clock:half
             ~fullmove_number:full);
        "Accepted"
      with
      | Failure msg -> msg
    in
    [%sexp { case = (name : string); result : string }]
  in
  let base = bare_kings in
  [ attempt "legal" ~board:base ()
  ; attempt "negative clock" ~board:base ~half:(-1) ()
  ; attempt "fullmove 0" ~board:base ~full:0 ()
  ; attempt "ep on wrong rank" ~board:base ~ep:"e3" ()
  ; attempt "ep with no pawn" ~board:base ~ep:"e6" ()
  ; attempt "castling with no rook" ~board:base ~castling:Castling.all ()
  ; attempt "two white kings" ~board:(put base White King "d1") ()
  ; attempt "pawn on rank 8" ~board:(put base White Pawn "a8") ()
  ]
  |> Expectable.print;
  [%expect
    {|
    ┌───────────────────────┬─────────────────────────────────────────────────────┐
    │ case                  │ result                                              │
    ├───────────────────────┼─────────────────────────────────────────────────────┤
    │ legal                 │ Accepted                                            │
    │ negative clock        │ Position: halfmove clock is negative                │
    │ fullmove 0            │ Position: fullmove number is below 1                │
    │ ep on wrong rank      │ Position: en passant square e3 is on the wrong rank │
    │ ep with no pawn       │ Position: no pawn on e5 to be captured en passant   │
    │ castling with no rook │ Position: castling right K needs R on h1            │
    │ two white kings       │ Position: K has 2 kings                             │
    │ pawn on rank 8        │ Position: a pawn is on rank 1 or rank 8             │
    └───────────────────────┴─────────────────────────────────────────────────────┘
    |}]
;;
