(* Shared by the tests, which [open] it *)

open Core
open Ox
open Unboxed_datatypes
open Oxcaml_chess

module Fens = struct
  let startpos = "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"

  (* From [https://chessprogramming.org/Perft_Results], which has their perft counts *)
  let kiwipete = "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1"
  let endgame = "8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1"
  let promotions = "r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1"
  let tricky = "rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8"
  let midgame = "r4rk1/1pp1qppp/p1np1n2/2b1p1B1/2B1P1b1/P1NP1N2/1PP1QPPP/R4RK1 w - - 0 10"

  (* Written for one kind of move *)
  let castling = "r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1"
  let en_passant = "rnbqkbnr/ppp1pppp/8/3pP3/8/8/PPPP1PPP/RNBQKBNR w KQkq d6 0 3"

  (* The bishop is pinned, so it has a capture that is generated but not legal *)
  let pinned = "4r1k1/P7/8/3p4/2P1B3/8/8/4K3 w - - 0 1"
end

let sq = Square.of_string_exn

(** Finds a move by its UCI name, such as ["e2e4"] *)
let move position uci : Move.t =
  match Movegen.find position uci with
  | T #(Some, move) -> move
  | T #(None, _) ->
    (match failwith [%string "no move %{uci} in %{Fen.of_position position}"] with
     | (_ : Nothing.t) -> .)
;;

let san_or_none (move : (Move.t Option_u.t[@kind bits64])) =
  match move with
  | T #(None, _) -> "none"
  | T #(Some, move) -> Move.san move
;;

let list_of_movelist moves =
  (List.init [@kind bits64])
    (I64.to_int_trunc (Movelist.length moves))
    ~f:(fun i -> Movelist.get moves (I64.of_int i))
;;

let sans = (List.map [@kind bits64 value_or_null]) ~f:Move.san
let is_noisy move = Move.is_capture move || Or_null.is_this (Move.promotion move)

(** Every move that [generate] gives *)
let generate_list ?(generate = Movegen.generate) position =
  let moves = Movelist.create () in
  generate position ~into:moves;
  list_of_movelist moves
;;

(** Why a FEN is rejected, or ["Accepted"] *)
let verdict fen =
  match Fen.to_position fen with
  | Ok _ -> "Accepted"
  | Error message -> message
;;

(** ["Na1"] is a white knight on a1, and ["na1"] a black one *)
let piece s : Board.placed =
  let color : Piece.Color.t = if Char.is_uppercase s.[0] then White else Black in
  let kind = Option.value_exn (Piece.Kind.of_char s.[0]) in
  { piece = #{ color; kind }; square = sq (String.drop_prefix s 1) }
;;

let board pieces = Board.of_pieces (List.map pieces ~f:piece)

module Diagram = struct
  (** One side's moves on one board: the mover's letter where it starts, [*] where it
      lands and [x] on a pawn taken en passant *)
  let moves ~color (moves : (Move.t List.t[@kind bits64])) =
    let symbol square =
      let at square_of =
        (List.filter [@kind bits64]) moves ~f:(fun move ->
          Square.equal (square_of move) square)
      in
      match at Move.from, at Move.to_, at Move.captured_square with
      | move :: _, _, _ -> Piece.to_char #{ color; kind = Move.moved move }
      | [], _ :: _, _ -> '*'
      | [], [], _ :: _ -> 'x'
      | [], [], [] -> '.'
    in
    String.concat_lines (Square.diagram ~f:symbol)
  ;;

  let print_side_by_side left right =
    List.iter2_exn (String.split_lines left) (String.split_lines right) ~f:(fun l r ->
      print_endline [%string "  %{String.pad_right l ~len:17}   %{r}"])
  ;;
end
