open Core
open Oxcaml_chess
open Common

let attacks_of ~occupancy ({ piece = #{ color; kind }; square } : Board.placed) =
  match kind with
  | Pawn -> Attacks.pawn color (Bitboard.of_square square)
  | Knight -> Attacks.knight square
  | Bishop -> Attacks.bishop ~occupancy square
  | Rook -> Attacks.rook ~occupancy square
  | Queen -> Attacks.queen ~occupancy square
  | King -> Attacks.king square
;;

let show pieces color =
  let pieces = List.map pieces ~f:piece in
  let board = Board.of_pieces pieces in
  let attacked =
    pieces
    |> List.filter ~f:(fun ({ piece; _ } : Board.placed) ->
      Piece.Color.equal piece.#color color)
    |> (List.fold [@kind value_or_null bits64]) ~init:Bitboard.empty ~f:(fun acc piece ->
      Bitboard.(acc lor attacks_of ~occupancy:(Board.occupancy board) piece))
  in
  Diagram.print_side_by_side (Board.to_string board) (Bitboard.to_string attacked);
  print_endline ""
;;

let%expect_test "knight moves" =
  List.iter [ "Na1"; "Nb1"; "Nd4"; "Nh8" ] ~f:(fun knight -> show [ knight ] White);
  [%expect
    {|
    8 . . . . . . . .   8 . . . . . . . .
    7 . . . . . . . .   7 . . . . . . . .
    6 . . . . . . . .   6 . . . . . . . .
    5 . . . . . . . .   5 . . . . . . . .
    4 . . . . . . . .   4 . . . . . . . .
    3 . . . . . . . .   3 . x . . . . . .
    2 . . . . . . . .   2 . . x . . . . .
    1 N . . . . . . .   1 . . . . . . . .
      a b c d e f g h     a b c d e f g h

    8 . . . . . . . .   8 . . . . . . . .
    7 . . . . . . . .   7 . . . . . . . .
    6 . . . . . . . .   6 . . . . . . . .
    5 . . . . . . . .   5 . . . . . . . .
    4 . . . . . . . .   4 . . . . . . . .
    3 . . . . . . . .   3 x . x . . . . .
    2 . . . . . . . .   2 . . . x . . . .
    1 . N . . . . . .   1 . . . . . . . .
      a b c d e f g h     a b c d e f g h

    8 . . . . . . . .   8 . . . . . . . .
    7 . . . . . . . .   7 . . . . . . . .
    6 . . . . . . . .   6 . . x . x . . .
    5 . . . . . . . .   5 . x . . . x . .
    4 . . . N . . . .   4 . . . . . . . .
    3 . . . . . . . .   3 . x . . . x . .
    2 . . . . . . . .   2 . . x . x . . .
    1 . . . . . . . .   1 . . . . . . . .
      a b c d e f g h     a b c d e f g h

    8 . . . . . . . N   8 . . . . . . . .
    7 . . . . . . . .   7 . . . . . x . .
    6 . . . . . . . .   6 . . . . . . x .
    5 . . . . . . . .   5 . . . . . . . .
    4 . . . . . . . .   4 . . . . . . . .
    3 . . . . . . . .   3 . . . . . . . .
    2 . . . . . . . .   2 . . . . . . . .
    1 . . . . . . . .   1 . . . . . . . .
      a b c d e f g h     a b c d e f g h
    |}]
;;

let%expect_test "king moves" =
  List.iter [ "Ka1"; "Kd4"; "Kh8" ] ~f:(fun king -> show [ king ] White);
  [%expect
    {|
    8 . . . . . . . .   8 . . . . . . . .
    7 . . . . . . . .   7 . . . . . . . .
    6 . . . . . . . .   6 . . . . . . . .
    5 . . . . . . . .   5 . . . . . . . .
    4 . . . . . . . .   4 . . . . . . . .
    3 . . . . . . . .   3 . . . . . . . .
    2 . . . . . . . .   2 x x . . . . . .
    1 K . . . . . . .   1 . x . . . . . .
      a b c d e f g h     a b c d e f g h

    8 . . . . . . . .   8 . . . . . . . .
    7 . . . . . . . .   7 . . . . . . . .
    6 . . . . . . . .   6 . . . . . . . .
    5 . . . . . . . .   5 . . x x x . . .
    4 . . . K . . . .   4 . . x . x . . .
    3 . . . . . . . .   3 . . x x x . . .
    2 . . . . . . . .   2 . . . . . . . .
    1 . . . . . . . .   1 . . . . . . . .
      a b c d e f g h     a b c d e f g h

    8 . . . . . . . K   8 . . . . . . x .
    7 . . . . . . . .   7 . . . . . . x x
    6 . . . . . . . .   6 . . . . . . . .
    5 . . . . . . . .   5 . . . . . . . .
    4 . . . . . . . .   4 . . . . . . . .
    3 . . . . . . . .   3 . . . . . . . .
    2 . . . . . . . .   2 . . . . . . . .
    1 . . . . . . . .   1 . . . . . . . .
      a b c d e f g h     a b c d e f g h
    |}]
;;

let%expect_test "pawns" =
  let pawns = [ "Pa2"; "Pd2"; "Ph2"; "pa7"; "pd7"; "ph7" ] in
  show pawns White;
  show pawns Black;
  [%expect
    {|
    8 . . . . . . . .   8 . . . . . . . .
    7 p . . p . . . p   7 . . . . . . . .
    6 . . . . . . . .   6 . . . . . . . .
    5 . . . . . . . .   5 . . . . . . . .
    4 . . . . . . . .   4 . . . . . . . .
    3 . . . . . . . .   3 . x x . x . x .
    2 P . . P . . . P   2 . . . . . . . .
    1 . . . . . . . .   1 . . . . . . . .
      a b c d e f g h     a b c d e f g h

    8 . . . . . . . .   8 . . . . . . . .
    7 p . . p . . . p   7 . . . . . . . .
    6 . . . . . . . .   6 . x x . x . x .
    5 . . . . . . . .   5 . . . . . . . .
    4 . . . . . . . .   4 . . . . . . . .
    3 . . . . . . . .   3 . . . . . . . .
    2 P . . P . . . P   2 . . . . . . . .
    1 . . . . . . . .   1 . . . . . . . .
      a b c d e f g h     a b c d e f g h
    |}]
;;

let%expect_test "ray pieces" =
  show [ "Rd4"; "pd6"; "pb4"; "pf7" ] White;
  show [ "Bd4"; "pf6"; "pb6"; "pg4" ] White;
  show [ "Qd4"; "pd6"; "pb4"; "pf6"; "pb6" ] White;
  show [ "Ra1" ] White;
  [%expect
    {|
    8 . . . . . . . .   8 . . . . . . . .
    7 . . . . . p . .   7 . . . . . . . .
    6 . . . p . . . .   6 . . . x . . . .
    5 . . . . . . . .   5 . . . x . . . .
    4 . p . R . . . .   4 . x x . x x x x
    3 . . . . . . . .   3 . . . x . . . .
    2 . . . . . . . .   2 . . . x . . . .
    1 . . . . . . . .   1 . . . x . . . .
      a b c d e f g h     a b c d e f g h

    8 . . . . . . . .   8 . . . . . . . .
    7 . . . . . . . .   7 . . . . . . . .
    6 . p . . . p . .   6 . x . . . x . .
    5 . . . . . . . .   5 . . x . x . . .
    4 . . . B . . p .   4 . . . . . . . .
    3 . . . . . . . .   3 . . x . x . . .
    2 . . . . . . . .   2 . x . . . x . .
    1 . . . . . . . .   1 x . . . . . x .
      a b c d e f g h     a b c d e f g h

    8 . . . . . . . .   8 . . . . . . . .
    7 . . . . . . . .   7 . . . . . . . .
    6 . p . p . p . .   6 . x . x . x . .
    5 . . . . . . . .   5 . . x x x . . .
    4 . p . Q . . . .   4 . x x . x x x x
    3 . . . . . . . .   3 . . x x x . . .
    2 . . . . . . . .   2 . x . x . x . .
    1 . . . . . . . .   1 x . . x . . x .
      a b c d e f g h     a b c d e f g h

    8 . . . . . . . .   8 x . . . . . . .
    7 . . . . . . . .   7 x . . . . . . .
    6 . . . . . . . .   6 x . . . . . . .
    5 . . . . . . . .   5 x . . . . . . .
    4 . . . . . . . .   4 x . . . . . . .
    3 . . . . . . . .   3 x . . . . . . .
    2 . . . . . . . .   2 x . . . . . . .
    1 R . . . . . . .   1 . x x x x x x x
      a b c d e f g h     a b c d e f g h
    |}]
;;

let%expect_test "several pieces at once" =
  show [ "Kb1"; "Pd2"; "Ne4"; "Bg1"; "Ra8"; "Qh5" ] White;
  [%expect
    {|
    8 R . . . . . . .   8 . x x x x x x x
    7 . . . . . . . .   7 x . . . . x . x
    6 . . . . . . . .   6 x x . x . x x x
    5 . . . . . . . Q   5 x x x x x x x .
    4 . . . . N . . .   4 x . . x . . x x
    3 . . . . . . . .   3 x . x . x x x x
    2 . . . P . . . .   2 x x x x x x . x
    1 . K . . . . B .   1 x . x x . . . x
      a b c d e f g h     a b c d e f g h
    |}]
;;

let%expect_test "every ray out of a square" =
  List.iter [ "d4"; "a1"; "h8" ] ~f:(fun square ->
    let rays = Attacks.queen ~occupancy:Bitboard.empty (sq square) in
    print_endline (Bitboard.to_string rays));
  [%expect
    {|
    8 . . . x . . . x
    7 x . . x . . x .
    6 . x . x . x . .
    5 . . x x x . . .
    4 x x x . x x x x
    3 . . x x x . . .
    2 . x . x . x . .
    1 x . . x . . x .
      a b c d e f g h

    8 x . . . . . . x
    7 x . . . . . x .
    6 x . . . . x . .
    5 x . . . x . . .
    4 x . . x . . . .
    3 x . x . . . . .
    2 x x . . . . . .
    1 . x x x x x x x
      a b c d e f g h

    8 x x x x x x x .
    7 . . . . . . x x
    6 . . . . . x . x
    5 . . . . x . . x
    4 . . . x . . . x
    3 . . x . . . . x
    2 . x . . . . . x
    1 x . . . . . . x
      a b c d e f g h
    |}]
;;
