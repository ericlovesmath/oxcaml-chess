open Core
open Ox
open Chess_primitives
module B = Bitboard
open B.Direction

let knight square = Tables.knight square
let king square = Tables.king square

let pawn (color : Piece.Color.t) pawns =
  match color with
  | White -> B.(shift pawns North_east lor shift pawns North_west)
  | Black -> B.(shift pawns South_east lor shift pawns South_west)
;;

(** Ray attacks (ray to the edge minus the ray behind the first blocker) *)
let[@inline] slide ~occupancy ~direction square =
  let ray = Tables.ray square direction in
  let blockers = B.(ray land occupancy) in
  if B.is_empty blockers
  then ray
  else (
    let first =
      if I64.O.(B.Direction.delta direction > #0L)
      then B.lowest_square blockers
      else B.highest_square blockers
    in
    B.(ray - Tables.ray first direction))
;;

let bishop ~occupancy square =
  let[@inline] slide direction = slide ~occupancy ~direction square in
  B.(slide North_east lor slide South_east lor slide South_west lor slide North_west)
;;

let rook ~occupancy square =
  let[@inline] slide direction = slide ~occupancy ~direction square in
  B.(slide North lor slide East lor slide South lor slide West)
;;

let queen ~occupancy square = B.(bishop ~occupancy square lor rook ~occupancy square)

(* For testing *)
let parse pieces =
  List.map pieces ~f:(fun piece : Board.placed ->
    let letter = piece.[0] in
    let color = if Char.is_uppercase letter then Piece.Color.White else Black in
    let kind = Option.value_exn (Piece.Kind.of_char letter) in
    let square = Square.of_string_exn (String.drop_prefix piece 1) in
    { piece = #{ color; kind }; square })
;;

let attacks_of ~occupancy ({ piece = #{ color; kind }; square } : Board.placed) =
  match kind with
  | Pawn -> pawn color (B.of_square square)
  | Knight -> knight square
  | Bishop -> bishop ~occupancy square
  | Rook -> rook ~occupancy square
  | Queen -> queen ~occupancy square
  | King -> king square
;;

let show pieces color =
  let pieces = parse pieces in
  let board = Board.of_pieces pieces in
  let attacked =
    pieces
    |> List.filter ~f:(fun ({ piece; _ } : Board.placed) ->
      Piece.Color.equal piece.#color color)
    |> (List.fold [@kind value_or_null bits64]) ~init:B.empty ~f:(fun acc piece ->
      B.(acc lor attacks_of ~occupancy:(Board.occupancy board) piece))
  in
  Test_positions.print_side_by_side (Board.to_string board) (B.to_string attacked);
  print_endline ""
;;

let%expect_test "knight moves" =
  List.iter [ "Na1"; "Nb1"; "Nd4" ] ~f:(fun knight -> show [ knight ] White);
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
    |}]
;;

let%expect_test "king moves" =
  List.iter [ "Ka1"; "Kd4" ] ~f:(fun king -> show [ king ] White);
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

let%expect_test "Random pieces" =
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
