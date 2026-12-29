open Core
open Ox
open Oxcaml_chess
open Common
open Bitboard

type direction = Direction.t =
  | North
  | South
  | East
  | West
  | North_east
  | North_west
  | South_east
  | South_west
[@@deriving to_string]

let%expect_test "to_string of the empty and full board" =
  print_endline (to_string empty);
  [%expect
    {|
    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h
    |}];
  print_endline (to_string (lnot empty));
  [%expect
    {|
    8 x x x x x x x x
    7 x x x x x x x x
    6 x x x x x x x x
    5 x x x x x x x x
    4 x x x x x x x x
    3 x x x x x x x x
    2 x x x x x x x x
    1 x x x x x x x x
      a b c d e f g h
    |}]
;;

let%expect_test "set and difference" =
  let board = set (set empty (sq "e4")) (sq "d5") in
  print_endline (to_string board);
  [%expect
    {|
    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . x . . . .
    4 . . . . x . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h
    |}];
  print_endline (to_string (board - of_square (sq "e4")));
  [%expect
    {|
    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . x . . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h
    |}]
;;

let%expect_test "file_mask" =
  print_endline (to_string (file_mask 0 lor file_mask 7));
  [%expect
    {|
    8 x . . . . . . x
    7 x . . . . . . x
    6 x . . . . . . x
    5 x . . . . . . x
    4 x . . . . . . x
    3 x . . . . . . x
    2 x . . . . . . x
    1 x . . . . . . x
      a b c d e f g h
    |}]
;;

let%expect_test "each direction steps exactly one square" =
  let d4 = of_square (sq "d4") in
  List.map Direction.all ~f:(fun direction ->
    [%sexp
      { direction = (string_of_direction direction : string)
      ; steps_to = (Square.to_string (lowest_square (shift d4 direction)) : string)
      }])
  |> Expectable.print;
  [%expect
    {|
    ┌────────────┬──────────┐
    │ direction  │ steps_to │
    ├────────────┼──────────┤
    │ North      │ d5       │
    │ South      │ d3       │
    │ East       │ e4       │
    │ West       │ c4       │
    │ North_east │ e5       │
    │ North_west │ c5       │
    │ South_east │ e3       │
    │ South_west │ c3       │
    └────────────┴──────────┘
    |}]
;;

let%expect_test "stepping off an edge drops members instead of wrapping" =
  let edge_files = file_mask 0 lor file_mask 7 in
  let edge_ranks = rank_mask 0 lor rank_mask 7 in
  let corners = edge_files land edge_ranks in
  let probe = set corners (sq "d4") in
  print_endline (to_string probe);
  List.iter Direction.all ~f:(fun dir ->
    print_endline (string_of_direction dir);
    print_endline (to_string (shift probe dir)));
  [%expect
    {|
    8 x . . . . . . x
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . x . . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 x . . . . . . x
      a b c d e f g h

    North
    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . x . . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 x . . . . . . x
    1 . . . . . . . .
      a b c d e f g h

    South
    8 . . . . . . . .
    7 x . . . . . . x
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . . . x . . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h

    East
    8 . x . . . . . .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . x . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 . x . . . . . .
      a b c d e f g h

    West
    8 . . . . . . x .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . x . . . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 . . . . . . x .
      a b c d e f g h

    North_east
    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . . x . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 . x . . . . . .
    1 . . . . . . . .
      a b c d e f g h

    North_west
    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . x . . . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 . . . . . . x .
    1 . . . . . . . .
      a b c d e f g h

    South_east
    8 . . . . . . . .
    7 . x . . . . . .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . . . . x . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h

    South_west
    8 . . . . . . . .
    7 . . . . . . x .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . . x . . . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h
    |}]
;;

let%expect_test "delta is the step that shift takes" =
  let agrees direction index =
    let square = Square.unsafe_of_i64 (I64.of_int index) in
    let stepped = shift (of_square square) direction in
    let expected = Square.unsafe_offset square (Direction.delta direction) in
    is_empty stepped || Square.equal (lowest_square stepped) expected
  in
  List.map Direction.all ~f:(fun direction ->
    [%sexp
      { direction = (string_of_direction direction : string)
      ; agrees = (List.for_all (List.range 0 64) ~f:(agrees direction) : bool)
      }])
  |> Expectable.print;
  [%expect
    {|
    ┌────────────┬────────┐
    │ direction  │ agrees │
    ├────────────┼────────┤
    │ North      │ true   │
    │ South      │ true   │
    │ East       │ true   │
    │ West       │ true   │
    │ North_east │ true   │
    │ North_west │ true   │
    │ South_east │ true   │
    │ South_west │ true   │
    └────────────┴────────┘
    |}]
;;
