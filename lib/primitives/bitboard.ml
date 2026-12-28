open Core
open Ox
module I = I64

(* TODO: Use [u64] once it has a more fleshed out intf *)
type t = i64

let empty = #0L
let equal a b = I.equal a b
let is_empty t = equal t empty
let ( land ) a b = I.bit_and a b
let ( lor ) a b = I.bit_or a b
let ( lxor ) a b = I.bit_xor a b
let lnot t = I.bit_not t
let of_square sq = I.shift_left #1L (I.to_int_trunc (Square.to_i64 sq))
let mem t sq = not (is_empty (t land of_square sq))
let set t sq = t lor of_square sq
let count t = I.popcount t
let lowest_square t = Square.unsafe_of_i64 (I.ctz t)
let highest_square t = Square.unsafe_of_i64 I.O.(#63L - I.clz t)
let remove_lowest t = t land I.pred t
let rank_mask rank = I.shift_left #0xFFL (rank * 8)
let file_mask file = I.shift_left #0x0101010101010101L file

module Direction = struct
  type t =
    | North
    | South
    | East
    | West
    | North_east
    | North_west
    | South_east
    | South_west
  [@@deriving enumerate, to_string]

  let delta = function
    | North -> #8L
    | South -> -#8L
    | East -> #1L
    | West -> -#1L
    | North_east -> #9L
    | North_west -> #7L
    | South_east -> -#7L
    | South_west -> -#9L
  ;;

  let forward : Piece.Color.t -> t = function
    | White -> North
    | Black -> South
  ;;
end

(** The file a shift must not wrap into *)
let edge_mask (direction : Direction.t) =
  match direction with
  | North | South -> lnot empty
  | East | North_east | South_east -> lnot (file_mask 0)
  | West | North_west | South_west -> lnot (file_mask 7)
;;

let[@inline] shift t direction =
  let delta = I.to_int_trunc (Direction.delta direction) in
  let shifted =
    if delta > 0 then I.shift_left t delta else I.shift_right_logical t (-delta)
  in
  shifted land edge_mask direction
;;

let to_string t =
  Square.diagram ~f:(fun sq -> if mem t sq then 'x' else '.') |> String.concat_lines
;;

let ( - ) a b = a land lnot b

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

let%expect_test "add, remove and mem" =
  let e4 = Square.of_string_exn "e4" in
  let d5 = Square.of_string_exn "d5" in
  let board = set (set empty e4) d5 in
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
  print_endline (to_string (board - of_square e4));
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

let%expect_test "file_mask check" =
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
  let d4 = of_square (Square.of_string_exn "d4") in
  List.map Direction.all ~f:(fun direction ->
    [%sexp
      { direction = (Direction.to_string direction : string)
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

(* The corners are the members that must vanish rather than reappear on the far side. *)
let%expect_test "stepping off an edge drops members instead of wrapping" =
  let edge_files = file_mask 0 lor file_mask 7 in
  let edge_ranks = rank_mask 0 lor rank_mask 7 in
  let corners = edge_files land edge_ranks in
  let probe = set corners (Square.of_string_exn "d4") in
  print_endline (to_string probe);
  List.iter Direction.all ~f:(fun dir ->
    print_endline (Direction.to_string dir);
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
  let checked direction =
    let agrees square =
      let stepped = shift (of_square square) direction in
      is_empty stepped
      || Square.equal
           (lowest_square stepped)
           (Square.unsafe_offset square (Direction.delta direction))
    in
    [%sexp
      { direction = (Direction.to_string direction : string)
      ; agrees =
          ((List.fold [@kind bits64 value_or_null])
             Square.all
             ~init:true
             ~f:(fun acc square -> acc && agrees square)
           : bool)
      }]
  in
  List.map Direction.all ~f:checked |> Expectable.print;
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
