open Core
open Ox
open Chess_primitives
module B = Bitboard

(** Steps outward until board ends *)
let walk square direction =
  let mutable b = B.of_square square in
  let mutable acc = B.empty in
  while not (B.is_empty b) do
    b <- B.shift b direction;
    acc <- B.(acc lor b)
  done;
  acc
;;

(** A table with an entry for every square *)
let init ~f =
  (Iarray.init [@kind bits64]) 64 ~f:(fun i -> f (Square.unsafe_of_i64 (I64.of_int i)))
  [@nontail]
;;

(* No bounds checks below, as every table comes from [init] and so has 64 entries *)

let table direction = init ~f:(fun square -> walk square direction)

(* Top level, so built once at init - [ray]'s [zero_alloc strict] is what keeps them there *)
let north = table North
let south = table South
let east = table East
let west = table West
let north_east = table North_east
let north_west = table North_west
let south_east = table South_east
let south_west = table South_west

let ray square (direction : B.Direction.t) =
  let table =
    match direction with
    | North -> north
    | South -> south
    | East -> east
    | West -> west
    | North_east -> north_east
    | North_west -> north_west
    | South_east -> south_east
    | South_west -> south_west
  in
  [%addr.imm.unsafe !(table.(Square.to_i64 square))]
[@@inline]
;;

let union_directions list ~f =
  list
  |> (List.map [@kind value_or_null bits64]) ~f
  |> (List.fold [@kind bits64 bits64]) ~init:B.empty ~f:B.( lor )
;;

let kings =
  init ~f:(fun square ->
    union_directions B.Direction.all ~f:(B.shift (B.of_square square)))
;;

let king square = [%addr.imm.unsafe !(kings.(Square.to_i64 square))] [@@inline]

let hops : (B.Direction.t * B.Direction.t) list =
  [ North_east, North
  ; North_east, East
  ; South_east, East
  ; South_east, South
  ; South_west, South
  ; South_west, West
  ; North_west, West
  ; North_west, North
  ]
;;

let knights =
  init ~f:(fun square ->
    let b = B.of_square square in
    union_directions hops ~f:(fun (d, d') -> B.shift (B.shift b d) d'))
;;

let knight square = [%addr.imm.unsafe !(knights.(Square.to_i64 square))] [@@inline]

let%expect_test "every ray out of a square" =
  let star square = union_directions B.Direction.all ~f:(ray square) in
  let test square =
    square |> Square.of_string_exn |> star |> B.to_string |> print_endline
  in
  test "d4";
  test "a1";
  test "h8";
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

let%expect_test "king tests" =
  let test square =
    square |> Square.of_string_exn |> king |> B.to_string |> print_endline
  in
  test "d4";
  test "a1";
  test "h8";
  [%expect
    {|
    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . x x x . . .
    4 . . x . x . . .
    3 . . x x x . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h

    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 x x . . . . . .
    1 . x . . . . . .
      a b c d e f g h

    8 . . . . . . x .
    7 . . . . . . x x
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h
    |}]
;;

let%expect_test "knight tests" =
  let test square =
    square |> Square.of_string_exn |> knight |> B.to_string |> print_endline
  in
  test "d4";
  test "a1";
  test "h8";
  [%expect
    {|
    8 . . . . . . . .
    7 . . . . . . . .
    6 . . x . x . . .
    5 . x . . . x . .
    4 . . . . . . . .
    3 . x . . . x . .
    2 . . x . x . . .
    1 . . . . . . . .
      a b c d e f g h

    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . x . . . . . .
    2 . . x . . . . .
    1 . . . . . . . .
      a b c d e f g h

    8 . . . . . . . .
    7 . . . . . x . .
    6 . . . . . . x .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h
    |}]
;;
