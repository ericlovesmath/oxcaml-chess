open Core
open Oxcaml_chess
open Common

let%expect_test "start renders" =
  Board.invariant Board.start;
  print_endline (Board.to_string Board.start);
  [%expect
    {|
    8 r n b q k b n r
    7 p p p p p p p p
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 P P P P P P P P
    1 R N B Q K B N R
      a b c d e f g h
    |}]
;;

let%expect_test "invariant rejects two pieces on one square" =
  (try
     Board.invariant (board [ "Ne4"; "pe4" ]);
     print_endline "accepted"
   with
   | Failure message -> print_endline message);
  [%expect {| Board.invariant: a square is both white and black |}]
;;
