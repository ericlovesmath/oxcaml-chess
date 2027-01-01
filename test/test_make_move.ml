open Core
open Oxcaml_chess
open Common

(* All tests are also allocation tests! *)
let apply before move = exclave_
  Expect_test_helpers_core.require_no_allocation_local (fun () -> exclave_
    (Position.make_move [@alloc stack]) before move)
;;

(* Before and after, side by side *)
let show fen uci =
  let draw position fen =
    let fields = String.split fen ~on:' ' |> List.tl_exn |> String.concat ~sep:" " in
    [%string "%{Position.board position#Board}%{fields}"]
  in
  let before = Fen.to_position_exn fen in
  let after = apply before (move before uci) in
  Position.invariant after;
  print_endline uci;
  Diagram.print_side_by_side (draw before fen) (draw after (Fen.of_position after));
  print_endline ""
;;

let%expect_test "a quiet move, a double push and a capture" =
  show Fens.startpos "g1f3";
  show Fens.startpos "e2e4";
  show "rnbqkbnr/ppp1pppp/8/3p4/4P3/8/PPPP1PPP/RNBQKBNR w KQkq d6 0 2" "e4d5";
  [%expect
    {|
    g1f3
      8 r n b q k b n r   8 r n b q k b n r
      7 p p p p p p p p   7 p p p p p p p p
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . N . .
      2 P P P P P P P P   2 P P P P P P P P
      1 R N B Q K B N R   1 R N B Q K B . R
        a b c d e f g h     a b c d e f g h
      w KQkq - 0 1        b KQkq - 1 1

    e2e4
      8 r n b q k b n r   8 r n b q k b n r
      7 p p p p p p p p   7 p p p p p p p p
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . P . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 P P P P P P P P   2 P P P P . P P P
      1 R N B Q K B N R   1 R N B Q K B N R
        a b c d e f g h     a b c d e f g h
      w KQkq - 0 1        b KQkq - 0 1

    e4d5
      8 r n b q k b n r   8 r n b q k b n r
      7 p p p . p p p p   7 p p p . p p p p
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . p . . . .   5 . . . P . . . .
      4 . . . . P . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 P P P P . P P P   2 P P P P . P P P
      1 R N B Q K B N R   1 R N B Q K B N R
        a b c d e f g h     a b c d e f g h
      w KQkq d6 0 2       b KQkq - 0 2
    |}]
;;

let%expect_test "the fullmove number advances only after black" =
  show Fens.startpos "b1c3";
  show "rnbqkbnr/pppppppp/8/8/8/2N5/PPPPPPPP/R1BQKBNR b KQkq - 1 1" "b8c6";
  [%expect
    {|
    b1c3
      8 r n b q k b n r   8 r n b q k b n r
      7 p p p p p p p p   7 p p p p p p p p
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . N . . . . .
      2 P P P P P P P P   2 P P P P P P P P
      1 R N B Q K B N R   1 R . B Q K B N R
        a b c d e f g h     a b c d e f g h
      w KQkq - 0 1        b KQkq - 1 1

    b8c6
      8 r n b q k b n r   8 r . b q k b n r
      7 p p p p p p p p   7 p p p p p p p p
      6 . . . . . . . .   6 . . n . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . N . . . . .   3 . . N . . . . .
      2 P P P P P P P P   2 P P P P P P P P
      1 R . B Q K B N R   1 R . B Q K B N R
        a b c d e f g h     a b c d e f g h
      b KQkq - 1 1        w KQkq - 2 2
    |}]
;;

let%expect_test "the halfmove clock resets on a pawn move" =
  let fen = "r1bqkbnr/pppppppp/2n5/8/8/2N5/PPPPPPPP/R1BQKBNR w KQkq - 7 5" in
  show fen "c3b1";
  show fen "a2a4";
  [%expect
    {|
    c3b1
      8 r . b q k b n r   8 r . b q k b n r
      7 p p p p p p p p   7 p p p p p p p p
      6 . . n . . . . .   6 . . n . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . N . . . . .   3 . . . . . . . .
      2 P P P P P P P P   2 P P P P P P P P
      1 R . B Q K B N R   1 R N B Q K B N R
        a b c d e f g h     a b c d e f g h
      w KQkq - 7 5        b KQkq - 8 5

    a2a4
      8 r . b q k b n r   8 r . b q k b n r
      7 p p p p p p p p   7 p p p p p p p p
      6 . . n . . . . .   6 . . n . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 P . . . . . . .
      3 . . N . . . . .   3 . . N . . . . .
      2 P P P P P P P P   2 . P P P P P P P
      1 R . B Q K B N R   1 R . B Q K B N R
        a b c d e f g h     a b c d e f g h
      w KQkq - 7 5        b KQkq - 0 5
    |}]
;;

let%expect_test "a double push sets the en passant square if a pawn can capture there" =
  show Fens.startpos "d2d4";
  show "rnbqkbnr/ppp1pppp/8/8/3p4/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1" "e2e4";
  show Fens.en_passant "g1f3";
  [%expect
    {|
    d2d4
      8 r n b q k b n r   8 r n b q k b n r
      7 p p p p p p p p   7 p p p p p p p p
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . P . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 P P P P P P P P   2 P P P . P P P P
      1 R N B Q K B N R   1 R N B Q K B N R
        a b c d e f g h     a b c d e f g h
      w KQkq - 0 1        b KQkq - 0 1

    e2e4
      8 r n b q k b n r   8 r n b q k b n r
      7 p p p . p p p p   7 p p p . p p p p
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . p . . . .   4 . . . p P . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 P P P P P P P P   2 P P P P . P P P
      1 R N B Q K B N R   1 R N B Q K B N R
        a b c d e f g h     a b c d e f g h
      w KQkq - 0 1        b KQkq e3 0 1

    g1f3
      8 r n b q k b n r   8 r n b q k b n r
      7 p p p . p p p p   7 p p p . p p p p
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . p P . . .   5 . . . p P . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . N . .
      2 P P P P . P P P   2 P P P P . P P P
      1 R N B Q K B N R   1 R N B Q K B . R
        a b c d e f g h     a b c d e f g h
      w KQkq d6 0 3       b KQkq - 1 3
    |}]
;;

let%expect_test "castling moves the rook" =
  let black = "r3k2r/8/8/8/8/8/8/R3K2R b KQkq - 0 1" in
  show Fens.castling "e1g1";
  show Fens.castling "e1c1";
  show black "e8g8";
  show black "e8c8";
  [%expect
    {|
    e1g1
      8 r . . . k . . r   8 r . . . k . . r
      7 . . . . . . . .   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . . . . . .
      1 R . . . K . . R   1 R . . . . R K .
        a b c d e f g h     a b c d e f g h
      w KQkq - 0 1        b kq - 1 1

    e1c1
      8 r . . . k . . r   8 r . . . k . . r
      7 . . . . . . . .   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . . . . . .
      1 R . . . K . . R   1 . . K R . . . R
        a b c d e f g h     a b c d e f g h
      w KQkq - 0 1        b kq - 1 1

    e8g8
      8 r . . . k . . r   8 r . . . . r k .
      7 . . . . . . . .   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . . . . . .
      1 R . . . K . . R   1 R . . . K . . R
        a b c d e f g h     a b c d e f g h
      b KQkq - 0 1        w KQ - 1 2

    e8c8
      8 r . . . k . . r   8 . . k r . . . r
      7 . . . . . . . .   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . . . . . .
      1 R . . . K . . R   1 R . . . K . . R
        a b c d e f g h     a b c d e f g h
      b KQkq - 0 1        w KQ - 1 2
    |}]
;;

let%expect_test "castling rights go when the king or rook moves, or the rook is captured" =
  show Fens.castling "e1e2";
  show Fens.castling "a1b1";
  show "r3k2r/7Q/8/8/8/8/8/R3K2R w KQkq - 0 1" "h7h8";
  [%expect
    {|
    e1e2
      8 r . . . k . . r   8 r . . . k . . r
      7 . . . . . . . .   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . . K . . .
      1 R . . . K . . R   1 R . . . . . . R
        a b c d e f g h     a b c d e f g h
      w KQkq - 0 1        b kq - 1 1

    a1b1
      8 r . . . k . . r   8 r . . . k . . r
      7 . . . . . . . .   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . . . . . .
      1 R . . . K . . R   1 . R . . K . . R
        a b c d e f g h     a b c d e f g h
      w KQkq - 0 1        b Kkq - 1 1

    h7h8
      8 r . . . k . . r   8 r . . . k . . Q
      7 . . . . . . . Q   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . . . . . .
      1 R . . . K . . R   1 R . . . K . . R
        a b c d e f g h     a b c d e f g h
      w KQkq - 0 1        b KQq - 0 1
    |}]
;;

let%expect_test "en passant capture" =
  show Fens.en_passant "e5d6";
  show "rnbqkbnr/pppp1ppp/8/8/3Pp3/8/PPP1PPPP/RNBQKBNR b KQkq d3 0 3" "e4d3";
  [%expect
    {|
    e5d6
      8 r n b q k b n r   8 r n b q k b n r
      7 p p p . p p p p   7 p p p . p p p p
      6 . . . . . . . .   6 . . . P . . . .
      5 . . . p P . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 P P P P . P P P   2 P P P P . P P P
      1 R N B Q K B N R   1 R N B Q K B N R
        a b c d e f g h     a b c d e f g h
      w KQkq d6 0 3       b KQkq - 0 3

    e4d3
      8 r n b q k b n r   8 r n b q k b n r
      7 p p p p . p p p   7 p p p p . p p p
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . P p . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . p . . . .
      2 P P P . P P P P   2 P P P . P P P P
      1 R N B Q K B N R   1 R N B Q K B N R
        a b c d e f g h     a b c d e f g h
      b KQkq d3 0 3       w KQkq - 0 4
    |}]
;;

let%expect_test "pawn promotion" =
  let fen = "4k3/P7/8/8/8/8/8/4K3 w - - 0 1" in
  show fen "a7a8q";
  show fen "a7a8n";
  [%expect
    {|
    a7a8q
      8 . . . . k . . .   8 Q . . . k . . .
      7 P . . . . . . .   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . . . . . .
      1 . . . . K . . .   1 . . . . K . . .
        a b c d e f g h     a b c d e f g h
      w - - 0 1           b - - 0 1

    a7a8n
      8 . . . . k . . .   8 N . . . k . . .
      7 P . . . . . . .   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . . . . . .
      1 . . . . K . . .   1 . . . . K . . .
        a b c d e f g h     a b c d e f g h
      w - - 0 1           b - - 0 1
    |}]
;;
