open Core
open Oxcaml_chess
open Common

(** The position beside its moves, then the moves by name *)
let show ?(generate = Movegen.generate) fen =
  let position = Fen.to_position_exn fen in
  let moves = generate_list position ~generate in
  Diagram.print_side_by_side
    (Board.to_string (Position.board position))
    (Diagram.moves ~color:(Position.to_move position) moves);
  let names = List.sort (sans moves) ~compare:String.compare in
  print_s [%sexp { count = (List.length names : int); moves = (names : string list) }]
;;

let%expect_test "a knight in the corner and the king next to it" =
  show "4k3/8/8/8/8/8/8/N3K3 w - - 0 1";
  [%expect
    {|
      8 . . . . k . . .   8 . . . . . . . .
      7 . . . . . . . .   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . * . . . . . .
      2 . . . . . . . .   2 . . * * * * . .
      1 N . . . K . . .   1 N . . * K * . .
        a b c d e f g h     a b c d e f g h
    ((count 7) (moves (Kd1 Kd2 Ke2 Kf1 Kf2 Nb3 Nc2)))
    |}]
;;

let%expect_test "own pieces are not targets" =
  show Fens.startpos;
  [%expect
    {|
      8 r n b q k b n r   8 . . . . . . . .
      7 p p p p p p p p   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 * * * * * * * *
      3 . . . . . . . .   3 * * * * * * * *
      2 P P P P P P P P   2 P P P P P P P P
      1 R N B Q K B N R   1 . N . . . . N .
        a b c d e f g h     a b c d e f g h
    ((count 20)
     (moves (Na3 Nc3 Nf3 Nh3 a3 a4 b3 b4 c3 c4 d3 d4 e3 e4 f3 f4 g3 g4 h3 h4)))
    |}]
;;

let%expect_test "ray stopped by capture or own piece" =
  show "4k3/8/8/3r4/8/3Q4/3P4/K7 w - - 0 1";
  [%expect
    {|
      8 . . . . k . . .   8 . . . . . . . .
      7 . . . . . . . .   7 . . . . . . . *
      6 . . . . . . . .   6 * . . . . . * .
      5 . . . r . . . .   5 . * . * . * . .
      4 . . . . . . . .   4 . . * * * . . .
      3 . . . Q . . . .   3 * * * Q * * * *
      2 . . . P . . . .   2 * * * . * . . .
      1 K . . . . . . .   1 K * . . . * . .
        a b c d e f g h     a b c d e f g h
    ((count 23)
     (moves
      (Ka2 Kb1 Kb2 Qa3 Qa6 Qb1 Qb3 Qb5 Qc2 Qc3 Qc4 Qd4 Qe2 Qe3 Qe4 Qf1 Qf3 Qf5
       Qg3 Qg6 Qh3 Qh7 Qxd5)))
    |}]
;;

let%expect_test "pawn pushes and captures" =
  show "4k3/8/8/8/1p2p3/P1P5/1P6/4K3 w - - 0 1";
  [%expect
    {|
      8 . . . . k . . .   8 . . . . . . . .
      7 . . . . . . . .   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . p . . p . . .   4 * * * . . . . .
      3 P . P . . . . .   3 P * P . . . . .
      2 . P . . . . . .   2 . P . * * * . .
      1 . . . . K . . .   1 . . . * K * . .
        a b c d e f g h     a b c d e f g h
    ((count 10) (moves (Kd1 Kd2 Ke2 Kf1 Kf2 a4 axb4 b3 c4 cxb4)))
    |}]
;;

let%expect_test "blockers ahead of a pawn" =
  show "4k3/8/8/8/2n5/1n6/PPPP4/4K3 w - - 0 1";
  [%expect
    {|
      8 . . . . k . . .   8 . . . . . . . .
      7 . . . . . . . .   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . n . . . . .   4 * . . * . . . .
      3 . n . . . . . .   3 * * * * . . . .
      2 P P P P . . . .   2 P . P P * * . .
      1 . . . . K . . .   1 . . . * K * . .
        a b c d e f g h     a b c d e f g h
    ((count 11) (moves (Kd1 Ke2 Kf1 Kf2 a3 a4 axb3 c3 cxb3 d3 d4)))
    |}]
;;

let%expect_test "en passant" =
  show "4k3/8/8/2pP4/8/8/8/4K3 w - c6 0 1";
  [%expect
    {|
      8 . . . . k . . .   8 . . . . . . . .
      7 . . . . . . . .   7 . . . . . . . .
      6 . . . . . . . .   6 . . * * . . . .
      5 . . p P . . . .   5 . . x P . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . * * * . .
      1 . . . . K . . .   1 . . . * K * . .
        a b c d e f g h     a b c d e f g h
    ((count 7) (moves (Kd1 Kd2 Ke2 Kf1 Kf2 d6 dxc6)))
    |}]
;;

let%expect_test "promotions, by pushing and by capturing" =
  show "1n1nk3/2P5/8/8/8/8/8/4K3 w - - 0 1";
  [%expect
    {|
      8 . n . n k . . .   8 . * * * . . . .
      7 . . P . . . . .   7 . . P . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . * * * . .
      1 . . . . K . . .   1 . . . * K * . .
        a b c d e f g h     a b c d e f g h
    ((count 17)
     (moves
      (Kd1 Kd2 Ke2 Kf1 Kf2 c8=B c8=N c8=Q c8=R cxb8=B cxb8=N cxb8=Q cxb8=R cxd8=B
       cxd8=N cxd8=Q cxd8=R)))
    |}]
;;

let%expect_test "a blocked promotion push still leaves the captures" =
  show "1nbnk3/2P5/8/8/8/8/8/4K3 w - - 0 1";
  [%expect
    {|
      8 . n b n k . . .   8 . * . * . . . .
      7 . . P . . . . .   7 . . P . . . . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . * * * . .
      1 . . . . K . . .   1 . . . * K * . .
        a b c d e f g h     a b c d e f g h
    ((count 13)
     (moves
      (Kd1 Kd2 Ke2 Kf1 Kf2 cxb8=B cxb8=N cxb8=Q cxb8=R cxd8=B cxd8=N cxd8=Q
       cxd8=R)))
    |}]
;;

let%expect_test "black promotion" =
  show "4k3/8/8/8/8/8/2p5/4K3 b - - 0 1";
  [%expect
    {|
      8 . . . . k . . .   8 . . . * k * . .
      7 . . . . . . . .   7 . . . * * * . .
      6 . . . . . . . .   6 . . . . . . . .
      5 . . . . . . . .   5 . . . . . . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . p . . . . .   2 . . p . . . . .
      1 . . . . K . . .   1 . . * . . . . .
        a b c d e f g h     a b c d e f g h
    ((count 9) (moves (Kd7 Kd8 Ke7 Kf7 Kf8 c1=B c1=N c1=Q c1=R)))
    |}]
;;

let%expect_test "castling when the back rank is clear" =
  show Fens.castling;
  [%expect
    {|
      8 r . . . k . . r   8 * . . . . . . *
      7 . . . . . . . .   7 * . . . . . . *
      6 . . . . . . . .   6 * . . . . . . *
      5 . . . . . . . .   5 * . . . . . . *
      4 . . . . . . . .   4 * . . . . . . *
      3 . . . . . . . .   3 * . . . . . . *
      2 . . . . . . . .   2 * . . * * * . *
      1 R . . . K . . R   1 R * * * K * * R
        a b c d e f g h     a b c d e f g h
    ((count 26)
     (moves
      (Kd1 Kd2 Ke2 Kf1 Kf2 O-O O-O-O Ra2 Ra3 Ra4 Ra5 Ra6 Ra7 Rb1 Rc1 Rd1 Rf1 Rg1
       Rh2 Rh3 Rh4 Rh5 Rh6 Rh7 Rxa8 Rxh8)))
    |}]
;;

let%expect_test "castling blocked by a piece and check" =
  show "r3k2r/8/8/8/8/8/8/R2QK2R w KQkq - 0 1";
  show "r3k2r/8/8/8/8/8/4r3/R3K2R w KQkq - 0 1";
  [%expect
    {|
      8 r . . . k . . r   8 * . . * . . . *
      7 . . . . . . . .   7 * . . * . . . *
      6 . . . . . . . .   6 * . . * . . . *
      5 . . . . . . . .   5 * . . * . . . *
      4 . . . . . . . .   4 * . . * . . * *
      3 . . . . . . . .   3 * * . * . * . *
      2 . . . . . . . .   2 * . * * * * . *
      1 R . . Q K . . R   1 R * * Q K * * R
        a b c d e f g h     a b c d e f g h
    ((count 39)
     (moves
      (Kd2 Ke2 Kf1 Kf2 O-O Qa4 Qb1 Qb3 Qc1 Qc2 Qd2 Qd3 Qd4 Qd5 Qd6 Qd7 Qd8 Qe2
       Qf3 Qg4 Qh5 Ra2 Ra3 Ra4 Ra5 Ra6 Ra7 Rb1 Rc1 Rf1 Rg1 Rh2 Rh3 Rh4 Rh5 Rh6
       Rh7 Rxa8 Rxh8)))
      8 r . . . k . . r   8 * . . . . . . *
      7 . . . . . . . .   7 * . . . . . . *
      6 . . . . . . . .   6 * . . . . . . *
      5 . . . . . . . .   5 * . . . . . . *
      4 . . . . . . . .   4 * . . . . . . *
      3 . . . . . . . .   3 * . . . . . . *
      2 . . . . r . . .   2 * . . * * * . *
      1 R . . . K . . R   1 R * * * K * * R
        a b c d e f g h     a b c d e f g h
    ((count 24)
     (moves
      (Kd1 Kd2 Kf1 Kf2 Kxe2 Ra2 Ra3 Ra4 Ra5 Ra6 Ra7 Rb1 Rc1 Rd1 Rf1 Rg1 Rh2 Rh3
       Rh4 Rh5 Rh6 Rh7 Rxa8 Rxh8)))
    |}]
;;

let%expect_test "rook crossing attacked square" =
  show "r3k2r/8/8/8/8/8/5r2/R3K2R w KQkq - 0 1";
  show "r3k2r/8/8/8/8/8/1r6/R3K2R w KQkq - 0 1";
  [%expect
    {|
      8 r . . . k . . r   8 * . . . . . . *
      7 . . . . . . . .   7 * . . . . . . *
      6 . . . . . . . .   6 * . . . . . . *
      5 . . . . . . . .   5 * . . . . . . *
      4 . . . . . . . .   4 * . . . . . . *
      3 . . . . . . . .   3 * . . . . . . *
      2 . . . . . r . .   2 * . . * * * . *
      1 R . . . K . . R   1 R * * * K * * R
        a b c d e f g h     a b c d e f g h
    ((count 25)
     (moves
      (Kd1 Kd2 Ke2 Kf1 Kxf2 O-O-O Ra2 Ra3 Ra4 Ra5 Ra6 Ra7 Rb1 Rc1 Rd1 Rf1 Rg1 Rh2
       Rh3 Rh4 Rh5 Rh6 Rh7 Rxa8 Rxh8)))
      8 r . . . k . . r   8 * . . . . . . *
      7 . . . . . . . .   7 * . . . . . . *
      6 . . . . . . . .   6 * . . . . . . *
      5 . . . . . . . .   5 * . . . . . . *
      4 . . . . . . . .   4 * . . . . . . *
      3 . . . . . . . .   3 * . . . . . . *
      2 . r . . . . . .   2 * . . * * * . *
      1 R . . . K . . R   1 R * * * K * * R
        a b c d e f g h     a b c d e f g h
    ((count 26)
     (moves
      (Kd1 Kd2 Ke2 Kf1 Kf2 O-O O-O-O Ra2 Ra3 Ra4 Ra5 Ra6 Ra7 Rb1 Rc1 Rd1 Rf1 Rg1
       Rh2 Rh3 Rh4 Rh5 Rh6 Rh7 Rxa8 Rxh8)))
    |}]
;;

let%expect_test "position with given up castling rights" =
  show "r3k2r/8/8/8/8/8/8/R3K2R w kq - 0 1";
  [%expect
    {|
      8 r . . . k . . r   8 * . . . . . . *
      7 . . . . . . . .   7 * . . . . . . *
      6 . . . . . . . .   6 * . . . . . . *
      5 . . . . . . . .   5 * . . . . . . *
      4 . . . . . . . .   4 * . . . . . . *
      3 . . . . . . . .   3 * . . . . . . *
      2 . . . . . . . .   2 * . . * * * . *
      1 R . . . K . . R   1 R * * * K * * R
        a b c d e f g h     a b c d e f g h
    ((count 24)
     (moves
      (Kd1 Kd2 Ke2 Kf1 Kf2 Ra2 Ra3 Ra4 Ra5 Ra6 Ra7 Rb1 Rc1 Rd1 Rf1 Rg1 Rh2 Rh3
       Rh4 Rh5 Rh6 Rh7 Rxa8 Rxh8)))
    |}]
;;

(** Has a capture, en passant, a promotion and castling *)
let one_of_each = "4k3/6P1/8/n2pP3/8/8/8/R3K3 w Q d6 0 1"

let%expect_test "noisy moves are the captures and promotions" =
  show one_of_each ~generate:Movegen.generate_noisy;
  [%expect
    {|
      8 . . . . k . . .   8 . . . . . . * .
      7 . . . . . . P .   7 . . . . . . P .
      6 . . . . . . . .   6 . . . * . . . .
      5 n . . p P . . .   5 * . . x P . . .
      4 . . . . . . . .   4 . . . . . . . .
      3 . . . . . . . .   3 . . . . . . . .
      2 . . . . . . . .   2 . . . . . . . .
      1 R . . . K . . .   1 R . . . . . . .
        a b c d e f g h     a b c d e f g h
    ((count 6) (moves (Rxa5 exd6 g8=B g8=N g8=Q g8=R)))
    |}]
;;

let%expect_test "quiet moves are all the others" =
  show one_of_each ~generate:Movegen.generate_quiets;
  [%expect
    {|
      8 . . . . k . . .   8 . . . . . . . .
      7 . . . . . . P .   7 . . . . . . . .
      6 . . . . . . . .   6 . . . . * . . .
      5 n . . p P . . .   5 . . . . P . . .
      4 . . . . . . . .   4 * . . . . . . .
      3 . . . . . . . .   3 * . . . . . . .
      2 . . . . . . . .   2 * . . * * * . .
      1 R . . . K . . .   1 R * * * K * . .
        a b c d e f g h     a b c d e f g h
    ((count 13) (moves (Kd1 Kd2 Ke2 Kf1 Kf2 O-O-O Ra2 Ra3 Ra4 Rb1 Rc1 Rd1 e6)))
    |}]
;;
