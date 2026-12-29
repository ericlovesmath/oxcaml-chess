open Core
open Oxcaml_chess
open Common

let%expect_test "FEN and board" =
  List.iter
    Fens.[ startpos; kiwipete; endgame ]
    ~f:(fun fen ->
      print_endline (Board.to_string (Position.board (Fen.to_position_exn fen)));
      print_endline fen;
      print_endline "");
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

    rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1

    8 r . . . k . . r
    7 p . p p q p b .
    6 b n . . p n p .
    5 . . . P N . . .
    4 . p . . P . . .
    3 . . N . . Q . p
    2 P P P B B P P P
    1 R . . . K . . R
      a b c d e f g h

    r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1

    8 . . . . . . . .
    7 . . p . . . . .
    6 . . . p . . . .
    5 K P . . . . . r
    4 . R . . . p . k
    3 . . . . . . . .
    2 . . . . P . P .
    1 . . . . . . . .
      a b c d e f g h

    8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1
    |}]
;;

let%expect_test "valid FENs round trip" =
  Fens.[ startpos; kiwipete; endgame; en_passant; "4k3/8/8/8/8/8/8/4K3 b - - 12 34" ]
  |> List.map ~f:(fun fen ->
    let round_trips = String.equal fen (Fen.of_position (Fen.to_position_exn fen)) in
    [%sexp { fen : string; round_trips : bool }])
  |> Expectable.print;
  [%expect
    {|
    ┌──────────────────────────────────────────────────────────────────────┬─────────────┐
    │ fen                                                                  │ round_trips │
    ├──────────────────────────────────────────────────────────────────────┼─────────────┤
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1             │ true        │
    │ r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1 │ true        │
    │ 8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1                            │ true        │
    │ rnbqkbnr/ppp1pppp/8/3pP3/8/8/PPPP1PPP/RNBQKBNR w KQkq d6 0 3         │ true        │
    │ 4k3/8/8/8/8/8/8/4K3 b - - 12 34                                      │ true        │
    └──────────────────────────────────────────────────────────────────────┴─────────────┘
    |}]
;;

let%expect_test "malformed boards" =
  [ "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP"
  ; "8/8/8/8/8/8/8/8/8"
  ; "rnbqkbnr/ppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR"
  ; "rnbqkbnrb/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR"
  ; "rnbqkbnr/pppppppp/08/8/8/8/PPPPPPPP/RNBQKBNR"
  ; "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNX"
  ; ""
  ]
  |> List.map ~f:(fun board ->
    [%sexp { board : string; result = (verdict [%string "%{board} w - - 0 1"] : string) }])
  |> Expectable.print;
  [%expect
    {|
    ┌──────────────────────────────────────────────┬─────────────────────────────────────────┐
    │ board                                        │ result                                  │
    ├──────────────────────────────────────────────┼─────────────────────────────────────────┤
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP           │ Fen: expected eight ranks, got 7        │
    │ 8/8/8/8/8/8/8/8/8                            │ Fen: expected eight ranks, got 9        │
    │ rnbqkbnr/ppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR   │ Fen: rank 7 has 7 files                 │
    │ rnbqkbnrb/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR │ Fen: rank 8 has 9 files                 │
    │ rnbqkbnr/pppppppp/08/8/8/8/PPPPPPPP/RNBQKBNR │ Fen: a run of empty squares cannot be 0 │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNX  │ Fen: 'X' is not a piece letter          │
    │                                              │ Fen: expected eight ranks, got 1        │
    └──────────────────────────────────────────────┴─────────────────────────────────────────┘
    |}]
;;

let%expect_test "FEN of starting position" =
  print_endline (Fen.of_position Position.start);
  [%expect {|
    rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1
    |}]
;;

let%expect_test "other invalid fields" =
  [ "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0"
  ; "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1 x"
  ; "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR x KQkq - 0 1"
  ; "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkqx - 0 1"
  ; "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq e9 0 1"
  ; "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - x 1"
  ; "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 x"
  ; "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP w KQkq - 0 1"
  ; "4k3/8/8/8/8/8/8/4K3 w KQkq - 0 1"
  ; "4k3/8/8/4R3/8/8/8/4K3 w - - 0 1"
  ]
  |> List.map ~f:(fun fen -> [%sexp { fen : string; result = (verdict fen : string) }])
  |> Expectable.print;
  [%expect
    {|
    ┌────────────────────────────────────────────────────────────┬───────────────────────────────────────────────────────────┐
    │ fen                                                        │ result                                                    │
    ├────────────────────────────────────────────────────────────┼───────────────────────────────────────────────────────────┤
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0     │ Fen: expected six fields, got 5                           │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1 x │ Fen: expected six fields, got 7                           │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR x KQkq - 0 1   │ Fen: bad side to move "x"                                 │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkqx - 0 1  │ Fen: bad castling rights "KQkqx"                          │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq e9 0 1  │ Fen: bad en passant square "e9"                           │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - x 1   │ Fen: bad halfmove clock "x"                               │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 x   │ Fen: bad fullmove number "x"                              │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP w KQkq - 0 1            │ Fen: expected eight ranks, got 7                          │
    │ 4k3/8/8/8/8/8/8/4K3 w KQkq - 0 1                           │ Position: castling right K needs R on h1                  │
    │ 4k3/8/8/4R3/8/8/8/4K3 w - - 0 1                            │ Position: the side that just moved left its king in check │
    └────────────────────────────────────────────────────────────┴───────────────────────────────────────────────────────────┘
    |}]
;;
