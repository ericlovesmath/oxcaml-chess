open Core
open Oxcaml_chess
open Common

(** Runs the real loop, showing each input as it is read *)
let simulate inputs =
  let remaining = ref inputs in
  Uci_loop.run ~read_line:(fun () ->
    match !remaining with
    | [] -> None
    | line :: rest ->
      remaining := rest;
      print_endline [%string "> %{line}"];
      Some line)
;;

let%expect_test "basic simulation" =
  simulate
    [ "uci"
    ; "isready"
    ; "position startpos moves e2e4 e7e5"
    ; "disp"
    ; "go depth 1"
    ; "quit"
    ; "isready"
    ];
  [%expect
    {|
    > uci
    id name OxCaml Chess
    id author Eric Lee
    uciok
    > isready
    readyok
    > position startpos moves e2e4 e7e5
    > disp
    8 r n b q k b n r   White to move
    7 p p p p . p p p   castling KQkq
    6 . . . . . . . .   en passant e6
    5 . . . . p . . .   halfmove 0
    4 . . . . P . . .   fullmove 2
    3 . . . . . . . .
    2 P P P P . P P P
    1 R N B Q K B N R
      a b c d e f g h
    > go depth 1
    info depth 1 score cp 50 nodes 34
    bestmove b1c3
    > quit
    |}]
;;

let%expect_test "bad inputs" =
  simulate
    [ "position startpos moves e2e4"
    ; "position fen not a valid fen at all"
    ; "position fen 8/8/8/8/8/8/8/8 w"
    ; "position startpos moves e2e5"
    ; "setoption name Hash value 64"
    ; "stop"
    ; "kwyjibo"
    ; ""
    ; "go depth 1"
    ];
  [%expect
    {|
    > position startpos moves e2e4
    > position fen not a valid fen at all
    info string Fen: bad fullmove number "all"
    > position fen 8/8/8/8/8/8/8/8 w
    info string Fen: expected six fields, got 2
    > position startpos moves e2e5
    info string illegal move e2e5
    > setoption name Hash value 64
    > stop
    > kwyjibo
    >
    > go depth 1
    info depth 1 score cp 10 nodes 25
    bestmove b8c6
    |}]
;;

let%expect_test "a move that ignores a check is rejected" =
  simulate [ "position startpos moves e2e4 f7f6 d1h5 a7a6"; "go depth 1" ];
  [%expect
    {|
    > position startpos moves e2e4 f7f6 d1h5 a7a6
    info string illegal move a7a6
    > go depth 1
    info depth 1 score cp 50 nodes 21
    bestmove b1c3
    |}]
;;

let%expect_test "go depth test" =
  (* Checkmate, so any depth finishes at once and the depth reached is the limit *)
  simulate
    [ "position fen R5k1/5ppp/8/8/8/8/8/6K1 b - - 0 1"
    ; "go"
    ; "go btime 300000"
    ; "go depth 6"
    ; "go depth 1000"
    ; "go wtime 300000 winc 100 depth 2"
    ; "go depth banana"
    ; "go depth"
    ; "go depth 0"
    ; "go depth -5"
    ];
  [%expect
    {|
    > position fen R5k1/5ppp/8/8/8/8/8/6K1 b - - 0 1
    > go
    info depth 4 score cp -100000 nodes 1
    bestmove 0000
    > go btime 300000
    info depth 128 score cp -100000 nodes 1
    bestmove 0000
    > go depth 6
    info depth 6 score cp -100000 nodes 1
    bestmove 0000
    > go depth 1000
    info depth 128 score cp -100000 nodes 1
    bestmove 0000
    > go wtime 300000 winc 100 depth 2
    info depth 2 score cp -100000 nodes 1
    bestmove 0000
    > go depth banana
    info depth 4 score cp -100000 nodes 1
    bestmove 0000
    > go depth
    info depth 4 score cp -100000 nodes 1
    bestmove 0000
    > go depth 0
    info depth 1 score cp -100000 nodes 1
    bestmove 0000
    > go depth -5
    info depth 1 score cp -100000 nodes 1
    bestmove 0000
    |}]
;;

let%expect_test "ucinewgame resets" =
  simulate [ "position startpos moves e2e4 e7e5 g1f3"; "ucinewgame"; "disp" ];
  [%expect
    {|
    > position startpos moves e2e4 e7e5 g1f3
    > ucinewgame
    > disp
    8 r n b q k b n r   White to move
    7 p p p p p p p p   castling KQkq
    6 . . . . . . . .   en passant -
    5 . . . . . . . .   halfmove 0
    4 . . . . . . . .   fullmove 1
    3 . . . . . . . .
    2 P P P P P P P P
    1 R N B Q K B N R
      a b c d e f g h
    |}]
;;

let%expect_test "a rejected position keeps the last one" =
  simulate
    [ "position startpos moves e2e4"
    ; "position fen 4k3/8/8/8/8/8/8/4K3 w moves e1e2"
    ; "position startpos moves d2d4 d2d4"
    ; "disp"
    ];
  [%expect
    {|
    > position startpos moves e2e4
    > position fen 4k3/8/8/8/8/8/8/4K3 w moves e1e2
    info string Fen: expected six fields, got 2
    > position startpos moves d2d4 d2d4
    info string illegal move d2d4
    > disp
    8 r n b q k b n r   Black to move
    7 p p p p p p p p   castling KQkq
    6 . . . . . . . .   en passant e3
    5 . . . . . . . .   halfmove 0
    4 . . . . P . . .   fullmove 1
    3 . . . . . . . .
    2 P P P P . P P P
    1 R N B Q K B N R
      a b c d e f g h
    |}]
;;

(* More moves than a [Movelist] holds, so it has to be stopped before generating any *)
let%expect_test "an impossible number of queens is rejected" =
  simulate
    [ "position fen QQQQQQQQ/Q6Q/Q6Q/Q6Q/Q6Q/Q5QQ/Q4Qrr/KQQQQQrk w - - 0 1 moves a8a7"
    ; "isready"
    ];
  [%expect
    {|
    > position fen QQQQQQQQ/Q6Q/Q6Q/Q6Q/Q6Q/Q5QQ/Q4Qrr/KQQQQQrk w - - 0 1 moves a8a7
    info string Position: more promoted pieces than missing pawns
    > isready
    readyok
    |}]
;;

let%expect_test "out of time still gives a move" =
  simulate [ "go wtime 5" ];
  [%expect
    {|
    > go wtime 5
    info depth 1 score cp 50 nodes 21
    bestmove b1c3
    |}]
;;

let%expect_test "thinking time" =
  let show position line =
    match Uci.parse line ~position with
    | Go { time; max_depth = _ } -> print_s [%sexp (time : Time_ns.Span.t or_null)]
    | _ -> failwith "expected a go"
  in
  let white = Position.start in
  let black = Position.make_move white (move white "e2e4") in
  show white "go wtime 60000 btime 30000 winc 1000 binc 500";
  [%expect {| (3.5s) |}];
  show black "go wtime 60000 btime 30000 winc 1000 binc 500";
  [%expect {| (1.75s) |}];
  show white "go wtime 1000 winc 60000";
  [%expect {| (500ms) |}];
  show white "go movetime 100 wtime 60000";
  [%expect {| (100ms) |}]
;;

(* Kb1 repeats in the first game, Ka8 in the second *)
let%expect_test "repetition is avoided when winning and sought when losing" =
  simulate
    [ "position fen k7/8/8/8/8/8/3Q4/1K6 b - - 0 1 moves a8b8 b1a1 b8a8"
    ; "go depth 1"
    ; "position fen k7/8/8/8/8/8/3Q4/K7 w - - 0 1 moves d2d3 a8b8 d3d2"
    ; "go depth 1"
    ];
  [%expect
    {|
    > position fen k7/8/8/8/8/8/3Q4/1K6 b - - 0 1 moves a8b8 b1a1 b8a8
    > go depth 1
    info depth 1 score cp 905 nodes 32
    bestmove d2c2
    > position fen k7/8/8/8/8/8/3Q4/K7 w - - 0 1 moves d2d3 a8b8 d3d2
    > go depth 1
    info depth 1 score cp 0 nodes 6
    bestmove b8a8
    |}]
;;
