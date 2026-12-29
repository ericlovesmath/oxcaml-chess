open Core
open Unboxed_datatypes
open Oxcaml_chess

let choose (_position @ local) ~depth:_ =
  #{ Uci.score = #0L
   ; move =
       (Option_u.some [@kind bits64])
         (Move.quiet
            ~moved:Pawn
            ~from:(Square.of_string_exn "a1")
            ~to_:(Square.of_string_exn "a1"))
   ; nodes = #0L
   }
;;

let simulate ?(choose = choose) inputs =
  let remaining = ref inputs in
  let read_line () =
    match !remaining with
    | [] -> None
    | line :: rest ->
      remaining := rest;
      print_endline [%string "> %{line}"];
      Some line
  in
  let write_line line = print_endline [%string "< %{line}"] in
  Uci.run ~read_line ~write_line ~choose
;;

let%expect_test "basic simulation" =
  simulate [ "uci"; "isready"; "position startpos moves e2e4 e7e5"; "disp"; "go"; "quit" ];
  [%expect
    {|
    > uci
    < id name OxCaml Chess
    < id author Eric Lee
    < uciok
    > isready
    < readyok
    > position startpos moves e2e4 e7e5
    > disp
    < 8 r n b q k b n r   White to move
    < 7 p p p p . p p p   castling KQkq
    < 6 . . . . . . . .   en passant e6
    < 5 . . . . p . . .   halfmove 0
    < 4 . . . . P . . .   fullmove 2
    < 3 . . . . . . . .
    < 2 P P P P . P P P
    < 1 R N B Q K B N R
    <   a b c d e f g h
    > go
    < info depth 4 score cp 0 nodes 0
    < bestmove a1a1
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
    ; "go"
    ];
  [%expect
    {|
    > position startpos moves e2e4
    > position fen not a valid fen at all
    < info string bad fen: Fen: bad fullmove number "all"
    > position fen 8/8/8/8/8/8/8/8 w
    < info string bad fen: Fen: expected six fields, got 2
    > position startpos moves e2e5
    < info string unrecognised move e2e5
    > setoption name Hash value 64
    > stop
    > kwyjibo
    >
    > go
    < info depth 4 score cp 0 nodes 0
    < bestmove a1a1
    |}]
;;

let%expect_test "a move that ignores a check is rejected" =
  simulate [ "position startpos moves e2e4 f7f6 d1h5 a7a6"; "go" ];
  [%expect
    {|
    > position startpos moves e2e4 f7f6 d1h5 a7a6
    < info string illegal move a7a6
    > go
    < info depth 4 score cp 0 nodes 0
    < bestmove a1a1
    |}]
;;

let%expect_test "go depth test" =
  simulate
    [ "go"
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
    > go
    < info depth 4 score cp 0 nodes 0
    < bestmove a1a1
    > go depth 6
    < info depth 6 score cp 0 nodes 0
    < bestmove a1a1
    > go depth 1000
    < info depth 128 score cp 0 nodes 0
    < bestmove a1a1
    > go wtime 300000 winc 100 depth 2
    < info depth 2 score cp 0 nodes 0
    < bestmove a1a1
    > go depth banana
    < info depth 4 score cp 0 nodes 0
    < bestmove a1a1
    > go depth
    < info depth 4 score cp 0 nodes 0
    < bestmove a1a1
    > go depth 0
    < info depth 1 score cp 0 nodes 0
    < bestmove a1a1
    > go depth -5
    < info depth 1 score cp 0 nodes 0
    < bestmove a1a1
    |}]
;;

let%expect_test "ucinewgame resets" =
  simulate [ "position startpos moves e2e4 e7e5 g1f3"; "ucinewgame"; "disp" ];
  [%expect
    {|
    > position startpos moves e2e4 e7e5 g1f3
    > ucinewgame
    > disp
    < 8 r n b q k b n r   White to move
    < 7 p p p p p p p p   castling KQkq
    < 6 . . . . . . . .   en passant -
    < 5 . . . . . . . .   halfmove 0
    < 4 . . . . . . . .   fullmove 1
    < 3 . . . . . . . .
    < 2 P P P P P P P P
    < 1 R N B Q K B N R
    <   a b c d e f g h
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
    < info string bad fen: Fen: expected six fields, got 2
    > position startpos moves d2d4 d2d4
    < info string unrecognised move d2d4
    > disp
    < 8 r n b q k b n r   Black to move
    < 7 p p p p p p p p   castling KQkq
    < 6 . . . . . . . .   en passant e3
    < 5 . . . . . . . .   halfmove 0
    < 4 . . . . P . . .   fullmove 1
    < 3 . . . . . . . .
    < 2 P P P P . P P P
    < 1 R N B Q K B N R
    <   a b c d e f g h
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
    < info string bad fen: Position: more promoted pieces than missing pawns
    > isready
    < readyok
    |}]
;;

let%expect_test "no move to play" =
  let choose (_position @ local) ~depth:_ =
    #{ Uci.score = #0L; move = (Option_u.none [@kind bits64]) (); nodes = #1L }
  in
  simulate ~choose [ "go" ];
  [%expect {|
    > go
    < info depth 4 score cp 0 nodes 1
    < bestmove 0000
    |}]
;;
