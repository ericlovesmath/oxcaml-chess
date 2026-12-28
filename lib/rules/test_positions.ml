open Core

let startpos = "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
let kiwipete = "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1"
let endgame = "8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1"
let promotions = "r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1"
let tricky = "rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8"
let midgame = "r4rk1/1pp1qppp/p1np1n2/2b1p1B1/2B1P1b1/P1NP1N2/1PP1QPPP/R4RK1 w - - 0 10"
let castling_back_rank = "r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1"

let print_side_by_side left right =
  List.iter2_exn
    (String.split_lines left)
    (String.split_lines right)
    ~f:(fun left right ->
      print_endline [%string "  %{String.pad_right left ~len:17}   %{right}"])
;;

let placement fen = String.take_while fen ~f:(Fn.non Char.is_whitespace)
