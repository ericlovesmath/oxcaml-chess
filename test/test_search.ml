open Core
open Ox
open Oxcaml_chess
open Common

let search_row ~depth (case, fen) =
  let #{ Search.score; move; _ } = Search.search (Fen.to_position_exn fen) ~depth in
  [%sexp
    { case : string; fen : string; move = (san_or_none move : string); score : I64.t }]
;;

let%expect_test "mates, stalemate and winning a queen" =
  [ "mate in 1", "6k1/5ppp/8/8/8/8/8/R3K3 w Q - 0 1"
  ; "hanging queen", "4k3/8/8/3q4/4B3/8/8/4K3 w - - 0 1"
  ; "stalemate", "7k/5Q2/6K1/8/8/8/8/8 b - - 0 1"
  ; "checkmate", "R5k1/5ppp/8/8/8/8/8/6K1 b - - 0 1"
  ; "black mates in 1", "r3k3/8/8/8/8/8/5PPP/6K1 b q - 0 1"
  ; "mated in 1", "8/8/8/8/8/1k6/7r/K7 w - - 0 1"
  ; "only move is Kf7", "6k1/6P1/7K/8/8/8/8/8 b - - 0 1"
  ]
  |> List.map ~f:(search_row ~depth:#4L)
  |> Expectable.print;
  [%expect
    {|
    ┌──────────────────┬───────────────────────────────────┬──────┬─────────┐
    │ case             │ fen                               │ move │ score   │
    ├──────────────────┼───────────────────────────────────┼──────┼─────────┤
    │ mate in 1        │ 6k1/5ppp/8/8/8/8/8/R3K3 w Q - 0 1 │ Ra8  │   99999 │
    │ hanging queen    │ 4k3/8/8/3q4/4B3/8/8/4K3 w - - 0 1 │ Bxd5 │     330 │
    │ stalemate        │ 7k/5Q2/6K1/8/8/8/8/8 b - - 0 1    │ none │       0 │
    │ checkmate        │ R5k1/5ppp/8/8/8/8/8/6K1 b - - 0 1 │ none │ -100000 │
    │ black mates in 1 │ r3k3/8/8/8/8/8/5PPP/6K1 b q - 0 1 │ Ra1  │   99999 │
    │ mated in 1       │ 8/8/8/8/8/1k6/7r/K7 w - - 0 1     │ Kb1  │  -99998 │
    │ only move is Kf7 │ 6k1/6P1/7K/8/8/8/8/8 b - - 0 1    │ Kf7  │    -860 │
    └──────────────────┴───────────────────────────────────┴──────┴─────────┘
    |}]
;;

(* Depth 1, as searching deeper hides what happens at the horizon *)
let%expect_test "captures, promotions and checks are played out past the horizon" =
  [ "pawn is defended", "4k3/8/2p5/3p4/8/8/3Q4/4K3 w - - 0 1"
  ; "captures are optional", "3qk3/8/8/8/3P4/4P3/8/4K3 w - - 0 1"
  ; "opponent promotes next", "8/P6k/8/8/8/8/8/K7 b - - 0 1"
  ; "check is mate", "6k1/5ppp/8/8/8/8/8/R3K3 w Q - 0 1"
  ; "check is not mate", "4k3/8/8/3q4/4B3/8/8/4K3 w - - 0 1"
  ]
  |> List.map ~f:(search_row ~depth:#1L)
  |> Expectable.print;
  [%expect
    {|
    ┌────────────────────────┬─────────────────────────────────────┬──────┬───────┐
    │ case                   │ fen                                 │ move │ score │
    ├────────────────────────┼─────────────────────────────────────┼──────┼───────┤
    │ pawn is defended       │ 4k3/8/2p5/3p4/8/8/3Q4/4K3 w - - 0 1 │ Kf1  │   700 │
    │ captures are optional  │ 3qk3/8/8/8/3P4/4P3/8/4K3 w - - 0 1  │ Kf1  │  -665 │
    │ opponent promotes next │ 8/P6k/8/8/8/8/8/K7 b - - 0 1        │ Kg7  │  -880 │
    │ check is mate          │ 6k1/5ppp/8/8/8/8/8/R3K3 w Q - 0 1   │ Ra8  │ 99999 │
    │ check is not mate      │ 4k3/8/8/3q4/4B3/8/8/4K3 w - - 0 1   │ Bxd5 │   340 │
    └────────────────────────┴─────────────────────────────────────┴──────┴───────┘
    |}]
;;

let%expect_test "the 50-move rule" =
  [ "only a pawn move keeps the win", "7k/8/8/8/8/8/P7/KQ6 w - - 99 80"
  ; "mate comes first", "6k1/5ppp/8/8/8/8/8/R3K3 w - - 99 80"
  ; "check is not mate", "6k1/5pp1/8/8/8/8/8/R3K3 w - - 99 80"
  ]
  |> List.map ~f:(search_row ~depth:#3L)
  |> Expectable.print;
  [%expect
    {|
    ┌────────────────────────────────┬─────────────────────────────────────┬──────┬───────┐
    │ case                           │ fen                                 │ move │ score │
    ├────────────────────────────────┼─────────────────────────────────────┼──────┼───────┤
    │ only a pawn move keeps the win │ 7k/8/8/8/8/8/P7/KQ6 w - - 99 80     │ a3   │  1010 │
    │ mate comes first               │ 6k1/5ppp/8/8/8/8/8/R3K3 w - - 99 80 │ Ra8  │ 99999 │
    │ check is not mate              │ 6k1/5pp1/8/8/8/8/8/R3K3 w - - 99 80 │ Rb1  │     0 │
    └────────────────────────────────┴─────────────────────────────────────┴──────┴───────┘
    |}]
;;

let%expect_test "deepening plays the last depth that finished" =
  let position = Fen.to_position_exn Fens.kiwipete in
  let row stop_at_check =
    let checks = ref 0 in
    let #(#{ Search.score; move; nodes }, ~depth) =
      Search.iterative_deepening position ~max_depth:#4L ~should_stop:(fun () ->
        incr checks;
        !checks = stop_at_check)
    in
    let searched = Search.search position ~depth in
    [%sexp
      { stop_at_check : int
      ; depth : I64.t
      ; move = (san_or_none move : string)
      ; score : I64.t
      ; nodes : I64.t
      ; same_as_search =
          (I64.equal score searched.#score && I64.equal nodes searched.#nodes : bool)
      }]
  in
  [ row 1; row 10_000; row 1_000_000 ] |> Expectable.print;
  [%expect
    {|
    ┌───────────────┬───────┬──────┬───────┬───────┬────────────────┐
    │ stop_at_check │ depth │ move │ score │ nodes │ same_as_search │
    ├───────────────┼───────┼──────┼───────┼───────┼────────────────┤
    │       1       │ 1     │ Bxa6 │ 90    │   674 │ true           │
    │   10000       │ 3     │ Bxa6 │ 70    │  5414 │ true           │
    │ 1000000       │ 4     │ Bxa6 │ 70    │ 21165 │ true           │
    └───────────────┴───────┴──────┴───────┴───────┴────────────────┘
    |}]
;;

(** What [Search.search] should score, without pruning, move ordering or a running
    evaluation *)
let rec plain_score position ~depth ~ply =
  let in_check = Position.in_check position in
  let can_decline = depth <= 0 && not in_check in
  let scores =
    (List.filter [@kind bits64]) (generate_list position) ~f:(fun move ->
      Position.is_legal position move && (is_noisy move || not can_decline))
    |> (List.map [@kind bits64 value_or_null]) ~f:(fun move ->
      -plain_score (Position.make_move position move) ~depth:(depth - 1) ~ply:(ply + 1))
  in
  let scores =
    if can_decline
    then I64.to_int_trunc (Eval.score (Eval.of_position position)) :: scores
    else scores
  in
  match List.max_elt scores ~compare:Int.compare with
  | Some best -> best
  | None -> if in_check then ply - 100_000 else 0
;;

(* Few captures, as they explode without pruning *)
let%expect_test "pruning only changes the score by missing checks" =
  let row (case, fen, depth) =
    let position = Fen.to_position_exn fen in
    [%sexp
      { case : string
      ; depth : int
      ; score = ((Search.search position ~depth:(I64.of_int depth)).#score : I64.t)
      ; plain = (plain_score position ~depth ~ply:0 : int)
      }]
  in
  [ "startpos", Fens.startpos, 2
  ; "endgame", Fens.endgame, 3
  ; "castling", Fens.castling, 3
  ; "en passant and promotions", "4k3/P5p1/8/3pP3/8/8/p5P1/4K3 w - d6 0 1", 2
  ; "missed fork", Fens.pinned, 2
  ; "mate in 2", "7k/8/8/8/8/8/R7/1R4K1 w - - 0 1", 3
  ]
  |> List.map ~f:row
  |> Expectable.print;
  [%expect
    {|
    ┌───────────────────────────┬───────┬───────┬───────┐
    │ case                      │ depth │ score │ plain │
    ├───────────────────────────┼───────┼───────┼───────┤
    │ startpos                  │ 2     │     0 │     0 │
    │ endgame                   │ 3     │   110 │   110 │
    │ castling                  │ 3     │  1000 │  1000 │
    │ en passant and promotions │ 2     │   895 │   895 │
    │ missed fork               │ 2     │   -65 │   390 │
    │ mate in 2                 │ 3     │ 99997 │ 99997 │
    └───────────────────────────┴───────┴───────┴───────┘
    |}]
;;
