open Core
open Ox
open Oxcaml_chess
open Common

type counts =
  { name : string
  ; mutable moves : int
  ; mutable illegal : int
  ; mutable en_passant : int
  ; mutable castles : int
  ; mutable promotions : int
  }
[@@deriving sexp_of]

let count counts move =
  counts.moves <- counts.moves + 1;
  (match Move.kind move with
   | En_passant -> counts.en_passant <- counts.en_passant + 1
   | Castle -> counts.castles <- counts.castles + 1
   | Normal | Double_push -> ());
  if Or_null.is_this (Move.promotion move) then counts.promotions <- counts.promotions + 1
;;

(* Raises instead of printing, so that a broken rule does not look like new output *)
let check position move after =
  let require condition rule =
    if not condition
    then failwith [%string "%{rule}: %{move#Move} in %{Fen.of_position position}"]
  in
  let broken =
    match Position.invariant after with
    | () -> None
    | exception Failure message -> Some message
  in
  if Position.is_legal position move
  then (
    require (Option.is_none broken) "a legal move breaks the invariant";
    let updated = Eval.make_move (Eval.of_position position) move in
    let from_scratch = Eval.of_position after in
    require
      (I64.equal (Eval.score updated) (Eval.score from_scratch))
      "Eval.make_move disagrees with Eval.of_position";
    let fen = Fen.of_position after in
    let round_trip = Fen.of_position (Fen.to_position_exn fen) in
    require (String.equal fen round_trip) "FEN does not round trip")
  else
    require
      ([%equal: string option]
         broken
         (Some "Position: the side that just moved left its king in check"))
      "a move is rejected without exposing the king"
;;

let rec walk position ~depth counts =
  let moves = Movelist.create () in
  Movegen.generate position ~into:moves;
  Movelist.iter moves ~f:(fun move ->
    let after = Position.make_move position move in
    check position move after;
    if Position.is_legal position move
    then (
      count counts move;
      if depth > 1 then walk after ~depth:(depth - 1) counts)
    else counts.illegal <- counts.illegal + 1)
;;

(* The counts show that every kind of move was really checked *)
let%expect_test "rules that hold for every move" =
  let row (name, fen) =
    let counts =
      { name; moves = 0; illegal = 0; en_passant = 0; castles = 0; promotions = 0 }
    in
    walk (Fen.to_position_exn fen) ~depth:2 counts;
    [%sexp (counts : counts)]
  in
  Fens.
    [ "startpos", startpos
    ; "kiwipete", kiwipete
    ; "endgame", endgame
    ; "promotions", promotions
    ; "tricky", tricky
    ; "midgame", midgame
    ; "en passant", en_passant
    ]
  |> List.map ~f:row
  |> Expectable.print;
  [%expect
    {|
    ┌────────────┬───────┬─────────┬────────────┬─────────┬────────────┐
    │ name       │ moves │ illegal │ en_passant │ castles │ promotions │
    ├────────────┼───────┼─────────┼────────────┼─────────┼────────────┤
    │ startpos   │  420  │  0      │ 0          │  0      │  0         │
    │ kiwipete   │ 2087  │  5      │ 1          │ 93      │  0         │
    │ endgame    │  205  │ 52      │ 0          │  0      │  0         │
    │ promotions │  270  │ 42      │ 0          │  6      │ 48         │
    │ tricky     │ 1530  │ 66      │ 0          │  1      │  4         │
    │ midgame    │ 2125  │ 45      │ 0          │  0      │  0         │
    │ en passant │  838  │ 25      │ 1          │  0      │  0         │
    └────────────┴───────┴─────────┴────────────┴─────────┴────────────┘
    |}]
;;
