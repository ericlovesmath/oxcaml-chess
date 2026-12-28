open Core
open Ox
open Unboxed_datatypes
open Chess_primitives
open Chess_rules
open I64.O

(* TODO: Quiescence Search *)
(* TODO: Killer moves and a history table, scored above quiets and below captures *)

type result =
  #{ score : i64
   ; move : (Move.t Option_u.t[@kind bits64])
   ; nodes : i64
   ; leaves : i64
   }

(** Arbitrarily high score for checkmates, but faster checkmates are better *)
let mate ply = #100_000L - ply

(** NOTE: Using a large number rather than [I64.max_value] as negation overflows *)
let inf = #1_000_000L

(** If no legal moves, we assume mate if the side to move is in check, stalemate otherwise *)
let terminal (position @ local) ~ply =
  if Position.in_check position then -mate ply else #0L
;;

type node =
  #{ depth : i64
   ; ply : i64
   ; alpha : i64
   ; beta : i64
   ; score : i64
   }

(** Node one ply deeper with the turn flipped *)
let child_of node ~bound ~delta =
  #{ depth = node.#depth - #1L
   ; ply = node.#ply + #1L
   ; alpha = -node.#beta
   ; beta = -bound
   ; score = -(node.#score + delta)
   }
;;

(** Folds a searched [child] into [best] *)
let improve best move ~child =
  let nodes = best.#nodes + child.#nodes in
  let leaves = best.#leaves + child.#leaves in
  let score = -child.#score in
  if score > best.#score
  then #{ score; move = (Option_u.some [@kind bits64]) move; nodes; leaves }
  else #{ best with nodes; leaves }
;;

(* TODO: We do not check terminal checks very well, which is a problem... need to fix with
   some kind of [unmove] maybe? *)
(** Negamax with alpha-beta pruning, returns the best score and the move. [movelists]
    holds one for each ply. *)
let rec negamax (position @ local) node ~movelists =
  if node.#depth = #0L
  then
    #{ score = node.#score
     ; move = (Option_u.none [@kind bits64]) ()
     ; nodes = #1L
     ; leaves = #1L
     }
  else (
    let moves = Iarray.get movelists (I64.to_int_trunc node.#ply) in
    Movegen.generate position ~into:moves;
    Movelist.sort moves ~score:Move_order.score;
    let mutable best =
      #{ score = -inf
       ; move = (Option_u.none [@kind bits64]) ()
       ; nodes = #1L
       ; leaves = #0L
       }
    in
    let mutable bound = node.#alpha in
    let mutable i = #0L in
    while bound < node.#beta && i < Movelist.length moves do
      let move = Movelist.get moves i in
      if Position.is_legal position move
      then (
        let after = (Position.make_move [@alloc stack]) position move in
        let delta = Eval.delta position move in
        let child = negamax after (child_of node ~bound ~delta) ~movelists in
        best <- improve best move ~child;
        bound <- I64.max bound best.#score);
      i <- i + #1L
    done;
    (* Nothing beat [-inf], so nothing was legal *)
    match best.#move with
    | T #(None, _) -> #{ best with score = terminal position ~ply:node.#ply }
    | T #(Some, _) -> best)
;;

let search (position @ local) ~depth =
  let score = Eval.score position in
  negamax
    position
    #{ depth = I64.of_int depth; ply = #0L; alpha = -inf; beta = inf; score }
    ~movelists:(Iarray.init depth ~f:(fun _ -> Movelist.create ()))
;;

let%expect_test "trivial search tests" =
  let test (case, fen) =
    let #{ move; _ } = search (Fen.to_position_exn fen) ~depth:4 in
    let move =
      match move with
      | T #(None, _) -> "none"
      | T #(Some, move) -> Move.san move
    in
    [%sexp { case : string; fen : string; move : string }]
  in
  List.map
    ~f:test
    [ "mate in 1", "6k1/5ppp/8/8/8/8/8/R3K3 w Q - 0 1"
    ; "hanging queen", "4k3/8/8/3q4/4B3/8/8/4K3 w - - 0 1"
    ; "stalemate", "7k/5Q2/6K1/8/8/8/8/8 b - - 0 1"
    ; "checkmate", "R5k1/5ppp/8/8/8/8/8/6K1 b - - 0 1"
    ]
  |> Expectable.print;
  [%expect
    {|
    ┌───────────────┬───────────────────────────────────┬──────┐
    │ case          │ fen                               │ move │
    ├───────────────┼───────────────────────────────────┼──────┤
    │ mate in 1     │ 6k1/5ppp/8/8/8/8/8/R3K3 w Q - 0 1 │ Ra8  │
    │ hanging queen │ 4k3/8/8/3q4/4B3/8/8/4K3 w - - 0 1 │ Bxd5 │
    │ stalemate     │ 7k/5Q2/6K1/8/8/8/8/8 b - - 0 1    │ none │
    │ checkmate     │ R5k1/5ppp/8/8/8/8/8/6K1 b - - 0 1 │ none │
    └───────────────┴───────────────────────────────────┴──────┘
    |}]
;;
