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
   }

(** Arbitrarily high score for checkmates, but faster checkmates are better *)
let mate ply = #100_000L - ply

(** NOTE: Using a large number rather than [I64.max_value] as negation overflows *)
let inf = #1_000_000L

(** Abandons a search partway through *)
exception Stopped

(** If no legal moves, we assume mate if the side to move is in check, stalemate otherwise *)
let terminal (position @ local) ~ply =
  if Position.in_check position then -mate ply else #0L
;;

type node =
  #{ depth : i64
   ; ply : i64
   ; alpha : i64
   ; beta : i64
   ; eval : Eval.t
   }

(** Node one ply deeper with the turn flipped *)
let child_of node ~bound ~eval =
  #{ depth = node.#depth - #1L
   ; ply = node.#ply + #1L
   ; alpha = -node.#beta
   ; beta = -bound
   ; eval
   }
;;

(** Folds a searched [child] into [best] *)
let improve best move ~child =
  let nodes = best.#nodes + child.#nodes in
  let score = -child.#score in
  if score > best.#score
  then #{ score; move = (Option_u.some [@kind bits64]) move; nodes }
  else #{ best with nodes }
;;

type stage =
  | Noisy
  | Quiets

(** Folds [f] over the legal moves, most promising first, until the score reaches [beta] *)
let fold_moves (position @ local) ~beta ~init ~(f @ local) =
  let moves = (Movelist.create [@alloc stack]) () in
  let rec go stage i (best : result) =
    if best.#score >= beta
    then best
    else if i < Movelist.length moves
    then (
      let move = Movelist.get moves i in
      let best = if Position.is_legal position move then f best move else best in
      go stage (i + #1L) best)
    else (
      match stage with
      | Noisy ->
        (* Quiets all score 0, so there is nothing to sort *)
        Movegen.generate_quiets position ~into:moves;
        go Quiets #0L best
      | Quiets -> best)
  in
  Movegen.generate_noisy position ~into:moves;
  Movelist.sort moves ~score:Move_order.score;
  go Noisy #0L init [@nontail]
;;

(* TODO: We do not check terminal checks very well, which is a problem... need to fix with
   some kind of [unmove] maybe? *)
(** Negamax with alpha-beta pruning, returns the best score and the move *)
let rec negamax (position @ local) ~(should_stop @ local) node =
  if node.#depth = #0L
  then
    #{ score = Eval.score node.#eval
     ; move = (Option_u.none [@kind bits64]) ()
     ; nodes = #1L
     }
  else (
    if should_stop () then raise_notrace Stopped;
    let init = #{ score = -inf; move = (Option_u.none [@kind bits64]) (); nodes = #1L } in
    let best =
      fold_moves position ~beta:node.#beta ~init ~f:(fun best move ->
        let after = (Position.make_move [@alloc stack]) position move in
        let bound = I64.max node.#alpha best.#score in
        let eval = Eval.make_move node.#eval move in
        let child = negamax after ~should_stop (child_of node ~bound ~eval) in
        improve best move ~child)
    in
    (* Nothing beat [-inf], so nothing was legal *)
    match best.#move with
    | T #(None, _) -> #{ best with score = terminal position ~ply:node.#ply }
    | T #(Some, _) -> best)
;;

let search_or_stop (position @ local) ~depth ~(should_stop @ local) =
  let eval = Eval.of_position position in
  negamax position ~should_stop #{ depth; ply = #0L; alpha = -inf; beta = inf; eval }
;;

let search (position @ local) ~depth =
  search_or_stop position ~depth ~should_stop:(fun () -> false)
;;

let iterative_deepening (position @ local) ~max_depth ~(should_stop @ local) =
  let rec go_deeper (result : result) ~depth =
    if depth >= max_depth
    then #(result, ~depth)
    else (
      let next = depth + #1L in
      match search_or_stop position ~depth:next ~should_stop with
      | deeper -> go_deeper deeper ~depth:next
      | exception Stopped -> #(result, ~depth))
  in
  let first = search position ~depth:#1L in
  go_deeper first ~depth:#1L [@nontail]
;;
