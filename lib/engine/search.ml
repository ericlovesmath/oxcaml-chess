open Ox
open Unboxed_datatypes
open Chess_primitives
open Chess_rules
open I64.O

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

let is_checkmate (position @ local) =
  Position.in_check position
  && ((Option_u.is_none [@kind bits64])
        (Move_picker.next (Move_picker.all position)) [@nontail])
;;

let is_draw (position @ local) =
  Position.is_repetition position
  || (Position.halfmove_clock position >= #100L && not (is_checkmate position))
;;

type node =
  #{ depth : i64
   ; ply : i64
   ; alpha : i64
   ; beta : i64
   ; eval : Eval.t
   }

(** Node after [move], with the turn flipped. Only a score above [alpha] is of interest. *)
let[@inline] child_of node move ~alpha =
  #{ depth = node.#depth - #1L
   ; ply = node.#ply + #1L
   ; alpha = -node.#beta
   ; beta = -alpha
   ; eval = Eval.make_move node.#eval move
   }
;;

let[@inline] leaf ~score =
  #{ score; move = (Option_u.none [@kind bits64]) (); nodes = #1L }
;;

(** Folds a searched [child] into [best] *)
let improve best move ~child =
  let nodes = best.#nodes + child.#nodes in
  let score = -child.#score in
  if score > best.#score
  then #{ score; move = (Option_u.some [@kind bits64]) move; nodes }
  else #{ best with nodes }
;;

let[@inline] stands_pat node = Eval.score node.#eval >= node.#beta

(** Makes [move] and searches the [child] node it leads to *)
let rec play (position @ local) move ~(should_stop @ local) child =
  let after = (Position.make_move [@alloc stack]) position move in
  if is_draw after then leaf ~score:#0L else negamax after ~should_stop child [@nontail]

(** Negamax with alpha-beta pruning, returns the best score and the move *)
and negamax (position @ local) ~(should_stop @ local) node =
  (* Past the horizon only captures and promotions are searched *)
  let can_decline = node.#depth <= #0L && not (Position.in_check position) in
  let init = leaf ~score:(if can_decline then Eval.score node.#eval else -inf) in
  if init.#score >= node.#beta
  then init
  else (
    if should_stop () then raise_notrace Stopped;
    let moves =
      if can_decline then Move_picker.noisy position else Move_picker.all position
    in
    let rec go (best : result) =
      if best.#score >= node.#beta
      then best
      else (
        match Move_picker.next moves with
        | T #(None, _) -> best
        | T #(Some, move) ->
          let child = child_of node move ~alpha:(I64.max node.#alpha best.#score) in
          (* Delta pruning *)
          if can_decline && stands_pat child
          then go best
          else go (improve best move ~child:(play position move ~should_stop child)))
    in
    let best = go init in
    (* Nothing beat [-inf], so nothing was legal *)
    if best.#score > -inf
    then best
    else #{ best with score = terminal position ~ply:node.#ply })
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
