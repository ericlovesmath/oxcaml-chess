open Ox
open Unboxed_datatypes
open Chess_rules
open I64.O

type stage =
  | Noisy
  | Quiets

(* TODO: Hash move *)
(* TODO: Losing captures with SEE *)
(* TODO: Killer moves and History *)

type t =
  { position : Position.t
  ; moves : Movelist.t (** Only the current stage *)
  ; mutable index : i64 (** The next of [moves] to try *)
  ; mutable stages : stage list (** Still to be generated *)
  }

let create (position @ local) stages = exclave_
  { position; moves = (Movelist.create [@alloc stack]) (); index = #0L; stages }
;;

let noisy (position @ local) = exclave_ create position [ Noisy ]
let all (position @ local) = exclave_ create position [ Noisy; Quiets ]

let generate (t @ local) stage =
  match stage with
  | Noisy ->
    Movegen.generate_noisy t.position ~into:t.moves;
    Move_order.sort t.moves
  | Quiets ->
    (* Quiets all score 0, so there is nothing to sort *)
    Movegen.generate_quiets t.position ~into:t.moves
;;

let rec next (t @ local) =
  if t.index < Movelist.length t.moves
  then (
    let move = Movelist.get t.moves t.index in
    t.index <- t.index + #1L;
    if Position.is_legal t.position move
    then (Option_u.some [@kind bits64]) move
    else next t)
  else (
    match t.stages with
    | [] -> (Option_u.none [@kind bits64]) ()
    | stage :: rest ->
      generate t stage;
      t.index <- #0L;
      t.stages <- rest;
      next t)
;;
