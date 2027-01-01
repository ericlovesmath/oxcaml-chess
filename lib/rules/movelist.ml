open Core
open Ox
open Unboxed_datatypes
open Chess_primitives
open I64.O

(** It is known that there is a maximum of 218 pseudolegal moves reachable from startpos,
    so we just leave a reasonable margin of 256, as is standard *)
let capacity = 256

type entry =
  #{ score : i64
   ; move : Move.t
   }

type t =
  { entries : entry array
  ; mutable length : i64
  }

(** The entries start as garbage, but [get] only reaches pushed moves *)
let%template create () =
  { entries = Array.magic_create_uninitialized ~len:capacity; length = #0L }
  [@exclave_if_stack a]
[@@alloc a = (heap, stack)]
;;

let[@inline] clear (t @ local) = t.length <- #0L

let[@inline] push (t @ local) move =
  [%addr t.entries.(t.length) := #{ score = #0L; move }] [@mode local];
  t.length <- t.length + #1L
;;

let[@inline] length (t @ local read) = t.length

let[@inline] get (t @ local read) i =
  if i < #0L || i >= t.length then invalid_arg "Movelist.get: past the generated moves";
  [%addr !(t.entries.(i).#move)] [@mode local read] [@nontail]
;;

let[@inline] iter (t @ local read) ~(f @ local) =
  for%loop.I64 i = #0L to (length t [@for.exclusive]) do
    f (get t i)
  done
;;

let find (t @ local read) ~(f @ local) =
  let rec go i =
    if i >= t.length
    then (Option_u.none [@kind bits64]) ()
    else (
      let move = get t i in
      if f move then (Option_u.some [@kind bits64]) move else go (i + #1L))
  in
  go #0L [@nontail]
;;

let exists (t @ local read) ~(f @ local) = (Option_u.is_some [@kind bits64]) (find t ~f)

let[@inline] set_score (t @ local) i ~score =
  if i < #0L || i >= t.length
  then invalid_arg "Movelist.set_score: past the generated moves";
  [%addr t.entries.(i).#score := score] [@mode local]
;;

(** Insertion sort, descending *)
let sort (t @ local) =
  let entries = t.entries in
  for%loop.I64 i = #0L to (t.length [@for.exclusive]) do
    let entry = [%addr !(entries.(i))] [@mode local] in
    let mutable j = i in
    while j > #0L && ([%addr !(entries.(j - #1L).#score)] [@mode local]) < entry.#score do
      [%addr entries.(j) := !(entries.(j - #1L))] [@mode local];
      j <- j - #1L
    done;
    [%addr entries.(j) := entry] [@mode local]
  done
;;
