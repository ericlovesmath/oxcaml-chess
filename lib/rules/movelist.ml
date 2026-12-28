open Core
open Ox
open Unboxed_datatypes
open Chess_primitives

(** It is known that there is a maximum of 218 pseudolegal moves reachable from startpos,
    so we just leave a reasonable margin of 256, as is standard *)
let capacity = 256

(** [push] only writes [move], [sort] writes [score] before reading it *)
type entry =
  #{ score : i64
   ; move : Move.t
   }

type t =
  { entries : entry array @@ global
  ; mutable length : i64
  }

(** The entries start as garbage, but [get] only reaches pushed moves *)
let create () = { entries = Array.magic_create_uninitialized ~len:capacity; length = #0L }

let clear (t @ local) = t.length <- #0L

let[@inline] push (t @ local) move =
  [%addr t.entries.(t.length).#move := move];
  t.length <- I64.O.(t.length + #1L)
;;

let length (t @ local read) = t.length

let get (t @ local read) i =
  if I64.O.(i < #0L || i >= t.length)
  then invalid_arg "Movelist.get: past the generated moves";
  [%addr !(t.entries.(i).#move)] [@mode local read] [@nontail]
;;

let find (t @ local read) ~(f @ local) =
  let rec go i =
    if I64.O.(i >= t.length)
    then (Option_u.none [@kind bits64]) ()
    else (
      let move = get t i in
      if f move then (Option_u.some [@kind bits64]) move else go I64.O.(i + #1L))
  in
  go #0L [@nontail]
;;

let exists (t @ local read) ~(f @ local) = (Option_u.is_some [@kind bits64]) (find t ~f)

(** Insertion sort, descending *)
let sort (t @ local) ~(score @ local) =
  let open I64.O in
  let entries = t.entries in
  let mutable i = #0L in
  while i < t.length do
    let move = [%addr !(entries.(i).#move)] in
    let entry = #{ score = score move; move } in
    let mutable j = i in
    while j > #0L && [%addr !(entries.(j - #1L).#score)] < entry.#score do
      [%addr entries.(j) := !(entries.(j - #1L))];
      j <- j - #1L
    done;
    [%addr entries.(j) := entry];
    i <- i + #1L
  done
;;

let%expect_test "out of bounds raises" =
  let attempt name f =
    match f () with
    | () -> print_endline [%string "%{name}: accepted"]
    | exception Invalid_argument message -> print_endline [%string "%{name}: %{message}"]
    | exception Assert_failure _ -> print_endline [%string "%{name}: out of bounds"]
  in
  let t = create () in
  let a1 = Square.create ~rank:0 ~file:0 in
  let push () = push t (Move.quiet ~moved:Pawn ~from:a1 ~to_:a1) in
  let fill () =
    while I64.O.(length t < I64.of_int capacity) do
      push ()
    done
  in
  attempt "push until full" fill;
  attempt "push when full" push;
  clear t;
  attempt "get after clear" (fun () ->
    let (_ : Move.t) = get t #0L in
    ());
  attempt "refill" fill;
  [%expect
    {|
    push until full: accepted
    push when full: out of bounds
    get after clear: Movelist.get: past the generated moves
    refill: accepted
    |}]
;;
