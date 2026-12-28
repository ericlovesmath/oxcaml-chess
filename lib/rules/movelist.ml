open Core
open Chess_primitives

(** It is known that there is a maximum of 218 pseudolegal moves reachable from startpos,
    so we just leave a reasonable margin of 256, as is standard *)
let capacity = 256

type t =
  { moves : Move.t array
  ; mutable length : int
  }

(** Never read, as [get] only reaches pushed moves *)
let filler =
  let a1 = Square.unsafe_of_int 0 in
  Move.quiet ~moved:Pawn ~from:a1 ~to_:a1
;;

let create () = { moves = Array.create ~len:capacity filler; length = 0 }
let clear (t @ local) = t.length <- 0

let[@inline] push (t @ local) move =
  t.moves.(t.length) <- move;
  t.length <- t.length + 1
;;

let length (t @ local read) = t.length

let get (t @ local read) i =
  if i < 0 || i >= t.length then invalid_arg "Movelist.get: past the generated moves";
  (* [Obj.magic_read_write_uncontended] Safe because the [read_write] array goes straight
     to [Array.get] and is never bound, stored or returned, so nothing can write through
     it. Revisit when contention comes into play... *)
  (Obj.magic_read_write_uncontended t.moves).(i)
;;

let find (t @ local read) ~(f @ local) =
  let mutable i = 0 in
  let mutable found = Null in
  while i < t.length do
    let move = get t i in
    if f move
    then (
      found <- This move;
      i <- t.length)
    else i <- i + 1
  done;
  found
;;

let exists (t @ local read) ~(f @ local) =
  match find t ~f with
  | Null -> false
  | This _ -> true
;;

(* Insertion sort, descending, near-linear lol *)
let sort (t @ local) ~(score @ local) =
  let moves = t.moves in
  for i = 1 to t.length - 1 do
    let move = moves.(i) in
    let move_score = score move in
    let mutable j = i in
    while j > 0 && score moves.(j - 1) < move_score do
      moves.(j) <- moves.(j - 1);
      j <- j - 1
    done;
    moves.(j) <- move
  done
;;

let%expect_test "out of bounds raises" =
  let attempt name f =
    match f () with
    | () -> print_endline [%string "%{name}: accepted"]
    | exception Invalid_argument message -> print_endline [%string "%{name}: %{message}"]
  in
  let t = create () in
  let fill () =
    while length t < capacity do
      push t filler
    done
  in
  attempt "push until full" fill;
  attempt "push when full" (fun () -> push t filler);
  clear t;
  attempt "get after clear" (fun () -> ignore (get t 0 : Move.t));
  attempt "refill" fill;
  [%expect
    {|
    push until full: accepted
    push when full: index out of bounds
    get after clear: Movelist.get: past the generated moves
    refill: accepted
    |}]
;;
