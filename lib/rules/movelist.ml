open Core
open Chess_primitives
module I64 = Ox.I64

(** It is known that there is a maximum of 218 pseudolegal moves reachable from startpos,
    so we just leave a reasonable margin of 256, as is standard *)
let capacity = 256

(** [push] only writes [move], [sort] writes [score] before reading it *)
type entry =
  #{ score : int
   ; move : Move.t
   }

type t =
  { entries : entry array
  ; mutable length : int
  }

(** Only fills the new array. Never read, as [get] only reaches pushed moves *)
let filler =
  let a1 = Square.unsafe_of_int 0 in
  Move.quiet ~moved:Pawn ~from:a1 ~to_:a1
;;

let create () =
  { entries = Array.create ~len:capacity #{ score = 0; move = filler }; length = 0 }
;;

let clear (t @ local) = t.length <- 0

let[@inline] push (t @ local) move =
  [%addr t.entries.(I64.of_int t.length).#move := move] [@mode local];
  t.length <- t.length + 1
;;

let length (t @ local read) = t.length

let get (t @ local read) i =
  if i < 0 || i >= t.length then invalid_arg "Movelist.get: past the generated moves";
  [%addr !(t.entries.(I64.of_int i).#move)] [@mode local read] [@nontail]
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

(** Insertion sort, descending *)
let sort (t @ local) ~(score @ local) =
  let entries = t.entries in
  for i = 0 to t.length - 1 do
    let move = entries.(i).#move in
    let entry = #{ score = score move; move } in
    let mutable j = i in
    while j > 0 && entries.(j - 1).#score < entry.#score do
      entries.(j) <- entries.(j - 1);
      j <- j - 1
    done;
    entries.(j) <- entry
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
    push when full: out of bounds
    get after clear: Movelist.get: past the generated moves
    refill: accepted
    |}]
;;
