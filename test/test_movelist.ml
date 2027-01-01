open Core
open Ox
open Oxcaml_chess
open Common

(* Deliberately not shared with [Movelist], so that changing it shows up here *)
let capacity = 256

let%expect_test "out of bounds raises" =
  let attempt name f =
    match f () with
    | () -> print_endline [%string "%{name}: accepted"]
    | exception Invalid_argument message -> print_endline [%string "%{name}: %{message}"]
    | exception Assert_failure _ -> print_endline [%string "%{name}: out of bounds"]
  in
  let t = Movelist.create () in
  let push () = Movelist.push t (Move.quiet ~moved:Pawn ~from:(sq "a1") ~to_:(sq "a2")) in
  let fill () =
    for _ = 1 to capacity do
      push ()
    done
  in
  let get i () =
    let (_ : Move.t) = Movelist.get t (I64.of_int i) in
    ()
  in
  attempt "push until full" fill;
  attempt "push when full" push;
  Movelist.clear t;
  attempt "get after clear" (get 0);
  attempt "set_score after clear" (fun () -> Movelist.set_score t #0L ~score:#1L);
  attempt "refill" fill;
  attempt "get before the start" (get (-1));
  [%expect
    {|
    push until full: accepted
    push when full: out of bounds
    get after clear: Movelist.get: past the generated moves
    set_score after clear: Movelist.set_score: past the generated moves
    refill: accepted
    get before the start: Movelist.get: past the generated moves
    |}]
;;
