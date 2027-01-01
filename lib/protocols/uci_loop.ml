open Core
open Chess_rules
open Chess_engine
module Span = Time_ns.Span

let now () = Span.of_int63_ns (Time_now.nanosecond_counter_for_timing ())

(** Buffer to ensure output reaches GUI *)
let overhead = Span.of_int_ms 10

(* TODO: Once [stop] is read on another thread, that thread can watch the clock too, and
   [should_stop] becomes one read of an atomic flag, without the counter. *)
let think position ~max_depth time =
  let should_stop =
    match time with
    | Null -> fun () -> false
    | This time ->
      let deadline = Span.(now () + time - overhead) in
      let calls = ref 0 in
      (* 64 arbitrarily chosen *)
      fun () ->
        incr calls;
        !calls land 63 = 0 && Span.(now () >= deadline)
  in
  Search.iterative_deepening position ~max_depth ~should_stop
;;

let run ~read_line =
  let rec play position =
    match read_line () with
    | None -> ()
    | Some line ->
      (match Uci.parse line ~position with
       | Quit -> ()
       | Ignore -> play position
       | Position position -> play position
       | Reply text ->
         print_endline text;
         play position
       | Go { max_depth; time } ->
         let #(result, ~depth) = think position ~max_depth time in
         print_endline (Uci.go_reply result ~depth);
         play position)
  in
  play Position.start
;;
