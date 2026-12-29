open Core
open Ox
open Unboxed_datatypes

type t = i64 [@@deriving equal ~zero_alloc:strict]

let unsafe_of_i64 i = i
let to_i64 t = t
let unsafe_offset t delta = I64.O.(t + delta)
let create ~rank ~file = I64.of_int ((rank * 8) + file)
let rank t = I64.to_int_trunc (I64.shift_right_logical t 3)
let file t = I64.to_int_trunc (I64.bit_and t #7L)
let flip_rank t = I64.bit_xor t #56L
let file_char t = Char.of_int_exn (Char.to_int 'a' + file t)
let to_string t = [%string "%{file_char t#Char}%{rank t + 1#Int}"]

let of_string s =
  if String.length s <> 2
  then (Option_u.none [@kind bits64]) ()
  else (
    match s.[0], s.[1] with
    | ('a' .. 'h' as file), ('1' .. '8' as rank) ->
      let file = Char.to_int file - Char.to_int 'a' in
      let rank = Char.to_int rank - Char.to_int '1' in
      (Option_u.some [@kind bits64]) (create ~rank ~file)
    | _ -> (Option_u.none [@kind bits64]) ())
;;

let of_string_exn s : t =
  match of_string s with
  | T #(Some, sq) -> sq
  | T #(None, _) ->
    (* TODO: Replace with [Nothing.unreachable_code] once it is layout poly *)
    (match
       invalid_arg
         [%string {|Square.of_string_exn: "%{String.escaped s}" is not a square|}]
     with
     | (_ : Nothing.t) -> .)
;;

let diagram ~f =
  let line rank =
    let squares = List.init 8 ~f:(fun file -> f (create ~rank ~file)) in
    let squares = String.of_list (List.intersperse squares ~sep:' ') in
    [%string "%{rank + 1#Int} %{squares}"]
  in
  List.rev ("  a b c d e f g h" :: List.init 8 ~f:line)
;;
