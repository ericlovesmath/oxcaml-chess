open Core
open Ox
open Unboxed_datatypes

type t = i64 [@@deriving equal ~zero_alloc:strict]

let unsafe_of_i64 i = i
let to_i64 t = t
let unsafe_offset t delta = I64.O.(t + I64.of_int delta)
let create ~rank ~file = I64.of_int ((rank * 8) + file)
let rank t = I64.to_int_trunc (I64.shift_right_logical t 3)
let file t = I64.to_int_trunc (I64.bit_and t #7L)
let flip_rank t = I64.bit_xor t #56L
let all = (List.init [@kind bits64]) 64 ~f:I64.of_int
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

let%expect_test "testing of_string" =
  [ "a1"; "h1"; "a8"; "h8"; "e4"; "d5" ]
  |> List.map ~f:(fun square ->
    let sq = of_string_exn square in
    [%sexp
      { square : string
      ; rank = (rank sq : int)
      ; file = (file sq : int)
      ; index = (I64.to_int_trunc sq : int)
      }])
  |> Expectable.print;
  [%expect
    {|
    ┌────────┬──────┬──────┬───────┐
    │ square │ rank │ file │ index │
    ├────────┼──────┼──────┼───────┤
    │ a1     │ 0    │ 0    │  0    │
    │ h1     │ 0    │ 7    │  7    │
    │ a8     │ 7    │ 0    │ 56    │
    │ h8     │ 7    │ 7    │ 63    │
    │ e4     │ 3    │ 4    │ 28    │
    │ d5     │ 4    │ 3    │ 35    │
    └────────┴──────┴──────┴───────┘
    |}];
  [ "i1"; "a9"; "a0"; "e"; ""; "e44"; "4e" ]
  |> List.map ~f:(fun input ->
    let valid = (Option_u.is_some [@kind bits64]) (of_string input) in
    [%sexp { input : string; valid : bool }])
  |> Expectable.print;
  [%expect
    {|
    ┌───────┬───────┐
    │ input │ valid │
    ├───────┼───────┤
    │ i1    │ false │
    │ a9    │ false │
    │ a0    │ false │
    │ e     │ false │
    │       │ false │
    │ e44   │ false │
    │ 4e    │ false │
    └───────┴───────┘
    |}]
;;
