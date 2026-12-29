open Core
open Ox
open Unboxed_datatypes
open Oxcaml_chess

let%expect_test "of_string_exn on valid squares" =
  [ "a1"; "h1"; "a8"; "h8"; "e4"; "d5" ]
  |> List.map ~f:(fun square ->
    let sq = Square.of_string_exn square in
    [%sexp
      { square : string
      ; rank = (Square.rank sq : int)
      ; file = (Square.file sq : int)
      ; index = (I64.to_int_trunc (Square.to_i64 sq) : int)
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
    |}]
;;

let%expect_test "of_string rejects malformed squares" =
  [ "i1"; "a9"; "a0"; "e"; ""; "e44"; "4e" ]
  |> List.map ~f:(fun input ->
    let valid = (Option_u.is_some [@kind bits64]) (Square.of_string input) in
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
