open Core

type t = int

let create ~rank ~file = (rank * 8) + file
let rank t = t / 8
let file t = t mod 8
let unsafe_of_int i = i
let equal a b = a = b
let all = List.init 64 ~f:unsafe_of_int
let file_char t = Char.of_int_exn (Char.to_int 'a' + file t)
let to_string t = [%string "%{file_char t#Char}%{rank t + 1#Int}"]

let of_string s =
  if String.length s <> 2
  then None
  else (
    match s.[0], s.[1] with
    | ('a' .. 'h' as file), ('1' .. '8' as rank) ->
      let file = Char.to_int file - Char.to_int 'a' in
      let rank = Char.to_int rank - Char.to_int '1' in
      Some (create ~rank ~file)
    | _ -> None)
;;

let of_string_exn s =
  match of_string s with
  | Some sq -> sq
  | None ->
    invalid_arg [%string {|Square.of_string_exn: "%{String.escaped s}" is not a square|}]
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
      ; index = ((sq :> int) : int)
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
    let valid = Option.is_some (of_string input) in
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
