open Core
open Oxcaml_chess

let%expect_test "FEN letters for all twelve pieces" =
  let letters =
    let open List.Let_syntax in
    let%bind color = Piece.Color.all in
    let%bind kind = Piece.Kind.all in
    return (Piece.to_char #{ color; kind })
  in
  print_endline (String.of_list letters);
  [%expect {| PNBRQKpnbrqk |}]
;;
