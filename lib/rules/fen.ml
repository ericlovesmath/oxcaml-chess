open Core
open Unboxed_datatypes
open Chess_primitives

let fail message = failwith [%string "Fen: %{message}"]

let rank_to_string board rank =
  List.init 8 ~f:(fun file -> Board.char_at board (Square.create ~rank ~file))
  |> List.group ~break:(fun a b -> not (Char.equal a '.' && Char.equal b '.'))
  |> List.map ~f:(function
    | '.' :: _ as empties -> Int.to_string (List.length empties)
    | pieces -> String.of_list pieces)
  |> String.concat
;;

let of_board board =
  List.init 8 ~f:(rank_to_string board) |> List.rev |> String.concat ~sep:"/"
;;

let color_kind_of_char c =
  match Piece.Kind.of_char c with
  | Some kind -> (if Char.is_uppercase c then Piece.Color.White else Black), kind
  | None -> fail [%string "'%{Char.escaped c}' is not a piece letter"]
;;

(* One rank field expanded to one entry per file *)
let expand_rank field =
  String.to_list field
  |> List.concat_map ~f:(fun c ->
    match Char.get_digit c with
    | Some 0 -> fail "a run of empty squares cannot be 0"
    | Some empties -> List.init empties ~f:(fun _ -> None)
    | None -> [ Some (color_kind_of_char c) ])
;;

let to_board_exn s =
  let fields = String.split s ~on:'/' in
  let ranks = List.length fields in
  if ranks <> 8 then fail [%string "expected eight ranks, got %{ranks#Int}"];
  let pieces =
    List.concat_mapi fields ~f:(fun i field ->
      let rank = 7 - i in
      let files = expand_rank field in
      let width = List.length files in
      if width <> 8 then fail [%string "rank %{rank + 1#Int} has %{width#Int} files"];
      List.filter_mapi files ~f:(fun file piece ->
        let%map.Option color, kind = piece in
        ({ piece = #{ color; kind }; square = Square.create ~rank ~file } : Board.placed)))
  in
  let board = Board.of_pieces pieces in
  Board.invariant board;
  board
;;

let of_position pos =
  let placement = of_board (Position.board pos) in
  let side = Position.to_move pos in
  let castling = Position.castling pos in
  let en_passant = Position.en_passant_to_string pos in
  let halfmove = Position.halfmove_clock pos in
  let fullmove = Position.fullmove_number pos in
  [%string
    "%{placement} %{side#Piece.Color} %{castling#Castling} %{en_passant} %{halfmove#Int} \
     %{fullmove#Int}"]
;;

let fail_field name s = fail [%string {|bad %{name} "%{String.escaped s}"|}]

let parse_field name of_string s =
  match of_string s with
  | Some value -> value
  | None -> fail_field name s
;;

let en_passant_of_string = function
  | "-" -> (Option_u.none [@kind bits64]) ()
  | s ->
    let square = Square.of_string s in
    if (Option_u.is_none [@kind bits64]) square then fail_field "en passant square" s;
    square
;;

let castling_of_string s : Castling.t =
  match Castling.of_string s with
  | T #(Some, castling) -> castling
  | T #(None, _) ->
    (match fail_field "castling rights" s with
     | (_ : Nothing.t) -> .)
;;

let to_position s =
  try
    match String.split s ~on:' ' with
    | [ placement; side; rights; target; halfmove; fullmove ] ->
      Ok
        (Position.create_exn
           ~board:(to_board_exn placement)
           ~to_move:(parse_field "side to move" Piece.Color.of_string side)
           ~castling:(castling_of_string rights)
           ~en_passant:(en_passant_of_string target)
           ~halfmove_clock:(parse_field "halfmove clock" Int.of_string_opt halfmove)
           ~fullmove_number:(parse_field "fullmove number" Int.of_string_opt fullmove))
    | fields -> fail [%string "expected six fields, got %{List.length fields#Int}"]
  with
  | Failure message -> Error message
;;

let to_position_exn s =
  match to_position s with
  | Ok position -> position
  | Error message -> failwith message
;;
