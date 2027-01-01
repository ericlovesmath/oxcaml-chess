open Core
open Unboxed_datatypes

module Side = struct
  type t =
    | Kingside
    | Queenside
  [@@deriving enumerate, equal]
end

type t = Bitboard.t [@@deriving equal ~zero_alloc:strict]

let[@inline] home_rank : Piece.Color.t -> int = function
  | White -> 0
  | Black -> 7
;;

let rook_corner color (side : Side.t) =
  let file =
    match side with
    | Kingside -> 7
    | Queenside -> 0
  in
  Square.create ~rank:(home_rank color) ~file
;;

let none = Bitboard.empty

let all =
  let back_ranks = Bitboard.(rank_mask 0 lor rank_mask 7) in
  let rook_files = Bitboard.(file_mask 0 lor file_mask 7) in
  Bitboard.(back_ranks land rook_files)
;;

let mem t color side = Bitboard.mem t (rook_corner color side)
let add t color side = Bitboard.set t (rook_corner color side)
let revoke t squares = Bitboard.(t - squares)

let all_rights =
  List.concat_map Piece.Color.all ~f:(fun color ->
    List.map Side.all ~f:(fun side -> color, side))
;;

let to_char (color : Piece.Color.t) (side : Side.t) =
  let letter =
    match side with
    | Kingside -> 'k'
    | Queenside -> 'q'
  in
  match color with
  | White -> Char.uppercase letter
  | Black -> letter
;;

let to_string t =
  if Bitboard.is_empty t
  then "-"
  else
    all_rights
    |> List.filter_map ~f:(fun (color, side) ->
      if mem t color side then Some (to_char color side) else None)
    |> String.of_list
;;

let of_string s =
  let t =
    (List.fold [@kind value_or_null bits64])
      all_rights
      ~init:none
      ~f:(fun t (color, side) ->
        if String.mem s (to_char color side) then add t color side else t)
  in
  (Option_u.some_if [@kind bits64]) (String.equal (to_string t) s) t
;;
