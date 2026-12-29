open Core
open Ox
module I = I64

(* TODO: Use [u64] once it has a more fleshed out intf *)
type t = i64

let empty = #0L
let equal a b = I.equal a b
let is_empty t = equal t empty
let ( land ) a b = I.bit_and a b
let ( lor ) a b = I.bit_or a b
let ( lxor ) a b = I.bit_xor a b
let lnot t = I.bit_not t
let of_square sq = I.shift_left #1L (I.to_int_trunc (Square.to_i64 sq))
let mem t sq = not (is_empty (t land of_square sq))
let set t sq = t lor of_square sq
let count t = I.popcount t
let lowest_square t = Square.unsafe_of_i64 (I.ctz t)
let highest_square t = Square.unsafe_of_i64 I.O.(#63L - I.clz t)
let remove_lowest t = t land I.pred t
let rank_mask rank = I.shift_left #0xFFL (rank * 8)
let file_mask file = I.shift_left #0x0101010101010101L file

module Direction = struct
  type t =
    | North
    | South
    | East
    | West
    | North_east
    | North_west
    | South_east
    | South_west
  [@@deriving enumerate]

  let delta = function
    | North -> #8L
    | South -> -#8L
    | East -> #1L
    | West -> -#1L
    | North_east -> #9L
    | North_west -> #7L
    | South_east -> -#7L
    | South_west -> -#9L
  ;;

  let forward : Piece.Color.t -> t = function
    | White -> North
    | Black -> South
  ;;
end

(** The file a shift must not wrap into *)
let edge_mask (direction : Direction.t) =
  match direction with
  | North | South -> lnot empty
  | East | North_east | South_east -> lnot (file_mask 0)
  | West | North_west | South_west -> lnot (file_mask 7)
;;

let[@inline] shift t direction =
  let delta = I.to_int_trunc (Direction.delta direction) in
  let shifted =
    if delta > 0 then I.shift_left t delta else I.shift_right_logical t (-delta)
  in
  shifted land edge_mask direction
;;

let to_string t =
  Square.diagram ~f:(fun sq -> if mem t sq then 'x' else '.') |> String.concat_lines
;;

let ( - ) a b = a land lnot b
