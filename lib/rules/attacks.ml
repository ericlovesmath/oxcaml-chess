open Ox
open Chess_primitives
module B = Bitboard
open B.Direction

let[@inline] knight square = Tables.knight square
let[@inline] king square = Tables.king square

let[@inline] pawn (color : Piece.Color.t) pawns =
  match color with
  | White -> B.(shift pawns North_east lor shift pawns North_west)
  | Black -> B.(shift pawns South_east lor shift pawns South_west)
;;

(** Ray attacks (ray to the edge minus the ray behind the first blocker) *)
let[@inline] slide ~occupancy ~direction square =
  let ray = Tables.ray square direction in
  let blockers = B.(ray land occupancy) in
  if B.is_empty blockers
  then ray
  else (
    let first =
      if I64.O.(B.Direction.delta direction > #0L)
      then B.lowest_square blockers
      else B.highest_square blockers
    in
    B.(ray - Tables.ray first direction))
;;

let bishop ~occupancy square =
  let[@inline] slide direction = slide ~occupancy ~direction square in
  B.(slide North_east lor slide South_east lor slide South_west lor slide North_west)
;;

let rook ~occupancy square =
  let[@inline] slide direction = slide ~occupancy ~direction square in
  B.(slide North lor slide East lor slide South lor slide West)
;;

let queen ~occupancy square = B.(bishop ~occupancy square lor rook ~occupancy square)
