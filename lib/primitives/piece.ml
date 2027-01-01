open Core

module Color = struct
  type t =
    | White
    | Black
  [@@deriving enumerate, equal ~zero_alloc:strict]

  let flip = function
    | White -> Black
    | Black -> White
  ;;

  let to_string = function
    | White -> "w"
    | Black -> "b"
  ;;

  let of_string = function
    | "w" -> Some White
    | "b" -> Some Black
    | _ -> None
  ;;
end

module Kind = struct
  type t =
    | Pawn
    | Knight
    | Bishop
    | Rook
    | Queen
    | King
  [@@deriving enumerate, equal ~zero_alloc:strict]

  let to_char = function
    | Pawn -> 'p'
    | Knight -> 'n'
    | Bishop -> 'b'
    | Rook -> 'r'
    | Queen -> 'q'
    | King -> 'k'
  ;;

  let to_index = function
    | Pawn -> #0L
    | Knight -> #1L
    | Bishop -> #2L
    | Rook -> #3L
    | Queen -> #4L
    | King -> #5L
  ;;

  let value = function
    | Pawn -> #100L
    | Knight -> #300L
    | Bishop -> #330L
    | Rook -> #500L
    | Queen -> #900L
    | King -> #2000L (* The two kings cancel so the value is arbitrarily large *)
  ;;

  let by_index = Iarray.of_list all

  let[@inline] unsafe_of_index index =
    Iarray.unsafe_get by_index (Ox.I64.to_int_trunc index)
  ;;

  let of_char c =
    let c = Char.lowercase c in
    List.find all ~f:(fun kind -> Char.equal (to_char kind) c)
  ;;
end

type t =
  #{ color : Color.t
   ; kind : Kind.t
   }

let to_char t =
  let letter = Kind.to_char t.#kind in
  match t.#color with
  | White -> Char.uppercase letter
  | Black -> letter
;;
