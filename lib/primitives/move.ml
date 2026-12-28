open Core
open Ox

type kind =
  | Normal
  | Double_push
  | En_passant
  | Castle
[@@deriving equal]

type t = i64

(* Bit layout: from 6 | to_ 6 | moved 3 | captured 3 | promotion 3 | kind 2 *)

let to_shift = 6
let moved_shift = 12
let captured_shift = 15
let promotion_shift = 18
let kind_shift = 21
let absent = 6

let index_of_move_kind = function
  | Normal -> 0
  | Double_push -> 1
  | En_passant -> 2
  | Castle -> 3
;;

let move_kind_of_index = function
  | 0 -> Normal
  | 1 -> Double_push
  | 2 -> En_passant
  | _ -> Castle
;;

(* Field Accessors *)

let field t shift ~mask = I64.O.((t lsr shift) land mask)
let from t = Square.unsafe_of_i64 (field t 0 ~mask:#0x3FL)
let to_ t = Square.unsafe_of_i64 (field t to_shift ~mask:#0x3FL)
let kind t = move_kind_of_index (I64.to_int_trunc (field t kind_shift ~mask:#0x3L))

(** The three bits at [shift], holds piece kind or [absent] *)
let kind_index t shift = I64.to_int_trunc (field t shift ~mask:#0x7L)

let moved t = Piece.Kind.unsafe_of_index (kind_index t moved_shift)

let kind_field t shift : Piece.Kind.t or_null =
  let index = kind_index t shift in
  if index = absent then Null else This (Piece.Kind.unsafe_of_index index)
;;

let captured t = kind_field t captured_shift
let promotion t = kind_field t promotion_shift

let captured_square t =
  match kind t with
  | En_passant -> Square.create ~rank:(Square.rank (from t)) ~file:(Square.file (to_ t))
  | Normal | Double_push | Castle -> to_ t
;;

(** Which way the king went on castle *)
let castle_side t : Castling.Side.t =
  if Square.file (to_ t) = 6 then Kingside else Queenside
;;

let castle_rook t =
  let rank = Square.rank (to_ t) in
  match castle_side t with
  | Kingside -> #(Square.create ~rank ~file:7, Square.create ~rank ~file:5)
  | Queenside -> #(Square.create ~rank ~file:0, Square.create ~rank ~file:3)
;;

(* [absent] where there is no piece *)
let[@inline] index_of_piece = function
  | Null -> absent
  | This kind -> Piece.Kind.to_index kind
;;

let[@inline] create ~from ~to_ ~moved ~captured ~promotion ~kind =
  let open I64.O in
  let[@inline] at shift index = I64.of_int index lsl shift in
  Square.to_i64 from
  lor (Square.to_i64 to_ lsl to_shift)
  lor at moved_shift (Piece.Kind.to_index moved)
  lor at captured_shift (index_of_piece captured)
  lor at promotion_shift (index_of_piece promotion)
  lor at kind_shift (index_of_move_kind kind)
;;

(* Constructors *)

let[@inline] quiet ~moved ~from ~to_ =
  create ~from ~to_ ~moved ~captured:Null ~promotion:Null ~kind:Normal
;;

let[@inline] capture ~moved ~captured ~from ~to_ =
  create ~from ~to_ ~moved ~captured:(This captured) ~promotion:Null ~kind:Normal
;;

let double_push ~from =
  let rank = if Square.rank from = 1 then 3 else 4 in
  let to_ = Square.create ~rank ~file:(Square.file from) in
  create ~from ~to_ ~moved:Pawn ~captured:Null ~promotion:Null ~kind:Double_push
;;

let en_passant ~from ~to_ =
  create ~from ~to_ ~moved:Pawn ~captured:(This Pawn) ~promotion:Null ~kind:En_passant
;;

let castle ~color ~(side : Castling.Side.t) =
  let rank = Castling.home_rank color in
  let to_file =
    match side with
    | Kingside -> 6
    | Queenside -> 2
  in
  create
    ~from:(Square.create ~rank ~file:4)
    ~to_:(Square.create ~rank ~file:to_file)
    ~moved:King
    ~captured:Null
    ~promotion:Null
    ~kind:Castle
;;

let promote ~to_kind ~captured ~from ~to_ =
  create ~from ~to_ ~moved:Pawn ~captured ~promotion:(This to_kind) ~kind:Normal
;;

let is_capture t = kind_index t captured_shift <> absent

let to_string t =
  let promotion =
    match promotion t with
    | Null -> ""
    | This kind -> String.of_char (Piece.Kind.to_char kind)
  in
  [%string "%{from t#Square}%{to_ t#Square}%{promotion}"]
;;

(* Standard algebraic notation *)
let san move =
  match kind move with
  | Castle ->
    (match castle_side move with
     | Kingside -> "O-O"
     | Queenside -> "O-O-O")
  | Normal | Double_push | En_passant ->
    let mover =
      match moved move with
      | Pawn ->
        if is_capture move then String.of_char (Square.file_char (from move)) else ""
      | kind -> String.of_char (Char.uppercase (Piece.Kind.to_char kind))
    in
    let promotion =
      match promotion move with
      | Null -> ""
      | This kind -> [%string "=%{Char.uppercase (Piece.Kind.to_char kind)#Char}"]
    in
    let takes = if is_capture move then "x" else "" in
    [%string "%{mover}%{takes}%{to_ move#Square}%{promotion}"]
;;

let diagram ~color (moves : (t List.t[@kind bits64])) =
  let symbol square =
    let at square_of =
      (List.filter [@kind bits64]) moves ~f:(fun move ->
        Square.equal (square_of move) square)
    in
    let victims =
      (List.filter [@kind bits64]) (at captured_square) ~f:(fun move ->
        equal_kind (kind move) En_passant)
    in
    match at from, at to_, victims with
    | move :: _, _, _ -> Piece.to_char #{ color; kind = moved move }
    | [], _ :: _, _ -> '*'
    | [], [], _ :: _ -> 'x'
    | [], [], [] -> '.'
  in
  Square.diagram ~f:symbol |> String.concat_lines
;;

let sq = Square.of_string_exn

let%expect_test "every constructor tested" =
  let row kind move =
    [%sexp { kind : string; san = (san move : string); uci = (to_string move : string) }]
  in
  [ row "quiet" (quiet ~moved:Knight ~from:(sq "g1") ~to_:(sq "f3"))
  ; row "capture" (capture ~moved:Knight ~captured:Pawn ~from:(sq "g1") ~to_:(sq "f3"))
  ; row "double_push" (double_push ~from:(sq "e2"))
  ; row "en_passant" (en_passant ~from:(sq "e5") ~to_:(sq "d6"))
  ; row "castle kingside" (castle ~color:White ~side:Kingside)
  ; row "castle queenside" (castle ~color:White ~side:Queenside)
  ; row "promote" (promote ~to_kind:Queen ~captured:Null ~from:(sq "a7") ~to_:(sq "a8"))
  ; row
      "promote capture"
      (promote ~to_kind:Queen ~captured:(This Rook) ~from:(sq "a7") ~to_:(sq "b8"))
  ]
  |> Expectable.print;
  [%expect
    {|
    ┌──────────────────┬────────┬───────┐
    │ kind             │ san    │ uci   │
    ├──────────────────┼────────┼───────┤
    │ quiet            │ Nf3    │ g1f3  │
    │ capture          │ Nxf3   │ g1f3  │
    │ double_push      │ e4     │ e2e4  │
    │ en_passant       │ exd6   │ e5d6  │
    │ castle kingside  │ O-O    │ e1g1  │
    │ castle queenside │ O-O-O  │ e1c1  │
    │ promote          │ a8=Q   │ a7a8q │
    │ promote capture  │ axb8=Q │ a7b8q │
    └──────────────────┴────────┴───────┘
    |}]
;;

let%expect_test "castle derives both squares" =
  print_endline
    (diagram
       ~color:White
       [ castle ~color:White ~side:Kingside
       ; castle ~color:White ~side:Queenside
       ; castle ~color:Black ~side:Kingside
       ; castle ~color:Black ~side:Queenside
       ]);
  [%expect
    {|
    8 . . * . K . * .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 . . * . K . * .
      a b c d e f g h
    |}]
;;

let%expect_test "double_push derives the destination" =
  print_endline
    (diagram
       ~color:White
       [ double_push ~from:(sq "a2")
       ; double_push ~from:(sq "e2")
       ; double_push ~from:(sq "h2")
       ; double_push ~from:(sq "b7")
       ; double_push ~from:(sq "g7")
       ]);
  [%expect
    {|
    8 . . . . . . . .
    7 . P . . . . P .
    6 . . . . . . . .
    5 . * . . . . * .
    4 * . . . * . . *
    3 . . . . . . . .
    2 P . . . P . . P
    1 . . . . . . . .
      a b c d e f g h
    |}]
;;

let%expect_test "en passant test" =
  print_endline (diagram ~color:White [ en_passant ~from:(sq "e5") ~to_:(sq "d6") ]);
  print_endline (diagram ~color:Black [ en_passant ~from:(sq "d4") ~to_:(sq "e3") ]);
  [%expect
    {|
    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . * . . . .
    5 . . . x P . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h

    8 . . . . . . . .
    7 . . . . . . . .
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . p x . . .
    3 . . . . * . . .
    2 . . . . . . . .
    1 . . . . . . . .
      a b c d e f g h
    |}]
;;
