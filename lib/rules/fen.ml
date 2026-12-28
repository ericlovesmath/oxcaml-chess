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

(* The piece-placement field alone, for board-level round trips *)
let placement fen = String.take_while fen ~f:(Fn.non Char.is_whitespace)
let startpos = placement Test_positions.startpos
let kiwipete = placement Test_positions.kiwipete
let endgame = placement Test_positions.endgame

let%expect_test "FEN and board" =
  List.iter [ startpos; kiwipete; endgame ] ~f:(fun fen ->
    print_endline (Board.to_string (to_board_exn fen));
    print_endline fen;
    print_endline "");
  [%expect
    {|
    8 r n b q k b n r
    7 p p p p p p p p
    6 . . . . . . . .
    5 . . . . . . . .
    4 . . . . . . . .
    3 . . . . . . . .
    2 P P P P P P P P
    1 R N B Q K B N R
      a b c d e f g h

    rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR

    8 r . . . k . . r
    7 p . p p q p b .
    6 b n . . p n p .
    5 . . . P N . . .
    4 . p . . P . . .
    3 . . N . . Q . p
    2 P P P B B P P P
    1 R . . . K . . R
      a b c d e f g h

    r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R

    8 . . . . . . . .
    7 . . p . . . . .
    6 . . . p . . . .
    5 K P . . . . . r
    4 . R . . . p . k
    3 . . . . . . . .
    2 . . . . P . P .
    1 . . . . . . . .
      a b c d e f g h

    8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8
    |}]
;;

let%expect_test "round trip tests" =
  List.map [ startpos; kiwipete; endgame; "8/8/8/8/8/8/8/8" ] ~f:(fun fen ->
    [%sexp
      { fen : string
      ; round_trips = (String.equal fen (of_board (to_board_exn fen)) : bool)
      }])
  |> Expectable.print;
  [%expect
    {|
    ┌─────────────────────────────────────────────────────────┬─────────────┐
    │ fen                                                     │ round_trips │
    ├─────────────────────────────────────────────────────────┼─────────────┤
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR             │ true        │
    │ r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R │ true        │
    │ 8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8                         │ true        │
    │ 8/8/8/8/8/8/8/8                                         │ true        │
    └─────────────────────────────────────────────────────────┴─────────────┘
    |}]
;;

let%expect_test "malformed FEN tests" =
  List.map
    [ "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP"
    ; "8/8/8/8/8/8/8/8/8"
    ; "rnbqkbnr/ppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR"
    ; "rnbqkbnrb/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR"
    ; "rnbqkbnr/pppppppp/08/8/8/8/PPPPPPPP/RNBQKBNR"
    ; "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNX"
    ; ""
    ]
    ~f:(fun fen ->
      let result =
        try [%string "accepted %{of_board (to_board_exn fen)}"] with
        | Failure msg -> msg
      in
      [%sexp { fen : string; result : string }])
  |> Expectable.print;
  [%expect
    {|
    ┌──────────────────────────────────────────────┬─────────────────────────────────────────┐
    │ fen                                          │ result                                  │
    ├──────────────────────────────────────────────┼─────────────────────────────────────────┤
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP           │ Fen: expected eight ranks, got 7        │
    │ 8/8/8/8/8/8/8/8/8                            │ Fen: expected eight ranks, got 9        │
    │ rnbqkbnr/ppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR   │ Fen: rank 7 has 7 files                 │
    │ rnbqkbnrb/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR │ Fen: rank 8 has 9 files                 │
    │ rnbqkbnr/pppppppp/08/8/8/8/PPPPPPPP/RNBQKBNR │ Fen: a run of empty squares cannot be 0 │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNX  │ Fen: 'X' is not a piece letter          │
    │                                              │ Fen: expected eight ranks, got 1        │
    └──────────────────────────────────────────────┴─────────────────────────────────────────┘
    |}]
;;

let%expect_test "FEN of starting position" =
  print_endline (of_position Position.start);
  let matches =
    String.equal (of_position Position.start) [%string "%{startpos} w KQkq - 0 1"]
  in
  print_endline [%string "matches start: %{matches#Bool}"];
  [%expect
    {|
    rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1
    matches start: true
    |}]
;;

let%expect_test "invalid records" =
  let of_startpos fields = [%string "%{startpos} %{fields}"] in
  List.map
    (List.map
       ~f:of_startpos
       [ "w KQkq - 0"
       ; "w KQkq - 0 1 x"
       ; "x KQkq - 0 1"
       ; "w KQkqx - 0 1"
       ; "w KQkq e9 0 1"
       ; "w KQkq - x 1"
       ; "w KQkq - 0 x"
       ]
     @ [ "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP w KQkq - 0 1"
       ; "4k3/8/8/8/8/8/8/4K3 w KQkq - 0 1"
       ; "4k3/8/8/4R3/8/8/8/4K3 w - - 0 1"
       ])
    ~f:(fun fen ->
      let result =
        match to_position fen with
        | Ok _ -> "Accepted"
        | Error msg -> msg
      in
      [%sexp { fen : string; result : string }])
  |> Expectable.print;
  [%expect
    {|
    ┌────────────────────────────────────────────────────────────┬───────────────────────────────────────────────────────────┐
    │ fen                                                        │ result                                                    │
    ├────────────────────────────────────────────────────────────┼───────────────────────────────────────────────────────────┤
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0     │ Fen: expected six fields, got 5                           │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1 x │ Fen: expected six fields, got 7                           │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR x KQkq - 0 1   │ Fen: bad side to move "x"                                 │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkqx - 0 1  │ Fen: bad castling rights "KQkqx"                          │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq e9 0 1  │ Fen: bad en passant square "e9"                           │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - x 1   │ Fen: bad halfmove clock "x"                               │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 x   │ Fen: bad fullmove number "x"                              │
    │ rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP w KQkq - 0 1            │ Fen: expected eight ranks, got 7                          │
    │ 4k3/8/8/8/8/8/8/4K3 w KQkq - 0 1                           │ Position: castling right K needs R on h1                  │
    │ 4k3/8/8/4R3/8/8/8/4K3 w - - 0 1                            │ Position: the side that just moved left its king in check │
    └────────────────────────────────────────────────────────────┴───────────────────────────────────────────────────────────┘
    |}]
;;
