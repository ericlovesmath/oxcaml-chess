open Core
open Ox
open Unboxed_datatypes
open Chess_primitives
open Chess_rules

type report =
  #{ score : i64
   ; move : (Move.t Option_u.t[@kind bits64])
   ; nodes : i64
   }

(** How deep a [go] searches when the GUI did not ask for a depth *)
let default_depth = 4

let max_depth = 128

module Command = struct
  type t =
    | Uci
    | Is_ready
    | New_game
    | Set_position of
        { start : (Position.t, string) Result.t
        ; moves : string list
        }
    | Go of { depth : int }
    | Display (* Custom command to dump debug information *)
    | Quit
    | Ignored

  (* TODO: [go] ignores anything aside from depth *)
  let rec parse_depth = function
    | "depth" :: depth :: _ ->
      (match Int.of_string_opt depth with
       | Some depth -> Int.clamp_exn depth ~min:1 ~max:max_depth
       | None -> default_depth)
    | _ :: rest -> parse_depth rest
    | [] -> default_depth
  ;;

  let parse_position tokens =
    let setup, moves = List.split_while tokens ~f:(Fn.non (String.equal "moves")) in
    let moves = List.drop moves 1 in
    match setup with
    | "startpos" :: _ -> Set_position { start = Ok Position.start; moves }
    | "fen" :: fields ->
      let fen = String.concat ~sep:" " (List.take fields 6) in
      Set_position { start = Fen.to_position fen; moves }
    | _ -> Ignored
  ;;

  let parse line =
    match
      line
      |> String.split_on_chars ~on:[ ' '; '\t' ]
      |> List.filter ~f:(Fn.non String.is_empty)
    with
    | [ "uci" ] -> Uci
    | [ "isready" ] -> Is_ready
    | [ "ucinewgame" ] -> New_game
    | [ "disp" ] -> Display
    | [ "quit" ] -> Quit
    | "go" :: tokens -> Go { depth = parse_depth tokens }
    | "position" :: tokens -> parse_position tokens
    | _ -> Ignored
  ;;
end

let rec apply position moves =
  match moves with
  | [] -> Ok position
  | token :: rest ->
    (match Movegen.find position token with
     | T #(None, _) -> Error [%string "unrecognised move %{token}"]
     | T #(Some, move) ->
       if Position.is_legal position move
       then apply (Position.make_move position move) rest
       else Error [%string "illegal move %{token}"])
;;

let play start moves =
  match start with
  | Ok position -> apply position moves
  | Error message -> Error [%string "bad fen: %{message}"]
;;

(* TODO: A forced mate should report [score mate <moves>] *)
let go ~choose ~depth position =
  let #{ score; move; nodes } = choose position ~depth in
  let best =
    match move with
    | T #(None, _) -> "0000"
    | T #(Some, move) -> Move.to_string move
  in
  [ [%string "info depth %{depth#Int} score cp %{score#I64} nodes %{nodes#I64}"]
  ; [%string "bestmove %{best}"]
  ]
;;

type outcome =
  | Stop
  | Continue of Position.t * string list

let respond ~choose position command =
  match (command : Command.t) with
  | Quit -> Stop
  | Ignored -> Continue (position, [])
  | Uci -> Continue (position, [ "id name OxCaml Chess"; "id author Eric Lee"; "uciok" ])
  | Is_ready -> Continue (position, [ "readyok" ])
  | New_game -> Continue (Position.start, [])
  | Display -> Continue (position, String.split_lines (Position.to_string position))
  | Go { depth } -> Continue (position, go ~choose ~depth position)
  | Set_position { start; moves } ->
    (match play start moves with
     | Ok position -> Continue (position, [])
     | Error message -> Continue (position, [ [%string "info string %{message}"] ]))
;;

let rec loop ~read_line ~write_line ~choose position =
  match read_line () with
  | None -> ()
  | Some line ->
    (match respond ~choose position (Command.parse line) with
     | Stop -> ()
     | Continue (position, output) ->
       List.iter output ~f:write_line;
       loop ~read_line ~write_line ~choose position)
;;

let run ~read_line ~write_line ~choose =
  loop ~read_line ~write_line ~choose Position.start
;;

module For_testing = struct
  let choose (_position @ local) ~depth:_ =
    #{ score = #0L
     ; move =
         (Option_u.some [@kind bits64])
           (Move.quiet
              ~moved:Pawn
              ~from:(Square.of_string_exn "a1")
              ~to_:(Square.of_string_exn "a1"))
     ; nodes = #0L
     }
  ;;

  let simulate inputs =
    let remaining = ref inputs in
    let read_line () =
      match !remaining with
      | [] -> None
      | line :: rest ->
        remaining := rest;
        print_endline [%string "> %{line}"];
        Some line
    in
    let write_line line = print_endline [%string "< %{line}"] in
    run ~read_line ~write_line ~choose
  ;;
end

let%expect_test "basic simulation" =
  For_testing.simulate
    [ "uci"; "isready"; "position startpos moves e2e4 e7e5"; "disp"; "go"; "quit" ];
  [%expect
    {|
    > uci
    < id name OxCaml Chess
    < id author Eric Lee
    < uciok
    > isready
    < readyok
    > position startpos moves e2e4 e7e5
    > disp
    < 8 r n b q k b n r   White to move
    < 7 p p p p . p p p   castling KQkq
    < 6 . . . . . . . .   en passant e6
    < 5 . . . . p . . .   halfmove 0
    < 4 . . . . P . . .   fullmove 2
    < 3 . . . . . . . .
    < 2 P P P P . P P P
    < 1 R N B Q K B N R
    <   a b c d e f g h
    > go
    < info depth 4 score cp 0 nodes 0
    < bestmove a1a1
    > quit
    |}]
;;

let%expect_test "bad inputs" =
  For_testing.simulate
    [ "position startpos moves e2e4"
    ; "position fen not a valid fen at all"
    ; "position fen 8/8/8/8/8/8/8/8 w"
    ; "position startpos moves e2e5"
    ; "setoption name Hash value 64"
    ; "stop"
    ; "kwyjibo"
    ; ""
    ; "go"
    ];
  [%expect
    {|
    > position startpos moves e2e4
    > position fen not a valid fen at all
    < info string bad fen: Fen: bad fullmove number "all"
    > position fen 8/8/8/8/8/8/8/8 w
    < info string bad fen: Fen: expected six fields, got 2
    > position startpos moves e2e5
    < info string unrecognised move e2e5
    > setoption name Hash value 64
    > stop
    > kwyjibo
    >
    > go
    < info depth 4 score cp 0 nodes 0
    < bestmove a1a1
    |}]
;;

let%expect_test "a move that ignores a check is rejected" =
  For_testing.simulate [ "position startpos moves e2e4 f7f6 d1h5 a7a6"; "go" ];
  [%expect
    {|
    > position startpos moves e2e4 f7f6 d1h5 a7a6
    < info string illegal move a7a6
    > go
    < info depth 4 score cp 0 nodes 0
    < bestmove a1a1
    |}]
;;

let%expect_test "go depth test" =
  For_testing.simulate
    [ "go"
    ; "go depth 6"
    ; "go depth 1000"
    ; "go wtime 300000 winc 100 depth 2"
    ; "go depth banana"
    ];
  [%expect
    {|
    > go
    < info depth 4 score cp 0 nodes 0
    < bestmove a1a1
    > go depth 6
    < info depth 6 score cp 0 nodes 0
    < bestmove a1a1
    > go depth 1000
    < info depth 128 score cp 0 nodes 0
    < bestmove a1a1
    > go wtime 300000 winc 100 depth 2
    < info depth 2 score cp 0 nodes 0
    < bestmove a1a1
    > go depth banana
    < info depth 4 score cp 0 nodes 0
    < bestmove a1a1
    |}]
;;

let%expect_test "ucinewgame resets" =
  For_testing.simulate [ "position startpos moves e2e4 e7e5 g1f3"; "ucinewgame"; "disp" ];
  [%expect
    {|
    > position startpos moves e2e4 e7e5 g1f3
    > ucinewgame
    > disp
    < 8 r n b q k b n r   White to move
    < 7 p p p p p p p p   castling KQkq
    < 6 . . . . . . . .   en passant -
    < 5 . . . . . . . .   halfmove 0
    < 4 . . . . . . . .   fullmove 1
    < 3 . . . . . . . .
    < 2 P P P P P P P P
    < 1 R N B Q K B N R
    <   a b c d e f g h
    |}]
;;
