open Core
open Ox
open Chess_primitives
open Chess_rules
open Chess_engine
module Span = Time_ns.Span

type command =
  | Position of Position.t
  | Go of
      { max_depth : i64
      ; time : Span.t or_null
      }
  | Reply of string
  | Quit
  | Ignore

let apply_move position token =
  let illegal = Error [%string "illegal move %{token}"] in
  match Movegen.find position token with
  | T #(None, _) -> illegal
  | T #(Some, move) ->
    if Position.is_legal position move
    then Ok (Position.make_move position move)
    else illegal
;;

let parse_position tokens =
  let setup, rest = List.split_while tokens ~f:(String.( <> ) "moves") in
  let position =
    let%bind.Result start =
      match setup with
      | "startpos" :: _ -> Ok Position.start
      | "fen" :: fields -> Fen.to_position (String.concat ~sep:" " (List.take fields 6))
      | _ -> Error "expected startpos or fen"
    in
    match rest with
    | "moves" :: moves -> List.fold_result moves ~init:start ~f:apply_move
    | _ -> Ok start
  in
  match position with
  | Ok position -> Position position
  | Error reason -> Reply [%string "info string %{reason}"]
;;

(** The number after [name] *)
let rec find_int tokens name =
  match tokens with
  | key :: value :: _ when String.equal key name ->
    Or_null.of_option (Int.of_string_opt value)
  | _ :: rest -> find_int rest name
  | [] -> Null
;;

(** More than a real search reaches, but it has to end when there is nothing to search *)
let deepest = 128

let parse_go tokens ~(to_move : Piece.Color.t) =
  let find = find_int tokens in
  let clock, increment =
    match to_move with
    | White -> find "wtime", find "winc"
    | Black -> find "btime", find "binc"
  in
  let time_ms =
    match find "movetime" with
    | This _ as exact -> exact
    | Null ->
      (* Usual starting point, from https://chessprogramming.org/Time_Management *)
      let increment = Or_null.value increment ~default:0 in
      Or_null.map clock ~f:(fun clock ->
        Int.min ((clock / 20) + (increment / 2)) (clock / 2))
  in
  let max_depth =
    match find "depth" with
    | This depth -> Int.clamp_exn depth ~min:1 ~max:deepest
    | Null ->
      (* TODO: Replace when [stop] is implemented *)
      if Or_null.is_null time_ms then 4 else deepest
  in
  Go { max_depth = I64.of_int max_depth; time = Or_null.map time_ms ~f:Span.of_int_ms }
;;

let parse line ~position =
  match
    String.split_on_chars line ~on:[ ' '; '\t' ]
    |> List.filter ~f:(Fn.non String.is_empty)
  with
  | [ "uci" ] -> Reply "id name OxCaml Chess\nid author Eric Lee\nuciok"
  | [ "isready" ] -> Reply "readyok"
  | [ "ucinewgame" ] -> Position Position.start
  | "position" :: tokens -> parse_position tokens
  | "go" :: tokens -> parse_go tokens ~to_move:(Position.to_move position)
  | [ "disp" ] -> Reply (String.strip (Position.to_string position))
  | [ "quit" ] -> Quit
  | _ -> Ignore
;;

(* TODO: A forced mate should be [score mate <moves>] *)
let go_reply #{ Search.score; move; nodes } ~depth =
  let best =
    match move with
    | T #(None, _) -> "0000"
    | T #(Some, move) -> Move.to_string move
  in
  [%string
    "info depth %{depth#I64} score cp %{score#I64} nodes %{nodes#I64}\nbestmove %{best}"]
;;
