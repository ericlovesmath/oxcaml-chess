(** The Universal Chess Interface *)

open Core
open Ox
open Chess_rules
open Chess_engine

type command =
  | Position of Position.t
  | Go of
      { max_depth : i64
      ; time : Time_ns.Span.t or_null
      }
  | Reply of string
  | Quit
  | Ignore

(** Takes current [position] *)
val parse : string -> position:Position.t -> command

(** The [info] and [bestmove] lines that answer a [go] *)
val go_reply : Search.result -> depth:i64 -> string
