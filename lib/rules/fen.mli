(** Forsyth-Edwards Notation *)

val of_position : Position.t @ local -> string

(** Parses all six FEN fields, or describes why they are invalid *)
val to_position : string -> (Position.t, string) result

(** [to_position], raising [Failure] with the parse error instead *)
val to_position_exn : string -> Position.t
