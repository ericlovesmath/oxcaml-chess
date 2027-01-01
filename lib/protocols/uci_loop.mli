(** Plays until [quit] or the end of the input *)
val run : read_line:(unit -> string option) -> unit
