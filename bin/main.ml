open Core
open Oxcaml_chess

let () = Uci_loop.run ~read_line:(fun () -> In_channel.input_line In_channel.stdin)
