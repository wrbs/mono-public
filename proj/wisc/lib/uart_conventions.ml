open! Core

let baud = 2_000_000
let escape_char = '\x2e'
let escaped_escape = 'e'
let reset_char = 'R'
let log_char = 'l'

module Command_char = struct
  type t =
    | Write
    | Dump
    | Run
    | Break
    | Step
    | Trace
  [@@deriving enumerate]

  let to_char = function
    | Write -> 'w'
    | Dump -> 'd'
    | Run -> 'r'
    | Break -> 'b'
    | Step -> 's'
    | Trace -> 't'
  ;;
end
