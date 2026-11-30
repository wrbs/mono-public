@@ portable

open! Base

(** Returns:
    - [Ok result] if the prefix matches and the argument parsing succeeds.
    - [Error Null] if the prefix does not match.
    - [Error (This exn)] if the prefix matches but parse_argument raises, where [exn] is
      the caught exception. *)
val parse_nested
  : ('a : value_or_null).
  string
  -> prefix:string @ local
  -> prefix_case_insensitive:bool
  -> parse_argument:(string -> 'a) @ local once
  -> ('a, Exn.t or_null) Result.t

(** Same as [parse_nested], but skips prefix checking. *)
val parse_unprefixed_nested
  : ('a : value_or_null).
  string -> parse_argument:(string -> 'a) @ local once -> ('a, Exn.t or_null) Result.t

val raise_failed_to_parse
  : ('a : value_or_null).
  error_message:string
  -> value:string
  -> valid_options:string list or_null (** Valid options to list in the error *)
  -> nested_parse_failures:(string * Exn.t or_null) list
       (** The nested branches that failed to parse. Only the ones where the parsing of
           the argument raised will be shown, and Null is interpreted as a failure for a
           different reason, but or_null is accepted to simplify code generation. *)
  -> 'a
