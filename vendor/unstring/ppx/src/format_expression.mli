open! Base
open! Ppxlib

(** The format-expression language used to construct an Unstring parser.
    {v
    F ::= A | F A
    A ::= string literal | _ | positive integer | identifier
      | [%plain F] | [%pcre F ~flags] | [%embed expression]
    v}

    Juxtaposition concatenates atoms. Holes may be written inside plain strings with
    ["%{...}"] or as atoms: [_] for the only positional hole, positive integers for
    positional holes numbered from 1, and identifiers for named holes. Named and numbered
    holes must each occur exactly once. [_] may be used when there is exactly one
    positional hole, even if named holes are also present.

    String literals are plain by default. [[%pcre ...]] interprets strings in its body as
    PCRE patterns, while [[%plain ...]] switches a nested body back to plain literals.
    Only plain strings recognize ["%{...}"] interpolation; ["%%"] produces a literal
    ["%"].

    A PCRE scope accepts [~dotall] and [~caseless]. Its flags apply to unannotated strings
    in that scope. A nested PCRE scope uses only its own flags rather than inheriting
    those of its enclosing scope.

    [[%embed ...]] embeds an arbitrary expression of type [unit Unstring.t]. The embedded
    parser consumes input but does not introduce a hole. *)

type t

val ast_pattern
  :  default:[ `Plain | `Pcre ]
  -> unit
  -> (expression, t -> 'a, 'a) Ast_pattern.t

val parse : t -> Ir.Hole_key.t Ir.Format.t
