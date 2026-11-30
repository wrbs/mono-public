open! Base
open Ppxlib

type t = Longident.t [@@deriving hash]

(** Split an identifier that consists only of a "dotted" path into the first part (the
    "root") and the (possibly empty) remaining parts, e.g. [root <A.B.c>] is
    [Some ("A", ["B"; "c"])] and [root <A(B).c>] is [None]. *)
val root : t -> (string * string list) option

(** Combine a list of identifier parts into the "dotted" identifier, e.g.
    [concat_exn ["A"; "B"; "c"]] is [<A.B.c>]. Raises on an empty input *)
val concat_exn : string list -> t
