@@ portable

open! Base

type t : void mod everything = unit#
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

val box : t -> unit [@@zero_alloc]
external unbox : unit -> t = "%unbox_unit"
