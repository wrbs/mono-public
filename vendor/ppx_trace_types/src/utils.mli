open Base
open Import

val unsupported : loc:location -> string -> _

(** Combines a list into a binary tree, joining subtrees with [f]; [None] on an empty
    list. The tree is left-nested for lists of up to [balance_threshold] elements and
    balanced for longer ones, and is the tree [to_either] wraps against. The default
    [balance_threshold] is what the deriver uses; tests pass smaller ones. *)
val reduce : ?balance_threshold:int -> 'a list -> f:('a -> 'a -> 'a) -> 'a option

(** Useful for, for example, wrapping the rhs of the [f] passed to [Serializer.map] in
    serializing a variant, [to_either] wraps each expression of its input list in an
    appropriate [Either] pattern. The nesting matches the tree built by [reduce]. *)
val to_either : ?balance_threshold:int -> expression list -> expression list
