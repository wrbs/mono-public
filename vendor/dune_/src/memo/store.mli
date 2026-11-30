open Stdune

type ('a, 'b) t

val make : (module Store_intf.S with type key = 'a) -> ('a, 'b) t
val set : ('a, 'b) t -> 'a -> 'b -> unit
val clear : ('a, 'b) t -> unit
val find : ('a, 'b) t -> 'a -> 'b option
val iter : ('a, 'b) t -> f:('b -> unit) -> unit
val of_table : ('a, 'b) Table.t -> ('a, 'b) t

(** Entries live only as long as [anchor key] (a heap block) is reachable
    from outside the store. For keys holding values that are recreated, rather
    than reused, when the build is reloaded (rules, super contexts): stale
    entries are dropped instead of accumulating forever. *)
val anchored : (module Table.Key with type t = 'a) -> anchor:('a -> Obj.t) -> ('a, 'b) t
