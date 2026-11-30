@@ stateless

[%%template:
[@@@kind
  k
  = ( (value_or_null & bits64) & word
    , bits64 & word
    , base
    , value_or_null & base_or_null
    , bits16 )]

(** A boxed type for places where you need a type with layout [value]. *)
type ('a : k) t : immutable_data with 'a = Box of 'a [@@kind k] [@@deriving sexp_of]

[%%rederive.stateful:
  type nonrec ('a : k) t = ('a t[@kind k]) [@@deriving quickcheck] [@@kind k]]

type ('a : k) t := ('a t[@kind k])

[@@@mode p = (nonportable, portable), u = (aliased, unique), v = (read_write, read)]

(** [box unboxed] is the boxed version of [unboxed]. *)
val box : ('a : k). 'a @ l p u v -> 'a t @ l p u v
[@@zero_alloc_if_stack a]
[@@kind k]
[@@mode p = p, u = u, v = v]
[@@alloc a @ l = (heap @ global, stack @ local)]

(** [unbox boxed] is the unboxed version of [boxed]. *)
val unbox : ('a : k). 'a t @ l p u v -> 'a @ l p u v
[@@zero_alloc] [@@kind k] [@@mode l = (global, local), p = p, u = u, v = v]]
