@@ portable

(** An unboxed version of {!Base.Option} with a two-register layout *)
open Base

[%%template:
[@@@kind k_triple = (bits64 & bits64 & value_or_null)]

[@@@kind.default
  k
  = ( base_or_null
    , bits8
    , bits16
    , void
    , base_or_null & base_or_null
    , value_or_null & value_or_null & value_or_null
    , (value_or_null & base_or_null) & base_or_null
    , (_ : (_ : (value_or_null & bits64) & (value_or_null & bits64)))
    , (_ : (_ : base_or_null & (value_or_null & value_or_null)))
    , (_ : (_ : (value_or_null & base_or_null) & (value_or_null & value_or_null)))
    , (_ : (_ : bits64 & (bits64 & word)))
    , (value_or_null, float64, bits64, k_triple) & k_triple
    , (_ : (_ : (value_or_null & bits64) & ((value_or_null & bits64) & word))) )]

type ('a : k, 'b : k) tag =
  | None : ('a : k) ('b : k). (('a, 'b) tag[@kind k])
  | Some : ('a : k). (('a, 'a) tag[@kind k])

type ('a : k) t : (immediate & k) mod forkable immutable many stateless unyielding with 'a =
  | T : ('a : k) ('b : k). #((('a, 'b) tag[@kind k]) * 'b) -> ('a t[@kind k])
[@@unboxed] [@@unsafe_allow_any_mode_crossing] [@@deriving globalize, sexp ~stackify]
(* See [.ml] for why the [@@unsafe_allow_any_mode_crossing] is fine. *)

val some : ('a : k). 'a @ l v -> ('a t[@kind k]) @ l v
[@@mode l = (global, local), v = (read_write, write, read, immutable)]
[@@zero_alloc strict]

(** [some_if condition value] is [some value] if [condition] is true and [none ()]
    otherwise. It selects only the tag; [value] is retained as the unused payload of
    [None]. *)
val some_if : ('a : k). bool -> 'a @ l v -> ('a t[@kind k]) @ l v
[@@mode l = (global, local), v = (read_write, write, read, immutable)]
[@@zero_alloc strict]

val none : ('a : k). unit -> ('a t[@kind k]) [@@zero_alloc strict]
val is_none : ('a : k). ('a t[@kind k]) @ immutable local -> bool [@@zero_alloc strict]
val is_some : ('a : k). ('a t[@kind k]) @ immutable local -> bool [@@zero_alloc strict]

(* [globalize_mod_global] allows an ['a Option_u.t @ local] to cross [global] (with 'a)
   without allocating. This removes any payload [None] might have, as to not unsafely
   globalize any pointers. *)
val globalize_mod_global
  : ('a : k mod global).
  ('a t[@kind k]) @ local -> ('a t[@kind k]) @ global
[@@zero_alloc strict]

(* [unique_mod_aliased] allows an ['a Option_u.t] to cross [aliased] (with 'a). This
   removes any payload [None] might have, as it may not be unique. *)
val unique_mod_aliased
  : ('a : k mod aliased).
  ('a t[@kind k]) -> ('a t[@kind k]) @ aliased
[@@zero_alloc strict]]

[%%template:
[@@@kind.default k = base_or_null]
[@@@mode.default c = (uncontended, shared, contended)]

val box : ('a : k). ('a t[@kind k]) @ c -> ('a Option.t[@kind k]) @ c
val unbox : ('a : k). ('a Option.t[@kind k]) @ c -> ('a t[@kind k]) @ c]
