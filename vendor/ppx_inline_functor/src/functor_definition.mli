open! Base
open Ppxlib

(** ['a] allows us to store auxiliary data next to each parameter. We use this slot to
    store types that need to be "threaded" and re-exposed through the signature
    constraining each parameter (see [collect_threaded_types] below), but we compute these
    types in a second pass after we have finished parsing everything (for legibility). *)
type 'a t =
  { stri : structure_item
  ; params : (param_name:label * param_type:module_type * aux:'a) list
  ; output : output_str:structure * output_ty:module_type option
  }

val parse_one : structure_item -> (string * unit t) option

(** Populates each parameter in the functor with the set of types from that parameter that
    are referenced "externally," either in the signatures of subsequent parameters to the
    functor or in the return signature of the functor. The reason we need to keep track of
    these types is that we naively want to expand something like

    {[
      module F (M : S) : T with type t := M.t = struct
        include M
      end

      module A = F (B)
    ]}

    roughly into

    {[
      module M : S = B

      module A : T with type t := M.t = struct
        include M
      end
    ]}

    But by restricting [M : S] we forget that [M.t = B.t]. So, we collect all these types
    so that we can annotate the constraint with an additional

    {[
      module M : S with type t = B.t = B

      module A : T with type t := M.t = struct
        include M
      end
    ]} *)
val collect_threaded_types : unit t -> (ident_parts:string list * arity:int) list t
