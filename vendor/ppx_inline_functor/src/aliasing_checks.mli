open! Base
open Ppxlib

(** Checks for bugs that could result from shapes like:
    {[
      open struct
        module M = M
        module N = N
      end

      [%%inline_functor
      module F (N : S) = struct
        let foo x = M.foo N.x
      end

      module M = F (N) (* <=== Rebinds [M], shadowing it *)
      module N = F (N)
      (* ^=== Syntactically inlining [F] uses the shadowing [M] instead of the one that
         would have been lexically "captured" by real OCaml *)]
    ]} *)
val bound_application_shadows_free_variable
  :  _ Functor_definition.t list
  -> Functor_application.t list
  -> (unit, loc:Location.t * string) Result.t
