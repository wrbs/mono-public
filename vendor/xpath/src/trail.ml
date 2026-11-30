open! Core

module Specifier = struct
  type t =
    | Default_namespace
    | Prefixed_namespace of string
    | Attribute of int
    | Element_child of int
  [@@deriving sexp_of, compare ~localize]

  include Comparable.Make_plain (struct
      type nonrec t = t [@@deriving sexp_of, compare ~localize]
    end)
end

(* The parents of the node in reverse order *)
type t = (Specifier.t * Node.t) list [@@deriving sexp_of]

let compare (a @ local) (b @ local) =
  let local_ a = (List.rev [@alloc stack]) a in
  let local_ b = (List.rev [@alloc stack]) b in
  List.compare__local
    (fun (local_ (a, _)) (local_ (b, _)) -> (Specifier.compare [@mode local]) a b)
    a
    b [@nontail]
;;

let%template[@mode local] compare = [%eta2 compare]

include Comparable.Make_plain (struct
    type nonrec t = t [@@deriving sexp_of, compare ~localize]
  end)
