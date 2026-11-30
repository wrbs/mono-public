open Core

let rec remove_nested_of_sexp_errors = function
  | Sexp.Of_sexp_error ((Sexp.Of_sexp_error _ as exn), _) ->
    remove_nested_of_sexp_errors exn
  | exn -> raise exn
;;

let create (type a) ~sexp_of_sexpable ~sexpable_of_sexp ~of_sexpable ~to_sexpable =
  (module struct
    type t = a

    let t_of_sexp sexp =
      let s = sexpable_of_sexp sexp in
      try of_sexpable s with
      | exn ->
        Sexplib0.Sexp_conv.of_sexp_error_exn exn sexp |> remove_nested_of_sexp_errors
    ;;

    let sexp_of_t t = sexp_of_sexpable (to_sexpable t)
  end : Sexpable.S
    with type t = a)
;;

module%template.portable
  [@modality p]
  Make
    (M : sig
       type t

       include Sexpable.S with type t := t
     end)
    (N : sig
       type t

       val to_sexpable : t -> M.t
       val of_sexpable : M.t -> t
     end) : Sexpable.S with type t := N.t = struct
  include Sexpable.Of_sexpable [@modality p] (M) (N)

  let t_of_sexp sexp =
    try t_of_sexp sexp with
    | exn -> remove_nested_of_sexp_errors exn
  ;;
end
