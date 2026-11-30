include Ppxlib
include Ast_builder.Default

(* [Base.Option.Let_syntax], which [Base_lite] does not provide *)
module Let_syntax = struct
  open! Ppx_helpers.Base_lite

  let return x = Some x
  let both = Option.both
  let map = Option.map

  let bind t ~f =
    match t with
    | None -> None
    | Some x -> f x
  ;;
end
