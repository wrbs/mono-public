open! Core

module Problem : sig
  type t =
    | Syntax_error of
        { loc : Location.t
        ; expected : String.Set.t
        }
    | Unexpected_arg of
        { loc : Location.t
        ; opcode : Ast.Opcode.t Loc.t
        ; max_args : int
        }
    | Too_few_args of
        { loc : Location.t
        ; opcode : Ast.Opcode.t Loc.t
        ; expected_at_least : int
        ; provided : int
        }
    | Label_already_defined of
        { label : Ast.Label.Name.t Loc.t
        ; existing_definition : Location.t
        }
    | Opcode_not_found of Ast.Opcode.t Loc.t
  [@@deriving sexp_of]
end

type t = Problem.t Nonempty_list.t [@@deriving sexp_of]

val create : Problem.t -> t
val join : t -> t -> t
val pp : Formatter.t -> t -> unit
val pp_compact : Formatter.t -> t -> unit
