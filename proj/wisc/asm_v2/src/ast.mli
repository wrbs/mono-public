open! Core

module Register : sig
  type t [@@deriving string, sexp]

  include Comparable.S with type t := t
  include Hashable.S with type t := t
end

module Label : sig
  module Name : sig
    type t [@@deriving string, sexp]

    include Comparable.S with type t := t
    include Hashable.S with type t := t
  end

  module Dir : sig
    type t =
      | Forwards
      | Backwards
    [@@deriving sexp_of]
  end

  module Ref : sig
    type t =
      | Global of Name.t
      | Local of int * Dir.t
    [@@deriving sexp_of]
  end

  module Def : sig
    type t =
      | Global of Name.t
      | Local of int
    [@@deriving sexp_of]
  end
end

module Expr : sig
  module Bin_op : sig
    type t =
      | Mul
      | Div
      | Rem
      | Add
      | Sub
      | Sll
      | Sla
      | Srl
      | And
      | Xor
      | Or
    [@@deriving sexp_of, string, enumerate]
  end

  module Unary_op : sig
    type t =
      | Not
      | Neg
    [@@deriving sexp_of, string, enumerate]
  end

  type t' =
    | Constant of int
    | Label of Label.Ref.t
    | Binary of Bin_op.t Loc.t * t * t
    | Unary of Unary_op.t Loc.t * t

  and t = t' Loc.t [@@deriving sexp_of]
end

module Operand : sig
  type t' =
    | Expr of Expr.t'
    | Register of Register.t
  [@@deriving sexp_of]

  type t = t' Loc.t [@@deriving sexp_of]
end

module Opcode : sig
  type t [@@deriving string, sexp]

  include Comparable.S with type t := t
  include Hashable.S with type t := t
end

module Statement : sig
  type t' =
    | Label_def of Label.Def.t
    | Instruction of
        { opcode : Opcode.t Loc.t
        ; operands : Operand.t list
        }
  [@@deriving sexp_of]

  type t = t' Loc.t [@@deriving sexp_of]
end

type t = { statements : Statement.t iarray } [@@deriving sexp_of]
