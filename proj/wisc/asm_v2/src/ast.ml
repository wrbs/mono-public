open! Core

module Register = struct
  type t = T of string [@@unboxed] [@@deriving compare, equal, hash]

  let to_string (T s) = "%" ^ s

  let of_string s =
    match String.chop_prefix s ~prefix:"%" with
    | None | Some "" ->
      raise_s
        [%message "Register.of_string: invalid register, must start with %" (s : string)]
    | Some inner -> T inner
  ;;

  include functor Sexpable.Of_stringable
  include functor Comparable.Make
  include functor Hashable.Make
end

module Label = struct
  module Name = struct
    type t = string [@@deriving string, compare, equal, hash]

    include functor Sexpable.Of_stringable
    include functor Comparable.Make
    include functor Hashable.Make
  end

  module Dir = struct
    type t =
      | Forwards
      | Backwards
    [@@deriving sexp_of]
  end

  module Ref = struct
    type t =
      | Global of Name.t
      | Local of int * Dir.t
    [@@deriving sexp_of]
  end

  module Def = struct
    type t =
      | Global of Name.t
      | Local of int
    [@@deriving sexp_of]
  end
end

module Expr = struct
  module Bin_op = struct
    type t =
      | Mul [@rename "*"]
      | Div [@rename "/"]
      | Rem [@rename "%"]
      | Add [@rename "+"]
      | Sub [@rename "-"]
      | Sll [@rename "<<"]
      | Sla [@rename "<<<"]
      | Srl [@ename ">>"]
      | And [@rename "&"]
      | Xor [@rename "^"]
      | Or [@rename "|"]
    [@@deriving sexp_of, string, enumerate]
  end

  module Unary_op = struct
    type t =
      | Not [@rename "~"]
      | Neg [@rename "-"]
    [@@deriving sexp_of, string, enumerate]
  end

  type t' =
    | Constant of int
    | Label of Label.Ref.t
    | Binary of Bin_op.t Loc.t * t * t
    | Unary of Unary_op.t Loc.t * t

  and t = t' Loc.t [@@deriving sexp_of]
end

module Operand = struct
  type t' =
    | Expr of Expr.t'
    | Register of Register.t
  [@@deriving sexp_of]

  type t = t' Loc.t [@@deriving sexp_of]
end

module Opcode = struct
  type t = string [@@deriving string, compare, equal, hash]

  include functor Sexpable.Of_stringable
  include functor Comparable.Make
  include functor Hashable.Make
end

module Statement = struct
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
