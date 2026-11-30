open! Core
open Ints

module Op : sig
  type arith =
    [ `ADD
    | `SUB
    | `MUL
    | `SLU
    | `SLT
    | `AND
    | `BOR
    | `XOR
    | `SHR
    | `SHL
    | `ASR
    ]
  [@@deriving compare, equal, enumerate, string, quickcheck ~generator, sexp]

  type branch =
    [ `BGZ
    | `BEZ
    ]
  [@@deriving compare, equal, enumerate, string, quickcheck ~generator, sexp]

  type jump =
    [ `JLR
    | `JAL
    ]
  [@@deriving compare, equal, enumerate, string, quickcheck ~generator, sexp]

  type t =
    [ arith
    | `LDA
    | `STO
    | branch
    | jump
    ]
  [@@deriving compare, equal, enumerate, string, quickcheck ~generator, sexp]
end

module Opcode : sig
  type t =
    [ Op.arith
    | `LDA
    | `STO
    | `BRANCH
    | Op.jump
    ]
  [@@deriving compare, equal, enumerate, sexp]

  val of_op : Op.t -> t
  val to_int : t -> int
  val of_int : int -> t option
end

type t =
  | Arith of
      { op : Op.arith
      ; rd : Register.t
      ; rs1 : Register.t
      ; rs2 : Register.t
      }
  | LDA of
      { rd : Register.t
      ; addr : Register.t
      ; offset : U4.t
      }
  | STO of
      { addr : Register.t
      ; rs : Register.t
      ; offset : U4.t
      }
  | Branch of
      { op : Op.branch
      ; rs : Register.t
      ; offset : I7.t
      }
  | Jump of
      { op : Op.jump
      ; rd : Register.t
      ; rs1 : Register.t
      ; rs2 : Register.t
      }
[@@deriving compare, equal, quickcheck ~generator, sexp]

val to_int : t -> int
