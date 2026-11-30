open! Ox_kernel

(** Tests N-bit integer checked operations by verifying that [Overflow] is raised in the
    appropriate cases and comparing to wrapping operations. *)

[%%template
[@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

module type Common_operations = sig
  type t : k mod everything [@@deriving equal, compare]

  val zero : t
  val one : t
  val max_value : t
  val min_value : t
  val add : t -> t -> t
  val succ : t -> t
  val sub : t -> t -> t
  val pred : t -> t
  val mul : t -> t -> t
  val div : t -> t -> t
  val rem : t -> t -> t

  module O : sig
    val ( <> ) : t -> t -> bool
    val ( < ) : t -> t -> bool
  end
end

module type Common = sig
  type t : k mod everything [@@deriving equal, quickcheck, sexp_of, compare]

  val zero : t

  module Wrapping : Common_operations [@kind k] with type t = t
  module Checked : Common_operations [@kind k] with type t = t
end]

module type%template S = sig
  [@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

  module Test_signed (M : Int_intf.Signed.S [@kind k]) : sig end
  module Test_unsigned (M : Int_intf.Unsigned.S [@kind k]) : sig end
end
