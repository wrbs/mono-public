open! Base
open! Ox_kernel

[%%template
(** Interface for integer types that certainly fit in [i64] *)
module type Smaller_than_i64 = sig @@ portable
  type t : k mod everything
  [@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify]

  (** Generic [int] conversions *)

  val of_int_trunc : int -> t [@@zero_alloc]
  val of_int_exn : int -> t [@@zero_alloc]

  (** Generic [i64] conversions *)

  val of_i64_trunc : I64.t -> t [@@zero_alloc]
  val of_i64_exn : I64.t -> t [@@zero_alloc]
  val to_i64 : t -> I64.t [@@zero_alloc]

  (** Extrema *)

  val min_value : t
  val max_value : t
end
[@@kind k = (bits8, bits16, bits32, bits64, value)]

(** Interface for integers that certainly fit in [int] *)
module type Smaller_than_int = sig @@ portable
  include Smaller_than_i64 [@kind k]

  val to_int : t -> int [@@zero_alloc]
  val to_i64 : t -> I64.t [@@zero_alloc]
end
[@@kind k = (bits8, bits16)]]

(* Eta-expand [external]s so that they pass the ZA check *)

module I32 = struct
  include I32

  let of_int_trunc = [%eta1 I32.of_int_trunc]
  let of_i64_trunc = [%eta1 I32.of_i64_trunc]
  let to_i64 = [%eta1 I32.to_i64]
end

module U32 = struct
  include U32

  let of_int_trunc = [%eta1 U32.of_int_trunc]
  let of_i64_trunc = [%eta1 U32.of_i64_trunc]
  let to_i64 = [%eta1 U32.to_i64]
end

module I8 = struct
  include I8

  let of_int_trunc = [%eta1 I8.of_int_trunc]
  let of_i64_trunc = [%eta1 I8.of_i64_trunc]
  let to_int = [%eta1 I8.to_int]
  let to_i64 = [%eta1 I8.to_i64]
end

module U8 = struct
  include U8

  let of_int_trunc = [%eta1 U8.of_int_trunc]
  let of_i64_trunc = [%eta1 U8.of_i64_trunc]
  let to_int = [%eta1 U8.to_int]
  let to_i64 = [%eta1 U8.to_i64]
end

module I16 = struct
  include I16

  let of_int_trunc = [%eta1 I16.of_int_trunc]
  let of_i64_trunc = [%eta1 I16.of_i64_trunc]
  let to_int = [%eta1 I16.to_int]
  let to_i64 = [%eta1 I16.to_i64]
end

module U16 = struct
  include U16

  let of_int_trunc = [%eta1 U16.of_int_trunc]
  let of_i64_trunc = [%eta1 U16.of_i64_trunc]
  let to_int = [%eta1 U16.to_int]
  let to_i64 = [%eta1 U16.to_i64]
end

module _ : Smaller_than_i64 [@kind bits32] = I32
module _ : Smaller_than_i64 [@kind bits32] = U32
module _ : Smaller_than_int [@kind bits8] = I8
module _ : Smaller_than_int [@kind bits8] = U8
module _ : Smaller_than_int [@kind bits16] = I16
module _ : Smaller_than_int [@kind bits16] = U16

[%%template
[@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

(* Verify [Never_overflows] is a subset of [Operations] *)
module _ (X : Int_intf.Unsigned.Operations [@kind k]) : Int_intf.Unsigned.Never_overflows
[@kind k] =
  X

module _ (X : Int_intf.Signed.Operations [@kind k]) : Int_intf.Signed.Never_overflows
[@kind k] =
  X]
