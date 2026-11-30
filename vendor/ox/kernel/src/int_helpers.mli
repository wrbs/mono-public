[%%template:
[@@@kind.default
  (k, kd)
  = ( (bits8, bits16)
    , (bits16, bits32)
    , (bits32, bits64)
    , (bits64, bits64 & bits64)
    , (word, word & word) )]

(* Modules of type [Double] lift some integer operations on a type [single] to one of
   double the size (e.g., multiply [int8#]s using [int16#] multiplication). This is used
   to handle overflow and implement checked arithmetic. *)
module type Double = sig @@ portable
  type single : k
  type double : kd

  val add : double -> double -> double
  val sub : double -> double -> double
  val mul : double -> double -> double (* May ignore the top half of each input *)
  val of_single : single -> double
  val to_single_exn : double -> single (* Raises [Overflow] if conversion fails *)
end

(** Convert a truncating narrowing cast (from ['d] to ['s]) to one that raises *)
val to_single_exn
  : ('s : k) ('d : kd).
  equal:('d -> 'd -> bool) -> of_single:('s -> 'd) -> to_single:('d -> 's) -> ('d -> 's)
  @@ portable]

module Unsigned : sig
  [%%template:
  [@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

  module Make_checked
      (I : Int_intf.Unsigned.Operations_and_constants_and_o
    [@kind k])
      (D : Double [@kind k] with type single := I.t) :
    Int_intf.Unsigned.Operations_and_constants_and_o [@kind k] with type t = I.t]
end

module Signed : sig
  [%%template:
  [@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

  module Make_checked
      (I : Int_intf.Signed.Operations_and_constants_and_o
    [@kind k])
      (D : Double [@kind k] with type single := I.t) :
    Int_intf.Signed.Operations_and_constants_and_o [@kind k] with type t = I.t]
end
