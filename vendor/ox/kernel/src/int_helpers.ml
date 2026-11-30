[%%template
[@@@kind.default
  (k, kd)
  = ( (bits8, bits16)
    , (bits16, bits32)
    , (bits32, bits64)
    , (bits64, bits64 & bits64)
    , (word, word & word) )]

module type Double = sig @@ portable
  type single : k
  type double : kd

  val add : double -> double -> double
  val sub : double -> double -> double
  val mul : double -> double -> double
  val of_single : single -> double
  val to_single_exn : double -> single
end

let to_single_exn ~equal ~of_single ~to_single x =
  let res = to_single x in
  if equal (of_single res) x
  then res
  else (
    match raise Int_intf.Overflow with
    | (_ : Base.Nothing.t) -> .)
;;

module Make_ring_operations
    (I : Int_intf.Unsigned.Constants
  [@kind k])
    (D : Double [@kind k] with type single := I.t) =
struct
  let conj ~op x y = op (D.of_single x) (D.of_single y) |> D.to_single_exn
  let add x y = conj ~op:D.add x y
  let sub x y = conj ~op:D.sub x y
  let mul x y = conj ~op:D.mul x y
  let succ x = add x I.one
  let pred x = sub x I.one
  let neg x = sub I.zero x
end]

module Unsigned = struct
  [%%template
  [@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

  module Make_o (I : Int_intf.Unsigned.Operations [@kind k]) = struct
    let ( = ) = I.equal
    let ( lsl ) = I.shift_left
    let ( lsr ) = I.shift_right
    let ( land ) = I.bit_and
    let ( lor ) = I.bit_or
    let ( lxor ) = I.bit_xor
    let ( + ) = I.add
    let ( - ) = I.sub
    let ( * ) = I.mul
    let ( / ) = I.div
    let rem = I.rem
  end

  module Make_checked
      (I : Int_intf.Unsigned.Operations_and_constants_and_o
    [@kind k])
      (D : Double [@kind k] with type single := I.t) :
    Int_intf.Unsigned.Operations_and_constants_and_o [@kind k] with type t = I.t = struct
    module O = struct
      include (I : Int_intf.Unsigned.Constants [@kind k] with I)
      include (I : Int_intf.Unsigned.Never_overflows [@kind k] with I)
      include Make_ring_operations [@kind k] (I) (D)
      include functor Make_o [@kind k]

      let ( <> ) = I.O.( <> )
      let ( >= ) = I.O.( >= )
      let ( > ) = I.O.( > )
      let ( <= ) = I.O.( <= )
      let ( < ) = I.O.( < )
    end

    include O
  end]
end

module Signed = struct
  [%%template
  [@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

  module Make_o (I : Int_intf.Signed.Operations [@kind k]) = struct
    let ( = ) = I.equal
    let ( lsl ) = I.shift_left
    let ( lsr ) = I.shift_right_logical
    let ( asr ) = I.shift_right_arithmetic
    let ( land ) = I.bit_and
    let ( lor ) = I.bit_or
    let ( lxor ) = I.bit_xor
    let ( + ) = I.add
    let ( - ) = I.sub
    let ( * ) = I.mul
    let ( / ) = I.div
    let rem = I.rem
    let ( ~- ) = I.neg
  end

  module Make_checked
      (I : Int_intf.Signed.Operations_and_constants_and_o
    [@kind k])
      (D : Double [@kind k] with type single := I.t) :
    Int_intf.Signed.Operations_and_constants_and_o [@kind k] with type t = I.t = struct
    module O = struct
      include (I : Int_intf.Signed.Constants [@kind k] with I)
      include (I : Int_intf.Signed.Never_overflows [@kind k] with I)
      include Make_ring_operations [@kind k] (I) (D)

      let div x y =
        if equal x min_value && equal y minus_one then raise Int_intf.Overflow;
        I.div x y
      ;;

      include functor Make_o [@kind k]

      let ( <> ) = I.O.( <> )
      let ( >= ) = I.O.( >= )
      let ( > ) = I.O.( > )
      let ( <= ) = I.O.( <= )
      let ( < ) = I.O.( < )
    end

    include O
  end]
end
