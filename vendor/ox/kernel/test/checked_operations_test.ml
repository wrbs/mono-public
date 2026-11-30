open Base
open! Ox_kernel
open Checked_operations_test_intf

[%%template
[@@@kind.default k = (bits8, bits16, bits32, bits64, word)]

module Checked_ring (W : Common_operations [@kind k]) = struct
  (* In any ordered ring, [0 < x iff y < x + y]. Within [W], this rule is only broken when
     an overflow occurs. *)
  let add_overflows x y =
    let x_plus_y = W.add x y in
    not (Bool.equal (W.O.( < ) W.zero x) (W.O.( < ) y x_plus_y))
  ;;

  let sub_overflows x y =
    let x_minus_y = W.sub x y in
    add_overflows x_minus_y y
  ;;

  let succ_overflows x = add_overflows x W.one
  let pred_overflows x = sub_overflows x W.one

  let mul_overflows x y =
    (* To determine if [x * y] overflows, we calculate [x * y] with repeated additions or
       subtractions, i.e. [x + x + x + ...] or [-x - x - x - ...], and see if any
       operations overflow. To speed this up, we use repeated doubling (similar to
       exponentiation by repeated squaring). We verify this calculation by comparing
       against [W.mul x y]. *)
    let two = W.add W.one W.one in
    let expected_total = W.mul x y in
    let mutable overflow = false in
    let mutable y = y in
    let mutable x = x in
    let mutable total = W.zero in
    while W.O.( <> ) y W.zero do
      (match Int.sign (W.compare (W.rem y two) W.zero) with
       | Pos ->
         if add_overflows total x then overflow <- true;
         total <- W.add total x
       | Zero -> ()
       | Neg ->
         if sub_overflows total x then overflow <- true;
         total <- W.sub total x);
      y <- W.div y two;
      if not (W.equal W.zero x)
      then (
        if add_overflows x x && W.O.( <> ) y W.zero then overflow <- true;
        x <- W.add x x)
    done;
    assert (W.equal total expected_total);
    overflow
  ;;
end

module Helpers (I : Common [@kind k]) = struct
  module I_scannable = struct
    type t = { x : I.t } [@@deriving quickcheck, sexp_of]
  end

  let test_unary_op ~checked_op ~wrapping_op ~determine_overflow ~examples =
    Base_quickcheck.Test.run_exn
      ~examples
      (module I_scannable)
      ~f:(fun ({ x } : I_scannable.t) ->
        let overflow_expected = determine_overflow x in
        match checked_op x with
        | exception Overflow when overflow_expected -> ()
        | y when not overflow_expected -> assert (I.equal y (wrapping_op x))
        | (exception Overflow) | _ ->
          raise_s
            [%message
              "test_unary_op failed"
                (x : I.t)
                ~overflow_expected:(overflow_expected : bool)])
  ;;

  module I_pair = struct
    type t =
      { x : I.t
      ; y : I.t
      }
    [@@deriving quickcheck, sexp_of]
  end

  let test_binary_op ?examples ~checked_op ~wrapping_op ~determine_overflow () =
    Base_quickcheck.Test.run_exn
      ?examples
      (module I_pair)
      ~f:(fun ({ x; y } : I_pair.t) ->
        let overflow_expected = determine_overflow x y in
        match checked_op x y with
        | exception Overflow when overflow_expected -> ()
        | z when not overflow_expected -> assert (I.equal z (wrapping_op x y))
        | exception Division_by_zero when not overflow_expected ->
          assert (I.equal y I.zero)
        | (exception Overflow) | _ ->
          raise_s
            [%message
              "test_binary_op failed"
                (x : I.t)
                (y : I.t)
                ~overflow_expected:(overflow_expected : bool)])
  ;;
end

module Test_against_checked_ring (I : Common [@kind k]) = struct
  include Checked_ring [@kind k] (I.Wrapping)
  include Helpers [@kind k] (I)

  let%test_unit "add" =
    test_binary_op
      ~checked_op:I.Checked.add
      ~wrapping_op:I.Wrapping.add
      ~determine_overflow:add_overflows
      ()
  ;;

  let%test_unit "sub" =
    test_binary_op
      ~checked_op:I.Checked.sub
      ~wrapping_op:I.Wrapping.sub
      ~determine_overflow:sub_overflows
      ()
  ;;

  let%test_unit "mul" =
    test_binary_op
      ~checked_op:I.Checked.mul
      ~wrapping_op:I.Wrapping.mul
      ~determine_overflow:mul_overflows
      ()
  ;;

  let%test_unit "succ" =
    test_unary_op
      ~checked_op:I.Checked.succ
      ~wrapping_op:I.Wrapping.succ
      ~determine_overflow:succ_overflows
      ~examples:[ { x = I.Checked.max_value } ]
  ;;

  let%test_unit "pred" =
    test_unary_op
      ~checked_op:I.Checked.pred
      ~wrapping_op:I.Wrapping.pred
      ~determine_overflow:pred_overflows
      ~examples:[ { x = I.Checked.min_value } ]
  ;;
end

module Test_neg_div (I : Int_intf.Signed.S [@kind k]) = struct
  (* [I] must be signed since [neg] only exists for signed ints, and [div] only has a
     check for signed ints. *)
  include Helpers [@kind k] (I)

  let%test_unit "neg" =
    test_unary_op
      ~checked_op:I.Checked.neg
      ~wrapping_op:I.Wrapping.neg
      ~determine_overflow:(fun x -> I.equal x I.Wrapping.min_value)
      ~examples:[ { x = I.Wrapping.min_value } ]
  ;;

  let%test_unit "div" =
    test_binary_op
      ~checked_op:I.Checked.div
      ~wrapping_op:I.Wrapping.div
      ~determine_overflow:(fun x y ->
        I.equal x I.Wrapping.min_value && I.equal y I.minus_one)
      ~examples:[ { x = I.Wrapping.min_value; y = I.minus_one } ]
      ()
  ;;
end

module Test_signed (I : Int_intf.Signed.S [@kind k]) = struct
  module _ = Test_against_checked_ring [@kind k] (I)
  module _ = Test_neg_div [@kind k] (I)
end

module Test_unsigned (I : Int_intf.Unsigned.S [@kind k]) = struct
  module _ = Test_against_checked_ring [@kind k] (I)
end]
