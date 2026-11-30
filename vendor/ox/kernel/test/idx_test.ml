open! Base
open! Ox_kernel

(* Regression test: array index works for all kinds *)

[%%template
let equal = I8.equal [@@kind __ = bits8]
let equal = I16.equal [@@kind __ = bits16]
let equal = I64.equal [@@kind __ = bits64]
let equal = I32.equal [@@kind __ = bits32]
let equal = Isize.equal [@@kind __ = word]
let equal = F64.equal [@@kind __ = float64]
let equal = F32.equal [@@kind __ = float32]
let equal = Or_null.equal Int.equal [@@kind __ = value_or_null]

let equal #(a1, b1) #(a2, b2) = I64.equal a1 a2 && I64.equal b1 b2
[@@kind __ = (bits64 & bits64)]
;;

let equal #(a1, b1) #(a2, b2) = String.equal a1 a2 && String.equal b1 b2
[@@kind __ = (value_or_null & value_or_null)]
;;

let equal #(a1, b1) #(a2, b2) = Int.equal a1 a2 && I64.equal b1 b2
[@@kind __ = (value_or_null & bits64)]
;;

let array = [| #1s; #2s; #3s |] [@@kind __ = bits8]
let array = [| #1S; #2S; #3S |] [@@kind __ = bits16]
let array = [| #1L; #2L; #3L |] [@@kind __ = bits64]
let array = [| #1l; #2l; #3l |] [@@kind __ = bits32]
let array = [| #1n; #2n; #3n |] [@@kind __ = word]
let array = [| #1.; #2.; #3. |] [@@kind __ = float64]
let array = [| #1.s; #2.s; #3.s |] [@@kind __ = float32]

let array = [| Or_null.this 1; Or_null.this 2; Or_null.this 3 |]
[@@kind __ = value_or_null]
;;

let array = [| #(#1L, #10L); #(#2L, #20L); #(#3L, #30L) |] [@@kind __ = (bits64 & bits64)]

let array = [| #("1", "10"); #("2", "20"); #("3", "30") |]
[@@kind __ = (value_or_null & value_or_null)]
;;

let array = [| #(1, #10L); #(2, #20L); #(3, #30L) |]
[@@kind __ = (value_or_null & bits64)]
;;

[@@@kind.default
  k
  = ( base_or_null
    , bits8
    , bits16
    , bits64 & bits64
    , value_or_null & value_or_null
    , value_or_null & bits64 )]

let iarray = Iarray.unsafe_of_array__promise_no_mutation (array [@kind k])

let%expect_test "unsafe_of_array_index" =
  for i = 0 to 2 do
    Expect_test_helpers_base.require
      ~cr:CR_soon
      ((equal [@kind k])
         (Idx.get (array [@kind k]) (Idx.unsafe_of_array_index (I64.of_int i)))
         (Array.get (array [@kind k]) i))
  done
;;

let%expect_test "unsafe_of_iarray_index" =
  for i = 0 to 2 do
    Expect_test_helpers_base.require
      ~cr:CR_soon
      ((equal [@kind k])
         (Idx.Imm.get (iarray [@kind k]) (Idx.Imm.unsafe_of_iarray_index (I64.of_int i)))
         (Iarray.get (iarray [@kind k]) i))
  done
;;

let%expect_test "unsafe_of_array_index (isize)" =
  for i = 0 to 2 do
    Expect_test_helpers_base.require
      ~cr:CR_soon
      ((equal [@kind k])
         (Idx.Isize.get
            (array [@kind k])
            (Idx.Isize.unsafe_of_array_index (Isize.of_int i)))
         (Array.get (array [@kind k]) i))
  done
;;

let%expect_test "unsafe_of_iarray_index (isize)" =
  for i = 0 to 2 do
    Expect_test_helpers_base.require
      ~cr:CR_soon
      ((equal [@kind k])
         (Idx.Isize.Imm.get
            (iarray [@kind k])
            (Idx.Isize.Imm.unsafe_of_iarray_index (Isize.of_int i)))
         (Iarray.get (iarray [@kind k]) i))
  done
;;

(* The tests below check the contracts of [raw_array_distance] and [Raw_compare] with
   respect to [unsafe_advance], without looking at raw index values (which are
   backend-dependent). *)

let%expect_test "raw_array_distance" =
  let base = Idx.unsafe_of_array_index #0L in
  for from = 0 to 2 do
    for to_ = 0 to 2 do
      let by = to_ - from in
      let from_idx = (Idx.unsafe_advance [@kind k]) base ~by:(I64.of_int from) in
      let to_idx = (Idx.unsafe_advance [@kind k]) from_idx ~by:(I64.of_int by) in
      (* Reading through the indices pins their types to the test array and sanity-checks
         the [unsafe_advance] chain. *)
      Expect_test_helpers_base.require
        ~cr:CR_soon
        ((equal [@kind k])
           (Idx.get (array [@kind k]) from_idx)
           (Array.get (array [@kind k]) from));
      Expect_test_helpers_base.require
        ~cr:CR_soon
        ((equal [@kind k])
           (Idx.get (array [@kind k]) to_idx)
           (Array.get (array [@kind k]) to_));
      Expect_test_helpers_base.require
        ~cr:CR_soon
        (I64.equal
           ((Idx.raw_array_distance [@kind k]) ~from:from_idx ~to_:to_idx)
           (I64.of_int by))
    done
  done
;;

let%expect_test "raw_array_distance (imm)" =
  let base = Idx.Imm.unsafe_of_iarray_index #0L in
  for from = 0 to 2 do
    for to_ = 0 to 2 do
      let by = to_ - from in
      let from_idx = (Idx.Imm.unsafe_advance [@kind k]) base ~by:(I64.of_int from) in
      let to_idx = (Idx.Imm.unsafe_advance [@kind k]) from_idx ~by:(I64.of_int by) in
      Expect_test_helpers_base.require
        ~cr:CR_soon
        ((equal [@kind k])
           (Idx.Imm.get (iarray [@kind k]) from_idx)
           (Iarray.get (iarray [@kind k]) from));
      Expect_test_helpers_base.require
        ~cr:CR_soon
        ((equal [@kind k])
           (Idx.Imm.get (iarray [@kind k]) to_idx)
           (Iarray.get (iarray [@kind k]) to_));
      Expect_test_helpers_base.require
        ~cr:CR_soon
        (I64.equal
           ((Idx.Imm.raw_array_distance [@kind k]) ~from:from_idx ~to_:to_idx)
           (I64.of_int by))
    done
  done
;;

let%expect_test "Raw_compare" =
  let base = Idx.unsafe_of_array_index #0L in
  (* Pin the index type to the test array. *)
  Expect_test_helpers_base.require
    ~cr:CR_soon
    ((equal [@kind k]) (Idx.get (array [@kind k]) base) (Array.get (array [@kind k]) 0));
  for i = 0 to 2 do
    for j = 0 to 2 do
      let idx_i = (Idx.unsafe_advance [@kind k]) base ~by:(I64.of_int i) in
      let idx_j = (Idx.unsafe_advance [@kind k]) base ~by:(I64.of_int j) in
      let require_agrees idx_op int_op =
        Expect_test_helpers_base.require
          ~cr:CR_soon
          (Bool.equal (idx_op idx_i idx_j) (int_op i j))
      in
      require_agrees Idx.Raw_compare.( < ) ( < );
      require_agrees Idx.Raw_compare.( <= ) ( <= );
      require_agrees Idx.Raw_compare.( > ) ( > );
      require_agrees Idx.Raw_compare.( >= ) ( >= );
      require_agrees Idx.Raw_compare.( = ) ( = );
      require_agrees Idx.Raw_compare.( <> ) ( <> )
    done
  done
;;

let%expect_test "Raw_compare (imm)" =
  let base = Idx.Imm.unsafe_of_iarray_index #0L in
  (* Pin the index type to the test iarray. *)
  Expect_test_helpers_base.require
    ~cr:CR_soon
    ((equal [@kind k])
       (Idx.Imm.get (iarray [@kind k]) base)
       (Iarray.get (iarray [@kind k]) 0));
  for i = 0 to 2 do
    for j = 0 to 2 do
      let idx_i = (Idx.Imm.unsafe_advance [@kind k]) base ~by:(I64.of_int i) in
      let idx_j = (Idx.Imm.unsafe_advance [@kind k]) base ~by:(I64.of_int j) in
      let require_agrees idx_op int_op =
        Expect_test_helpers_base.require
          ~cr:CR_soon
          (Bool.equal (idx_op idx_i idx_j) (int_op i j))
      in
      require_agrees Idx.Imm.Raw_compare.( < ) ( < );
      require_agrees Idx.Imm.Raw_compare.( <= ) ( <= );
      require_agrees Idx.Imm.Raw_compare.( > ) ( > );
      require_agrees Idx.Imm.Raw_compare.( >= ) ( >= );
      require_agrees Idx.Imm.Raw_compare.( = ) ( = );
      require_agrees Idx.Imm.Raw_compare.( <> ) ( <> )
    done
  done
;;]

(* On JSOO and WASM, [raw_array_distance] and [Raw_compare] are implemented in terms of
   the final offset of each index, which is only meaningful for indices with exactly one
   offset. The runtime asserts this, so these functions raise on two-deep indices. *)

type deep =
  #{ fst : i64
   ; snd : i64
   }

let deep_array () = [| #{ fst = #1L; snd = #10L }; #{ fst = #2L; snd = #20L } |]
let deep_idx i = (.idx_mut(Stdlib_stable.Idx_mut.unsafe_create_into_array i).#snd)

let%expect_test ("raw_array_distance raises on two-deep indices" [@tags "js-only"]) =
  let arr = deep_array () in
  let from = deep_idx 0 in
  let to_ = deep_idx 1 in
  (* The indices are valid for reads; they are just not flat. *)
  Expect_test_helpers_base.require (I64.equal (Idx.get arr from) #10L);
  Expect_test_helpers_base.require (I64.equal (Idx.get arr to_) #20L);
  Expect_test_helpers_base.require_does_raise (fun () ->
    let (_ : I64.t) = (Idx.raw_array_distance [@kind bits64]) ~from ~to_ in
    ());
  [%expect
    {| (Failure "ox_idx_last_component: expected an index with exactly one offset") |}]
;;

let%expect_test ("Raw_compare raises on two-deep indices" [@tags "js-only"]) =
  let arr = deep_array () in
  let from = deep_idx 0 in
  let to_ = deep_idx 1 in
  (* The indices are valid for reads; they are just not flat. *)
  Expect_test_helpers_base.require (I64.equal (Idx.get arr from) #10L);
  Expect_test_helpers_base.require (I64.equal (Idx.get arr to_) #20L);
  let require_raises op =
    Expect_test_helpers_base.require_does_raise (fun () -> ignore (op from to_ : bool))
  in
  require_raises Idx.Raw_compare.( < );
  [%expect
    {| (Failure "ox_idx_last_component: expected an index with exactly one offset") |}];
  require_raises Idx.Raw_compare.( <= );
  [%expect
    {| (Failure "ox_idx_last_component: expected an index with exactly one offset") |}];
  require_raises Idx.Raw_compare.( > );
  [%expect
    {| (Failure "ox_idx_last_component: expected an index with exactly one offset") |}];
  require_raises Idx.Raw_compare.( >= );
  [%expect
    {| (Failure "ox_idx_last_component: expected an index with exactly one offset") |}];
  require_raises Idx.Raw_compare.( = );
  [%expect
    {| (Failure "ox_idx_last_component: expected an index with exactly one offset") |}];
  require_raises Idx.Raw_compare.( <> );
  [%expect
    {| (Failure "ox_idx_last_component: expected an index with exactly one offset") |}]
;;
