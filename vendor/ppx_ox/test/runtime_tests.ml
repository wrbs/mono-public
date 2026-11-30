open Ox_kernel

type window =
  { mutable l : i64
  ; mutable r : i64
  }
[@@deriving box, sexp_of ~unboxed]

type pair =
  { mutable fst : window#
  ; mutable snd : window#
  ; mutable id : i64
  }
[@@deriving box, sexp_of]

let[@zero_alloc] fst_l (t : pair# ptr) : i64 ptr = [%ptr t.#fst.#l]

let pair l r id =
  { fst = #{ l; r }; snd = #{ l = I64.O.(l + #10L); r = I64.O.(r + #10L) }; id }
;;

let%expect_test "addr array access is checked" =
  let addr_array_access_raises arr i =
    try
      let (_ : i64 addr) = [%addr arr.(i).#fst.#l] in
      print_endline "no exception"
    with
    | _ -> print_endline "raised"
  in
  let arr = [| unbox_pair (pair #1L #2L #3L); unbox_pair (pair #4L #5L #6L) |] in
  addr_array_access_raises arr #0L;
  addr_array_access_raises arr #1L;
  addr_array_access_raises arr #2L;
  addr_array_access_raises arr #3L;
  addr_array_access_raises arr (-#1L);
  addr_array_access_raises arr I64.max_value;
  addr_array_access_raises arr I64.min_value;
  [%expect
    {|
    no exception
    no exception
    raised
    raised
    raised
    raised
    raised
    |}]
;;

let%expect_test "ptr & unsafe addr array access are unchecked" =
  let addr_array_access_raises arr i =
    (* Only create the addr; reading through an out-of-bounds addr would be unsafe *)
    try
      let (_ : i64 addr) = [%addr.unsafe arr.(i).#fst.#l] in
      let (_ : i64 ptr) = [%ptr arr.(i).#fst.#l] in
      print_endline "no exception"
    with
    | _ -> print_endline "raised"
  in
  let arr = [| unbox_pair (pair #1L #2L #3L); unbox_pair (pair #4L #5L #6L) |] in
  addr_array_access_raises arr #0L;
  addr_array_access_raises arr #1L;
  addr_array_access_raises arr #2L;
  addr_array_access_raises arr #3L;
  addr_array_access_raises arr (-#1L);
  addr_array_access_raises arr I64.max_value;
  addr_array_access_raises arr I64.min_value;
  [%expect
    {|
    no exception
    no exception
    no exception
    no exception
    no exception
    no exception
    no exception
    |}]
;;

let%expect_test "[%addr.unsafe (e : t)] addresses the whole boxed value" =
  let p = pair #1L #2L #3L in
  let addr = [%addr.unsafe (p : pair)] in
  [%addr addr.#fst.#l := #100L];
  Printf.printf "l = 100: %b\n" I64.O.(p.fst.#l = #100L);
  Printf.printf "read back: %b\n" I64.O.([%addr !(addr.#fst.#l)] = #100L);
  [%expect
    {|
    l = 100: true
    read back: true
    |}]
;;

let%expect_test "let%ptr evaluates its bound expression once" =
  let calls = ref 0 in
  let side_effectful_ptr () =
    incr calls;
    [%ptr (pair #7L #8L #9L : pair)]
  in
  calls := 0;
  let%ptr #{ fst = #{ l; r }; snd; id } = side_effectful_ptr () in
  let (_ : i64 ptr) = l in
  let (_ : i64 ptr) = r in
  let (_ : window# ptr) = snd in
  let (_ : i64 ptr) = id in
  Printf.printf "calls: %d\n" !calls;
  [%expect {| calls: 1 |}]
;;

let%expect_test "let%ptr on a boxed record evaluates its bound expression once" =
  let calls = ref 0 in
  let side_effectful_pair () =
    incr calls;
    pair #7L #8L #9L
  in
  calls := 0;
  let%ptr { fst = #{ l; r }; snd; id } = side_effectful_pair () in
  let (_ : i64 ptr) = l in
  let (_ : i64 ptr) = r in
  let (_ : window# ptr) = snd in
  let (_ : i64 ptr) = id in
  Printf.printf "calls: %d\n" !calls;
  [%expect {| calls: 1 |}]
;;

let%expect_test "addr array access evaluates array and index once" =
  let array_calls = ref 0 in
  let index_calls = ref 0 in
  let side_effectful_array () =
    incr array_calls;
    [| unbox_pair (pair #7L #8L #9L) |]
  in
  let side_effectful_index () =
    incr index_calls;
    #0L
  in
  array_calls := 0;
  index_calls := 0;
  let (_ : i64 addr) =
    [%addr (side_effectful_array ()).(side_effectful_index ()).#fst.#l]
  in
  Printf.printf "array calls: %d\nindex calls: %d\n" !array_calls !index_calls;
  [%expect
    {|
    array calls: 1
    index calls: 1
    |}]
;;

let%expect_test "addr array access evaluates index before array" =
  let side_effectful_array () =
    print_endline "array";
    [| unbox_pair (pair #7L #8L #9L) |]
  in
  let side_effectful_index () =
    print_endline "index";
    #0L
  in
  let (_ : i64 addr) =
    [%addr (side_effectful_array ()).(side_effectful_index ()).#fst.#l]
  in
  [%expect
    {|
    index
    array
    |}]
;;

let print_pair p = print_endline (Sexplib0.Sexp.to_string_hum (sexp_of_pair p))

let%expect_test "exclusive assignment evaluates a projected destination once" =
  let p = pair #1L #2L #3L in
  let source = pair #4L #5L #6L in
  let calls = ref 0 in
  let destination () =
    incr calls;
    p
  in
  [%addr
    (destination ()).fst := #{ l = !(source.fst.#l); r = !(source.fst.#r) } [@exclusive]];
  Printf.printf "calls: %d\n" !calls;
  print_pair p;
  print_pair source;
  [%expect
    {|
    calls: 1
    ((fst ((l 4) (r 5))) (snd ((l 11) (r 12))) (id 3))
    ((fst ((l 4) (r 5))) (snd ((l 14) (r 15))) (id 6))
    |}]
;;

let%expect_test "exclusive assignment recursively constructs a destructed record" =
  let p = pair #1L #2L #3L in
  let source = pair #4L #5L #6L in
  let a = [%addr.unsafe (p : pair)] in
  let b = [%addr.unsafe (source : pair)] in
  let%addr #{ fst = #{ l; r }; snd; id } = b in
  [%addr
    a
    := #{ fst = #{ r = !r; l = !l }; snd = #{ l = !(snd.#l); r = !(snd.#r) }; id = !id }
       [@exclusive]];
  print_pair p;
  print_pair source;
  [%expect
    {|
    ((fst ((l 4) (r 5))) (snd ((l 14) (r 15))) (id 6))
    ((fst ((l 4) (r 5))) (snd ((l 14) (r 15))) (id 6))
    |}]
;;

let%expect_test "exclusive assignment leaves omitted fields unchanged at each level" =
  let p = pair #1L #2L #3L in
  let source = pair #4L #5L #6L in
  let a = [%addr.unsafe (p : pair)] in
  let l = #99L in
  [%addr
    a := #{ _ with fst = #{ _ with r = source.fst.#r }; snd = #{ _ with l } } [@exclusive]];
  print_pair p;
  [%expect {| ((fst ((l 1) (r 5))) (snd ((l 99) (r 12))) (id 3)) |}]
;;

let%expect_test "ordinary record assignment still accepts effectful destinations and \
                 leaves"
  =
  let p = pair #1L #2L #3L in
  let calls = ref 0 in
  let destination_calls = ref 0 in
  let destination () =
    incr destination_calls;
    p
  in
  let next () =
    incr calls;
    #10L
  in
  [%addr (destination ()).fst := #{ l = next (); r = #20L }];
  Printf.printf "destination calls: %d\n" !destination_calls;
  Printf.printf "calls: %d\n" !calls;
  print_pair p;
  [%expect
    {|
    destination calls: 1
    calls: 1
    ((fst ((l 10) (r 20))) (snd ((l 11) (r 12))) (id 3))
    |}]
;;

let%expect_test "exclusive RHS effects and writes follow nested source order" =
  let p = pair #1L #2L #3L in
  let destination () =
    print_endline "destination";
    [%addr.unsafe (p : pair)]
  in
  (try
     [%addr
       destination ()
       := #{ fst =
               #{ r =
                    (print_endline "fst.r";
                     #20L)
                ; l =
                    (print_endline "fst.l";
                     print_pair p;
                     let (_ : unit) = raise Exit in
                     #0L)
                }
           ; snd =
               (print_endline "snd must not run";
                p.snd)
           ; id = _
           }
          [@exclusive]]
   with
   | Exit -> print_endline "raised");
  print_pair p;
  [%expect
    {|
    destination
    fst.r
    fst.l
    ((fst ((l 1) (r 20))) (snd ((l 11) (r 12))) (id 3))
    raised
    ((fst ((l 1) (r 20))) (snd ((l 11) (r 12))) (id 3))
    |}]
;;

let%expect_test "exclusive assignment reads arrays" =
  let p = pair #1L #2L #3L in
  let values : window array = [| { l = #4L; r = #5L } |] in
  let unboxed_values = [| #4L; #5L |] in
  [%addr p.fst := #{ l = values.(0).l; r = [%addr !(unboxed_values.(#1L))] } [@exclusive]];
  print_pair p;
  [%expect {| ((fst ((l 4) (r 5))) (snd ((l 11) (r 12))) (id 3)) |}]
;;

let%expect_test "exclusive array reads retain bounds checks" =
  let p = pair #1L #2L #3L in
  let values : window array = [| { l = #4L; r = #5L } |] in
  (try
     [%addr p.fst := #{ l = values.(0).l; r = values.(1).r } [@exclusive]];
     print_endline "no exception"
   with
   | Invalid_argument _ -> print_endline "out of bounds");
  print_pair p;
  [%expect
    {|
    out of bounds
    ((fst ((l 4) (r 2))) (snd ((l 11) (r 12))) (id 3))
    |}]
;;

let%expect_test "exclusive assignment preserves skipped fields" =
  let p = pair #1L #2L #3L in
  let a = [%addr.unsafe (p : pair)] in
  [%addr a := #{ fst = #{ l = _; r = #20L }; snd = _; id = _ } [@exclusive]];
  print_pair p;
  [%expect {| ((fst ((l 1) (r 20))) (snd ((l 11) (r 12))) (id 3)) |}];
  [%addr a := #{ fst = _; snd = #{ l = #30L; r = _ }; id = _ } [@exclusive]];
  print_pair p;
  [%expect {| ((fst ((l 1) (r 20))) (snd ((l 30) (r 12))) (id 3)) |}]
;;

let%expect_test "skipping every field still evaluates the destination once" =
  let p = pair #1L #2L #3L in
  let calls = ref 0 in
  let unboxed () =
    incr calls;
    [%addr.unsafe (p : pair)]
  in
  let () = [%addr unboxed () := #{ fst = _; snd = _; id = _ } [@exclusive]] in
  Printf.printf "calls: %d\n" !calls;
  print_pair p;
  [%expect
    {|
    calls: 1
    ((fst ((l 1) (r 2))) (snd ((l 11) (r 12))) (id 3))
    |}]
;;

type immutable_window =
  { l : i64
  ; r : i64
  }

let%expect_test "exclusive ptr assignment reads immutable addresses" =
  let p = pair #1L #2L #3L in
  let source : immutable_window = { l = #4L; r = #5L } in
  let a = [%ptr p.fst] in
  [%ptr.unsafe
    a
    := #{ l = [%addr.imm !(source.l)]; r = [%addr.imm ![%addr.imm source.r]] }
       [@exclusive]];
  print_pair p;
  [%expect {| ((fst ((l 4) (r 5))) (snd ((l 11) (r 12))) (id 3)) |}]
;;
