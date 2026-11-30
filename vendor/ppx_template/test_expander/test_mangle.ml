open! Base
open Expect_test_helpers_base

let%expect_test "suffix_for_manual_mangling supports allocs" =
  List.iter [ "heap"; "stack" ] ~f:(fun alloc ->
    let allocs = [ { Ppxlib.txt = alloc; loc = Ppxlib.Location.none } ] in
    match
      (Ppx_template_expander.Mangle.suffix_for_manual_mangling
      [@alert "-for_specific_ppx_uses"])
        ~allocs:(Drop_axis_if_all_defaults, allocs)
        ()
    with
    | Error _ -> print_s [%message "unexpected error" (alloc : string)]
    | Ok suffix -> print_s [%sexp ((alloc, suffix) : string * string)]);
  [%expect
    {|
    (heap "")
    (stack __stack)
    |}]
;;

let%expect_test "Mangle.expected_suffixes" =
  print_s [%sexp (force Ppx_template_expander.Mangle.expected_suffixes : string list)];
  [%expect
    {|
    (__aliased
     __any
     __bits16
     __bits32
     __bits64
     __bits8
     __contended
     __dynamic
     __float32
     __float64
     __forkable
     __global
     __heap
     __immutable
     __local
     __many
     __nonportable
     __once
     __portable
     __read
     __read_write
     __reading
     __shareable
     __shared
     __stack
     __stateful
     __stateless
     __static
     __sync
     __uncontended
     __unforkable
     __unique
     __unsync
     __untagged_immediate
     __unyielding
     __value
     __value_maybe_null
     __value_maybe_separable
     __value_or_null
     __vec128
     __vec256
     __vec512
     __void
     __word
     __yielding)
    |}]
;;
