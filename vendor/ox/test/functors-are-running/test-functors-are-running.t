We parametrize our tests over OCaml-managed vs. external allocations by
functorization. It is easy to accidentally prevent functorized tests from
running: this file helps us gain confidence we haven't done so.

  $ cd $TEST_DIR/..
  $ for part in ptr_test addr_test slice_test mem_test buf_test
  > do
  >   ./inline_tests_runner -list-test-names -partition $part \
  >   | sed -E 's/[0-9][-0-9]*/X/g' \
  >   | sort \
  >   | uniq -c
  > done
        1 File "ptr_test.ml", line X, characters X: external pointer and address identity (X.X sec)
        1 File "ptr_test.ml", line X, characters X: external pointer raw addresses (X.X sec)
        8 File "ptr_test.ml", line X, characters X: reinterpret_kind is local_opt (X.X sec)
        1 File "mem_test.ml", line X, characters X: As_bigstring vs bigstring (X.X sec)
        2 File "mem_test.ml", line X, characters X: As_bigstring.create null (X.X sec)
        1 File "mem_test.ml", line X, characters X: copy overlapping backward (X.X sec)
        1 File "mem_test.ml", line X, characters X: copy overlapping forward (X.X sec)
        1 File "mem_test.ml", line X, characters X: copy_from_string full (X.X sec)
        1 File "mem_test.ml", line X, characters X: copy_from_string partial (X.X sec)
        1 File "mem_test.ml", line X, characters X: copy_from_string then copy_to_bytes roundtrip (X.X sec)
        1 File "mem_test.ml", line X, characters X: copy_from_string zero length (X.X sec)
        1 File "mem_test.ml", line X, characters X: copy_to_bytes full (X.X sec)
        1 File "mem_test.ml", line X, characters X: copy_to_bytes partial with offset (X.X sec)
        1 File "mem_test.ml", line X, characters X: copy_to_bytes zero length (X.X sec)
        1 File "mem_test.ml", line X, characters X: fill entire buffer (X.X sec)
        1 File "mem_test.ml", line X, characters X: fill with offset (X.X sec)
        1 File "mem_test.ml", line X, characters X: fill with zero byte (X.X sec)
        1 File "mem_test.ml", line X, characters X: fill zero length (X.X sec)
        1 File "mem_test.ml", line X, characters X: get_bytes (X.X sec)
        1 File "mem_test.ml", line X, characters X: get_bytes local (X.X sec)
        1 File "mem_test.ml", line X, characters X: get_bytes with offset (X.X sec)
        1 File "mem_test.ml", line X, characters X: get_head_padded_fixed_string_local (X.X sec)
        1 File "mem_test.ml", line X, characters X: get_head_padded_fixed_string_local no padding (X.X sec)
        4 File "mem_test.ml", line X, characters X: get_iX and set_iX - boundary values (X.X sec)
        1 File "mem_test.ml", line X, characters X: get_string (X.X sec)
        1 File "mem_test.ml", line X, characters X: get_string local (X.X sec)
        1 File "mem_test.ml", line X, characters X: get_string with offset (X.X sec)
        1 File "mem_test.ml", line X, characters X: get_tail_padded_fixed_string_local (X.X sec)
        1 File "mem_test.ml", line X, characters X: get_tail_padded_fixed_string_local no padding (X.X sec)
        4 File "mem_test.ml", line X, characters X: get_uX and set_uX - boundary values (X.X sec)
        1 File "mem_test.ml", line X, characters X: is_aligned (X.X sec)
        1 File "mem_test.ml", line X, characters X: memcmp equal (X.X sec)
        1 File "mem_test.ml", line X, characters X: memcmp greater (X.X sec)
        1 File "mem_test.ml", line X, characters X: memcmp less (X.X sec)
        1 File "mem_test.ml", line X, characters X: memcmp with offset (X.X sec)
        1 File "mem_test.ml", line X, characters X: memcpy mem to mem (X.X sec)
        1 File "mem_test.ml", line X, characters X: memcpy mem to mem partial (X.X sec)
        1 File "mem_test.ml", line X, characters X: null / is_null (X.X sec)
        1 File "mem_test.ml", line X, characters X: roundtrip head padded (X.X sec)
        1 File "mem_test.ml", line X, characters X: roundtrip tail padded (X.X sec)
       80 File "mem_test.ml", line X, characters X: run tests (X.X sec)
        4 File "mem_test.ml", line X, characters X: sanity check (X.X sec)
        1 File "mem_test.ml", line X, characters X: set_head_padded_fixed_string (X.X sec)
        1 File "mem_test.ml", line X, characters X: set_head_padded_fixed_string exact fit (X.X sec)
        1 File "mem_test.ml", line X, characters X: set_tail_padded_fixed_string (X.X sec)
        1 File "mem_test.ml", line X, characters X: set_tail_padded_fixed_string exact fit (X.X sec)
        1 File "mem_test.ml", line X, characters X: test [Compare_address] against [compare_address] (X.X sec)
        1 File "mem_test.ml", line X, characters X: test [sub] against [add] (X.X sec)
        1 File "mem_test.ml", line X, characters X: to/of ocaml value (X.X sec)
       96 File "buf_test.ml", line X, characters X: run tests of [get] [set] (X.X sec)
       16 File "buf_test.ml", line X, characters X: run tests of [sub] [advance] [resize] (X.X sec)
        1 File "buf_test.ml", line X, characters X: sanity check (X.X sec)

As a meta-test of this approach, ensure that tests in functors that don't get
called don't show up in this printout:

  $ ./inline_tests_runner -list-test-names -partition functor_that_never_runs
