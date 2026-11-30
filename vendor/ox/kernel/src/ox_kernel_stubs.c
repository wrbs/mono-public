#include <assert.h>
#include <stdint.h>
#include <caml/mlvalues.h>
#include <caml/fail.h>

/* [__weak] because these stubs are already in [ocaml_intrinsics] */
intnat caml_native_pointer_of_value __attribute__((__weak__));
value caml_native_pointer_to_value __attribute__((__weak__));

/* [__weak] because this stub is in the runtime */
CAMLprim value caml_no_bytecode_impl(void) __attribute__((__weak__));

/* Provided because optimized builds of tests fully link the bc object along
 * the way to generating JSOO/WASMOO artifacts. These primitives never run. */


CAMLprim value ox_idx_equal(void) { return caml_no_bytecode_impl(); }
CAMLprim value ox_null_offset(void) { return caml_no_bytecode_impl(); }
CAMLprim value ox_get_initial_idx(void) { return caml_no_bytecode_impl(); }
CAMLprim value ox_idx_advance(void) { return caml_no_bytecode_impl(); }
CAMLprim value ox_idx_last_component(void) { return caml_no_bytecode_impl(); }
CAMLprim value ox_string_idx(void) { return caml_no_bytecode_impl(); }
CAMLprim value ox_bytes_idx(void) { return caml_no_bytecode_impl(); }
CAMLprim value ox_bigarray1_idx(void) { return caml_no_bytecode_impl(); }

/* like [caml_no_bytecode_impl], but for native code */
CAMLprim void ox_no_native_impl(void) {
  caml_failwith("No native implementation provided for this external");
}

// The following stubs are never used: in OxCaml native code (both amd64 and arm64), they
// are builtins, and otherwise we use OCaml implementations.

#define BUILTIN(name)                                                                    \
  void name() {                                                                          \
    assert(!"Didn't use [@@builtin] intrinsic.");                                        \
    abort();                                                                             \
  }

// These are here, not in ocaml_intrinsics_kernel, because ocaml_intrinsics_kernel is
// upstream compatible and lacks int8 or int16 support
BUILTIN(caml_csel_int8_untagged)
BUILTIN(caml_int8_clz)
BUILTIN(caml_int8_clz_untagged_to_untagged)
BUILTIN(caml_int8_ctz)
BUILTIN(caml_int8_ctz_untagged_to_untagged)
BUILTIN(caml_int8_popcnt)
BUILTIN(caml_int8_popcnt_untagged_to_untagged)
BUILTIN(caml_int8_shift_left_by_int8)
BUILTIN(caml_int8_shift_left_by_int8_untagged)
BUILTIN(caml_int8_shift_right_by_int8)
BUILTIN(caml_int8_shift_right_by_int8_untagged)
BUILTIN(caml_int8_shift_right_logical_by_int8)
BUILTIN(caml_int8_shift_right_logical_by_int8_untagged)

BUILTIN(caml_csel_int16_untagged)
BUILTIN(caml_int16_clz)
BUILTIN(caml_int16_clz_untagged_to_untagged)
BUILTIN(caml_int16_ctz)
BUILTIN(caml_int16_ctz_untagged_to_untagged)
BUILTIN(caml_int16_popcnt)
BUILTIN(caml_int16_popcnt_untagged_to_untagged)
BUILTIN(caml_int16_shift_left_by_int16)
BUILTIN(caml_int16_shift_left_by_int16_untagged)
BUILTIN(caml_int16_shift_right_by_int16)
BUILTIN(caml_int16_shift_right_by_int16_untagged)
BUILTIN(caml_int16_shift_right_logical_by_int16)
BUILTIN(caml_int16_shift_right_logical_by_int16_untagged)
