#include <caml/mlvalues.h>
#include "ox_kernel.h"

intnat ox_slice_len(__attribute__((unused)) value _v_base,
                    __attribute__((unused)) int64_t _offset, intnat len) {
  Assert_ox_types_v1;
  return len;
}

/* [__weak] because these stubs are already in [ocaml_intrinsics] */
intnat caml_native_pointer_of_value __attribute__((__weak__));
value caml_native_pointer_to_value __attribute__((__weak__));
