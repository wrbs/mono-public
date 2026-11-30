#include "caml/memory.h"
#include "caml/misc.h"
#include "caml/mlvalues.h"
#include "caml/signals.h"
#include "caml/custom.h"

#include <stdatomic.h>
#include <stdint.h>
#include <limits.h>
#include <unistd.h>

#ifdef __APPLE__
// macOS ulock API declarations (private but stable API used by libc++)
#define UL_COMPARE_AND_WAIT 1
#define ULF_WAKE_ALL 0x00000100
extern int __ulock_wait(uint32_t operation, void *addr, uint64_t value, uint32_t timeout);
extern int __ulock_wake(uint32_t operation, void *addr, uint64_t wake_value);
#else
#include <sys/syscall.h>
#include <linux/futex.h>
#endif

// On macOS, the __ulock functions operate on 64-bit values.
#ifdef __APPLE__
typedef uint64_t futex_word_t;
#else
typedef uint32_t futex_word_t;
#endif

#define Futex_val(v_futex) (*(_Atomic futex_word_t **)(Data_custom_val(v_futex)))

// See [await_blocking_futex.ml] for documentation for these functions.

static void futex_finalize(value v_futex) {
  _Atomic futex_word_t *futex = Futex_val(v_futex);
  caml_stat_free(futex);
}

static struct custom_operations futex_t_ops = {
    "await_blocking_futex",     futex_finalize,
    custom_compare_default,     custom_hash_default,
    custom_serialize_default,   custom_deserialize_default,
    custom_compare_ext_default, custom_fixed_length_default};

CAMLprim value await_blocking_futex_create(value v_unit) {
  CAMLparam1(v_unit);
  CAMLlocal1(v_futex);

  v_futex = caml_alloc_custom_mem(&futex_t_ops, sizeof(_Atomic futex_word_t *),
                                  sizeof(_Atomic futex_word_t));
  Futex_val(v_futex) = NULL;

  _Atomic futex_word_t *futex = caml_stat_alloc(sizeof(futex_word_t));
  Futex_val(v_futex) = futex;
  *futex = 0;

  CAMLreturn(v_futex);
}

CAMLprim value await_blocking_futex_count(value v_futex) {
  CAMLparam0(); // We do not block or allocate.

  _Atomic futex_word_t *futex = Futex_val(v_futex);

  CAMLreturn(Val_long(atomic_load_explicit(futex, memory_order_acquire)));
}

CAMLprim value await_blocking_futex_wait(value v_futex, value v_count /* immediate */) {
  CAMLparam1(v_futex);

  _Atomic futex_word_t *futex = Futex_val(v_futex);

  caml_enter_blocking_section();
#ifdef __APPLE__
  __ulock_wait(UL_COMPARE_AND_WAIT, futex, (futex_word_t)Long_val(v_count), 0);
#else
  syscall(SYS_futex, futex, FUTEX_WAIT_PRIVATE, (futex_word_t)Long_val(v_count), NULL);
#endif
  caml_leave_blocking_section();

  CAMLreturn(Val_long(atomic_load_explicit(futex, memory_order_acquire)));
}

CAMLprim value await_blocking_futex_signal(value v_futex) {
  CAMLparam0(); // We do not block or allocate.

  _Atomic futex_word_t *futex = Futex_val(v_futex);

  // The futex counter could theoretically wrap around, but that should be practically
  // impossible, because an increment is done at most once per allocated trigger.
  atomic_fetch_add_explicit(futex, 1, memory_order_relaxed);

  // When using a futex per thread there should be at most one thread blocked on a futex,
  // but we broadcast anyway, because it should not slow things down and allows the
  // approach to work even with a shared futex.
#ifdef __APPLE__
  __ulock_wake(UL_COMPARE_AND_WAIT | ULF_WAKE_ALL, futex, 0);
#else
  syscall(SYS_futex, futex, FUTEX_WAKE_PRIVATE, INT_MAX /* broadcast */);
#endif

  CAMLreturn(Val_unit);
}
