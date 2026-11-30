#define CAML_INTERNALS

#include <caml/mlvalues.h>

#ifdef OXCAML_RUNTIME

#include <stdbool.h>
#include <pthread.h>
#include <errno.h>

#include <caml/domain.h>
#include <caml/fiber.h>
#include <caml/memory.h>
#include <caml/callback.h>
#include <caml/dynamic.h>

static value heartbeat_dyn;
static value heartbeat_callback;

static void (*existing_domain_tick_hook)(void);

static void parallel_domain_tick_hook() {
  value pointer = caml_dynamic_get(heartbeat_dyn);
  caml_callback(heartbeat_callback, pointer);

  if (existing_domain_tick_hook) {
    existing_domain_tick_hook();
  }
}

CAMLprim value parallel_create_dynamic(value unit) {
  CAMLparam1(unit);
  CAMLlocal1(val);

  val = caml_dynamic_make(unit);

  CAMLreturn(val);
}

CAMLprim value parallel_unsafe_set_dynamic(value dyn, value val) {
  CAMLparam2(dyn, val);

  caml_dynamic_push(dyn, val);

  CAMLreturn(Val_unit);
}

CAMLprim value parallel_setup_heartbeat(value dyn, value callback) {
  CAMLparam2(dyn, callback);

  heartbeat_dyn = dyn;
  heartbeat_callback = callback;
  caml_register_generational_global_root(&heartbeat_dyn);
  caml_register_generational_global_root(&heartbeat_callback);

  CAMLreturn(Val_unit);
}

/* This is separate from `parallel_setup_heartbeat` so we can wait to run it until after
   running [caml_thread_initialize], which also sets [caml_domain_tick_hook].

   Must only be called once per process. */
CAMLprim value parallel_setup_tick_hook(value unit) {
  (void)unit;
  existing_domain_tick_hook = caml_domain_tick_hook;
  caml_domain_tick_hook = &parallel_domain_tick_hook;
  return Val_unit;
}

#else /* OXCAML_RUNTIME */

CAMLprim value parallel_create_dynamic(__attribute__((unused)) value dyn) {
  return Val_unit;
}

CAMLprim value parallel_unsafe_set_dynamic(__attribute__((unused)) value dyn,
                                           __attribute__((unused)) value val) {
  return Val_unit;
}

CAMLprim value parallel_setup_heartbeat(__attribute__((unused)) value dyn,
                                        __attribute__((unused)) value callback) {
  return Val_unit;
}

CAMLprim value parallel_setup_tick_hook(__attribute__((unused)) value unit) {
  return Val_unit;
}

#endif
