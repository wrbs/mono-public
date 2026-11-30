#pragma once

#ifndef UNIQUE_H
#define UNIQUE_H

/** C accessors for [Unique]. All functions must be called with the OCaml runtime
 * lock held. Callers are responsible for obeying the OCaml types and modes
 * documented below.
 *
 * As an example, when invoking a function which takes a [@ unique] value as
 * its argument, do not reuse the given argument afterwards.
 */

#include <assert.h>
#include <stdbool.h>

#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#ifdef __cplusplus
extern "C" {
#endif

/* When making changes to the [Unique.Ref.t] type, this code must be updated accordingly.
 */

enum unique_ref_field { UNIQUE_REF_CONTENTS = 0 };

/** Create a new [Unique.Ref.t], like [Unique.Ref.make].
 */
static inline value /* 'a Unique.Ref.t @ unique */
unique_ref_make(value /* 'a @ once unique */ a) {
  CAMLparam1(a);

  value t = caml_alloc_small(1, 0);
  Field(t, UNIQUE_REF_CONTENTS) = a;

  CAMLreturn(t);
}

/** Extract the value from a [Unique.Ref.t], like [Unique.Ref.get].
 *
 * This destroys the given value, which may no longer be used when
 * this function returns.
 */
static inline value /* 'a @ once unique */
unique_ref_get(value /* 'a Unique.Ref.t @ local unique */ t) {
  return Field(t, UNIQUE_REF_CONTENTS);
}

/** Override the value stored in a [Unique.Ref.t], like [Unique.Ref.set].
 */
static inline void unique_ref_set(value /* 'a Unique.Ref.t @ local */ t,
                                  value /* 'a @ once unique */ a) {
  caml_modify_local(t, UNIQUE_REF_CONTENTS, a);
}

/** Extract the value from a [Unique.Ref.t], replacing it with a new value,
 * like [Unique.Ref.exchange].
 */
static inline value /* 'a @ once unique */
unique_ref_exchange(value /* 'a Unique.Ref.t @ local */ t,
                    value /* 'a @ once unique */ a) {
  value old = Field(t, UNIQUE_REF_CONTENTS);
  unique_ref_set(t, a);

  return old;
}

/** Create a [Unique.Once.t], like [Unique.Once.make].
 *
 * The given value may not be [Val_null], since [Unique.Once.t] can
 * only hold values of kind [value], not [value_or_null].
 */
static inline value /* 'a Unique.Once.t @ unique */
unique_once_make(value /* 'a @ once unique */ a) {
  assert(a != Val_null);
  return unique_ref_make(Val_this(a));
}

/** Return the value stored in a [Unique.Once.t], or [Val_null] if it was
 * already accessed, like [Unique.Once.take_or_null].
 */
static inline value /* 'a or_null @ once unique */
unique_once_take_or_null(value /* 'a Unique.Once.t @ local */ t) {
  return unique_ref_exchange(t, Val_null);
}

/** Check whether or not a [Unique.Once.t] value has already been taken,
 * like [Unique.Once.is_taken].
 */
static inline bool unique_once_is_taken(value /* 'a Unique.Once.t @ local */ t) {
  return Field(t, UNIQUE_REF_CONTENTS) == Val_null;
}

#ifdef __cplusplus
}
#endif

#endif /* UNIQUE_H */
