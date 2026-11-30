#ifndef OX_KERNEL_H
#define OX_KERNEL_H

/* In the spirit of [Assert_mixed_block_layout_v*]: C code that depends on the
 * representation of [Ox] types (e.g. [slice = { ptr; len }]) should include
 * this macro, so that we can audit C stubs if we ever decide to change the
 * representations of Ox types. */
#define Assert_ox_types_v1 _Static_assert(1, "")
#endif
