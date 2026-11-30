open! Import

(** Destruct a ptr/addr to an unboxed record into ptrs/addrs deepened into its fields:
    {[
      let%ptr #{ a; b } = ptr_expr in
      ...
    ]} *)
module Unboxed : Common.Extension

(** Destruct a boxed record into ptrs/addrs into its fields (like [of_idx]):
    {[
      let%ptr { a; b } = record_expr in
      ...
    ]} *)
module Boxed : Common.Extension
