open! Base
open! Ox

(* We generate the interface of [Ox] by copying and mechanically editing the interface of
   [Ox_kernel]. Part of that process requires ensuring the compiler knows about the type
   equalities between the [Ox] and [Ox_kernel] versions of types. We make sure here that
   the constructor and record field names of those types are also in scope in [Ox]. *)

let _make_a_bigarray_kind_kernel = Ox_kernel.Slice.Bigarray_kind.I8
let _make_a_bigarray_kind = Ox.Slice.Bigarray_kind.I8
let _get_slice_len_kernel slice = slice.#Ox_kernel.Slice.len
let _get_slice_len slice = slice.#Ox.Slice.len
