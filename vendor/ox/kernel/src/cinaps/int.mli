open! Base

type signedness =
  | Signed
  | Unsigned

type sig_or_struct =
  | Sig
  | Struct

(** Generates bindings for basic conversion and deriver functions for integers of size 8,
    16, and 32 (though for [int32] does not generate conversions to/from [int], as those
    take a unique shape) *)
val generate
  :  module_name:string
  -> size_bits:int
  -> literal_suffix:string
  -> signedness
  -> include_constants:bool
  -> unit

type int_desc

val i8_desc : int_desc
val u8_desc : int_desc
val i16_desc : int_desc
val u16_desc : int_desc
val i32_desc : int_desc
val u32_desc : int_desc
val i64_desc : int_desc
val u64_desc : int_desc
val isize_desc : int_desc
val usize_desc : int_desc

(** Generates bindings for constants, primitives, and intrinsics for the given int type.
    These bindings are organized in submodules meant to be [include]d to build user-facing
    int modules. *)
val generate0 : int_desc -> sig_or_struct -> unit
