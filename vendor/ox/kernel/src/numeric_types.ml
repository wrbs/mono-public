(* Expose short [Ox]-style names for the builtin numeric types so that we can use them in
   all the numeric modules in this library without creating dependency cycles.

   Note the unsigned integers are not spelled with #, since they do not have corresponding
   boxed types. *)

type isize = nativeint_u
type i64 = int64_u
type i32 = int32_u
type i16 = int16#
type i8 = int8#
type usize = unativeint_u
type u64 = uint64_u
type u32 = uint32_u
type u16 = uint16_u
type u8 = uint8_u
type f64 = float#
type f32 = float32_u
