module type Getters = sig
  val get : Bigstringaf.t @ local -> int -> char

  val get_int16_le : Bigstringaf.t @ local -> int -> int
  val get_int16_sign_extended_le : Bigstringaf.t @ local -> int -> int
  val get_int32_le : Bigstringaf.t @ local -> int -> int32
  val get_int64_le : Bigstringaf.t @ local -> int -> int64

  val get_int16_be : Bigstringaf.t @ local -> int -> int
  val get_int16_sign_extended_be : Bigstringaf.t @ local -> int -> int
  val get_int32_be : Bigstringaf.t @ local -> int -> int32
  val get_int64_be : Bigstringaf.t @ local -> int -> int64
end

module type Setters = sig
  val set : Bigstringaf.t @ local -> int -> char -> unit

  val set_int16_le : Bigstringaf.t @ local -> int -> int -> unit
  val set_int32_le : Bigstringaf.t @ local -> int -> int32 -> unit
  val set_int64_le : Bigstringaf.t @ local -> int -> int64 -> unit

  val set_int16_be : Bigstringaf.t @ local -> int -> int -> unit
  val set_int32_be : Bigstringaf.t @ local -> int -> int32 -> unit
  val set_int64_be : Bigstringaf.t @ local -> int -> int64 -> unit
end

module type Blit = sig
  val blit : Bigstringaf.t @ local -> src_off:int -> Bigstringaf.t @ local -> dst_off:int -> len:int -> unit
  val blit_from_string : String.t @ local -> src_off:int -> Bigstringaf.t @ local -> dst_off:int -> len:int -> unit
  val blit_from_bytes  : Bytes.t @ local  -> src_off:int -> Bigstringaf.t @ local -> dst_off:int -> len:int -> unit

  val blit_to_bytes : Bigstringaf.t @ local -> src_off:int -> Bytes.t @ local -> dst_off:int -> len:int -> unit
end

module type Memcmp = sig
  val memcmp : Bigstringaf.t @ local -> int -> Bigstringaf.t @ local -> int -> int -> int
  val memcmp_string : Bigstringaf.t @ local -> int -> String.t @ local -> int -> int -> int
end

module type Memchr = sig
  val memchr : Bigstringaf.t @ local -> int -> char -> int -> int
end
