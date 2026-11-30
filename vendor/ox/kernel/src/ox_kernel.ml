module Box = Box
module Boxed = Boxed
module Sized = Sized
module Vnit = Vnit
module I8 = I8
module U8 = U8
module I16 = I16
module U16 = U16
module I32 = I32
module U32 = U32
module I64 = I64
module U64 = U64
module Isize = Isize
module Int_intf = Int_intf
module F32 = F32
module F64 = F64
module UFO = F64.Option
module Pct = Percent_u
module Idx = Idx
module Ptr = Ptr
module Addr = Addr
module Slice = Slice

exception Overflow = Int_intf.Overflow

module Ox_stable = struct
  module F64 = F64.Stable
  module UFO = UFO.Stable
  module F32 = F32.Stable
  module Pct = Pct.Stable
  module I32 = I32.Stable
  module I64 = I64.Stable
  module Isize = Isize.Stable
end

[%%template
[@@@kind.default k = ((value_or_null & bits64) & word)]

type ('a : k) box = ('a Box.t[@kind k])]

type ('a : value, 'b : any) boxed = ('a, 'b) Boxed.t
type (+'a : any) sized = 'a Sized.t

type vnit = Vnit.t
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

type i8 = I8.t
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

type u8 = U8.t
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

type i16 = I16.t
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

type u16 = U16.t
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

type i32 = I32.t
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

type u32 = U32.t
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

type i64 = I64.t
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

type u64 = U64.t
[@@deriving compare ~localize, equal ~localize, globalize, sexp_of, quickcheck]

type isize = Isize.t
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

type f32 = F32.t
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

type f64 = F64.t
[@@deriving compare ~localize, equal ~localize, globalize, sexp ~stackify, quickcheck]

let typerep_of_f64 = F64.typerep_of_t
let typerep_of_i64 = I64.typerep_of_t
let typerep_of_i32 = I32.typerep_of_t
let typerep_of_isize = Isize.typerep_of_t

type ('a : value_or_null, +'b : any) idx_imm = ('a, 'b) Idx.Imm.t
type (+'a : any) ptr_imm = 'a Ptr.Imm.t
type (+'a : any) addr_imm = 'a Addr.Imm.t
type (+'a : any) slice_imm = 'a Slice.Imm.t
type ('a : value_or_null, 'b : any) idx = ('a, 'b) Idx.t
type ('a : any) ptr = 'a Ptr.t
type ('a : any) addr = 'a Addr.t
type ('a : any) slice = 'a Slice.t

(*_ Bring types for [[@kind k]] templates into scope, for [k <> value_or_null]. *)
[%%template
[@@@kind.default k = (base_non_value, bits8, bits16, void)]

type (+'a : any) addr_imm = 'a Addr.Imm.t
type (+'a : any) slice_imm = 'a Slice.Imm.t
type ('a : k) addr = 'a Addr.t
type ('a : k) slice = 'a Slice.t]

(*_ Bring derivers for [[@kind k]] templates into scope, including [k = value_or_null]. *)
[%%template
[@@@kind k = (base_or_null, bits8, bits16, void)]

[%%rederive
  type ('a : k) addr_imm = ('a Addr.Imm.t[@kind k])
  [@@kind k] [@@deriving compare ~localize, equal ~localize, sexp_of ~stackify]]

[%%rederive
  type ('a : k) addr = ('a Addr.t[@kind k])
  [@@kind k] [@@deriving compare ~localize, equal ~localize, sexp_of ~stackify]]]

[%%template
[@@@kind k = (base_or_null, bits8, bits16)]

[%%rederive
  type ('a : k) slice_imm = ('a Slice.Imm.t[@kind k])
  [@@kind k] [@@deriving compare ~localize, equal ~localize, sexp_of ~stackify]]

[%%rederive
  type ('a : k) slice = ('a Slice.t[@kind k])
  [@@kind k] [@@deriving compare ~localize, equal ~localize, sexp_of ~stackify]]]

(*_ [void] slices have no [sexp_of_t]. *)
[%%template
[@@@kind k = void]

[%%rederive
  type ('a : k) slice_imm = ('a Slice.Imm.t[@kind k])
  [@@kind k] [@@deriving compare ~localize, equal ~localize]]

[%%rederive
  type ('a : k) slice = ('a Slice.t[@kind k])
  [@@kind k] [@@deriving compare ~localize, equal ~localize]]]
