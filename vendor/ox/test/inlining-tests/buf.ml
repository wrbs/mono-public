open! Base
open! Ox

type t = Buf.t = private
  #{ mem : Mem.t
   ; len : Isize.t
   }

let length t = (Buf.length [@inlined]) t
let alloc_stack ~len = exclave_ (Buf.alloc_stack [@inlined]) ~len

[%%template
[@@@mode.default l = (global, local), v = (read_write, read, write)]

let mem t = (Buf.mem [@mode l v] [@inlined]) t [@exclave_if_local l]

[@@@kind_set.define s_kinds = (base_or_null, bits8, bits16, void, bits64 & bits64)]

let magic_of_slice slice =
  (Buf.magic_of_slice [@kind k] [@mode l v] [@inlined]) slice [@exclave_if_local l]
[@@kind k = s_kinds]
;;

let magic_to_slice_trunc t =
  (Buf.magic_to_slice_trunc [@kind k] [@mode l v] [@inlined]) t [@exclave_if_local l]
[@@kind k = s_kinds]
;;

let magic_to_slice t =
  (Buf.magic_to_slice [@kind k] [@mode l v] [@inlined]) t [@exclave_if_local l]
[@@kind k = s_kinds]
;;

let of_slice slice = (Buf.of_slice [@mode l v] [@inlined]) slice [@exclave_if_local l]
let to_slice t = (Buf.to_slice [@mode l v] [@inlined]) t [@exclave_if_local l]

let unsafe_create mem ~len =
  (Buf.unsafe_create [@mode l v] [@inlined]) mem ~len [@exclave_if_local l]
;;]

[%%template
[@@@alloc.default a = (heap, stack)]

let to_bytes t = (Buf.to_bytes [@alloc a] [@inlined]) t [@exclave_if_stack a]
let to_string t = (Buf.to_string [@alloc a] [@inlined]) t [@exclave_if_stack a]]

[%%template
[@@@mode.default v = (read_write, read, write)]

let unsafe_globalize t = (Buf.unsafe_globalize [@mode v] [@inlined]) t]

module Unchecked = struct
  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let sub t ~pos ~len =
    (Buf.Unchecked.sub [@mode l v] [@inlined]) t ~pos ~len [@exclave_if_local l]
  ;;

  let advance t ~pos =
    (Buf.Unchecked.advance [@mode l v] [@inlined]) t ~pos [@exclave_if_local l]
  ;;

  let resize t ~len =
    (Buf.Unchecked.resize [@mode l v] [@inlined]) t ~len [@exclave_if_local l]
  ;;]

  let get_i8 t i = (Buf.Unchecked.get_i8 [@inlined]) t i
  let get_u8 t i = (Buf.Unchecked.get_u8 [@inlined]) t i
  let get_i16 t i = (Buf.Unchecked.get_i16 [@inlined]) t i
  let get_i32 t i = (Buf.Unchecked.get_i32 [@inlined]) t i
  let get_i64 t i = (Buf.Unchecked.get_i64 [@inlined]) t i
  let get_f32 t i = (Buf.Unchecked.get_f32 [@inlined]) t i
  let get_f64 t i = (Buf.Unchecked.get_f64 [@inlined]) t i
  let set_i8 t i x = (Buf.Unchecked.set_i8 [@inlined]) t i x
  let set_u8 t i x = (Buf.Unchecked.set_u8 [@inlined]) t i x
  let set_i16 t i x = (Buf.Unchecked.set_i16 [@inlined]) t i x
  let set_i32 t i x = (Buf.Unchecked.set_i32 [@inlined]) t i x
  let set_i64 t i x = (Buf.Unchecked.set_i64 [@inlined]) t i x
  let set_f32 t i x = (Buf.Unchecked.set_f32 [@inlined]) t i x
  let set_f64 t i x = (Buf.Unchecked.set_f64 [@inlined]) t i x
end

module Checked = struct
  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let sub t ~pos ~len =
    (Buf.Checked.sub [@mode l v] [@inlined]) t ~pos ~len [@exclave_if_local l]
  ;;

  let advance t ~pos =
    (Buf.Checked.advance [@mode l v] [@inlined]) t ~pos [@exclave_if_local l]
  ;;

  let resize t ~len =
    (Buf.Checked.resize [@mode l v] [@inlined]) t ~len [@exclave_if_local l]
  ;;]

  let get_i8 t i = (Buf.Checked.get_i8 [@inlined]) t i
  let get_u8 t i = (Buf.Checked.get_u8 [@inlined]) t i
  let get_i16 t i = (Buf.Checked.get_i16 [@inlined]) t i
  let get_i32 t i = (Buf.Checked.get_i32 [@inlined]) t i
  let get_i64 t i = (Buf.Checked.get_i64 [@inlined]) t i
  let get_f32 t i = (Buf.Checked.get_f32 [@inlined]) t i
  let get_f64 t i = (Buf.Checked.get_f64 [@inlined]) t i
  let set_i8 t i x = (Buf.Checked.set_i8 [@inlined]) t i x
  let set_u8 t i x = (Buf.Checked.set_u8 [@inlined]) t i x
  let set_i16 t i x = (Buf.Checked.set_i16 [@inlined]) t i x
  let set_i32 t i x = (Buf.Checked.set_i32 [@inlined]) t i x
  let set_i64 t i x = (Buf.Checked.set_i64 [@inlined]) t i x
  let set_f32 t i x = (Buf.Checked.set_f32 [@inlined]) t i x
  let set_f64 t i x = (Buf.Checked.set_f64 [@inlined]) t i x
end

[%%template
[@@@kind.default k = (base_or_null, bits8, bits16, void)]
[@@@mode.default v = (read_write, read, write), o = (many, once), u = (aliased, unique)]

let with_bigstring buf ~f = (Buf.with_bigstring [@kind k] [@mode v o u] [@inlined]) buf ~f]

module Isize = struct
  type nonrec t = t = private
    #{ mem : Mem.t
     ; len : Isize.t
     }

  let length t = (Buf.Isize.length [@inlined]) t
  let alloc_stack ~len = exclave_ (Buf.Isize.alloc_stack [@inlined]) ~len

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let mem t = (Buf.Isize.mem [@mode l v] [@inlined]) t [@exclave_if_local l]

  [@@@kind_set.define s_kinds = (base_or_null, bits8, bits16, void, bits64 & bits64)]

  let magic_of_slice slice =
    (Buf.Isize.magic_of_slice [@kind k] [@mode l v] [@inlined])
      slice [@exclave_if_local l]
  [@@kind k = s_kinds]
  ;;

  let magic_to_slice_trunc t =
    (Buf.Isize.magic_to_slice_trunc [@kind k] [@mode l v] [@inlined])
      t [@exclave_if_local l]
  [@@kind k = s_kinds]
  ;;

  let magic_to_slice t =
    (Buf.Isize.magic_to_slice [@kind k] [@mode l v] [@inlined]) t [@exclave_if_local l]
  [@@kind k = s_kinds]
  ;;

  let of_slice slice =
    (Buf.Isize.of_slice [@mode l v] [@inlined]) slice [@exclave_if_local l]
  ;;

  let to_slice t = (Buf.Isize.to_slice [@mode l v] [@inlined]) t [@exclave_if_local l]

  let unsafe_create mem ~len =
    (Buf.Isize.unsafe_create [@mode l v] [@inlined]) mem ~len [@exclave_if_local l]
  ;;]

  [%%template
  [@@@alloc.default a = (heap, stack)]

  let to_bytes t = (Buf.Isize.to_bytes [@alloc a] [@inlined]) t [@exclave_if_stack a]
  let to_string t = (Buf.Isize.to_string [@alloc a] [@inlined]) t [@exclave_if_stack a]]

  [%%template
  [@@@mode.default v = (read_write, read, write)]

  let unsafe_globalize t = (Buf.Isize.unsafe_globalize [@mode v] [@inlined]) t]

  module Unchecked = struct
    [%%template
    [@@@mode.default l = (global, local), v = (read_write, read, write)]

    let sub t ~pos ~len =
      (Buf.Isize.Unchecked.sub [@mode l v] [@inlined]) t ~pos ~len [@exclave_if_local l]
    ;;

    let advance t ~pos =
      (Buf.Isize.Unchecked.advance [@mode l v] [@inlined]) t ~pos [@exclave_if_local l]
    ;;

    let resize t ~len =
      (Buf.Isize.Unchecked.resize [@mode l v] [@inlined]) t ~len [@exclave_if_local l]
    ;;]

    let get_i8 t i = (Buf.Isize.Unchecked.get_i8 [@inlined]) t i
    let get_u8 t i = (Buf.Isize.Unchecked.get_u8 [@inlined]) t i
    let get_i16 t i = (Buf.Isize.Unchecked.get_i16 [@inlined]) t i
    let get_i32 t i = (Buf.Isize.Unchecked.get_i32 [@inlined]) t i
    let get_i64 t i = (Buf.Isize.Unchecked.get_i64 [@inlined]) t i
    let get_f32 t i = (Buf.Isize.Unchecked.get_f32 [@inlined]) t i
    let get_f64 t i = (Buf.Isize.Unchecked.get_f64 [@inlined]) t i
    let set_i8 t i x = (Buf.Isize.Unchecked.set_i8 [@inlined]) t i x
    let set_u8 t i x = (Buf.Isize.Unchecked.set_u8 [@inlined]) t i x
    let set_i16 t i x = (Buf.Isize.Unchecked.set_i16 [@inlined]) t i x
    let set_i32 t i x = (Buf.Isize.Unchecked.set_i32 [@inlined]) t i x
    let set_i64 t i x = (Buf.Isize.Unchecked.set_i64 [@inlined]) t i x
    let set_f32 t i x = (Buf.Isize.Unchecked.set_f32 [@inlined]) t i x
    let set_f64 t i x = (Buf.Isize.Unchecked.set_f64 [@inlined]) t i x
  end

  module Checked = struct
    [%%template
    [@@@mode.default l = (global, local), v = (read_write, read, write)]

    let sub t ~pos ~len =
      (Buf.Isize.Checked.sub [@mode l v] [@inlined]) t ~pos ~len [@exclave_if_local l]
    ;;

    let advance t ~pos =
      (Buf.Isize.Checked.advance [@mode l v] [@inlined]) t ~pos [@exclave_if_local l]
    ;;

    let resize t ~len =
      (Buf.Isize.Checked.resize [@mode l v] [@inlined]) t ~len [@exclave_if_local l]
    ;;]

    let get_i8 t i = (Buf.Isize.Checked.get_i8 [@inlined]) t i
    let get_u8 t i = (Buf.Isize.Checked.get_u8 [@inlined]) t i
    let get_i16 t i = (Buf.Isize.Checked.get_i16 [@inlined]) t i
    let get_i32 t i = (Buf.Isize.Checked.get_i32 [@inlined]) t i
    let get_i64 t i = (Buf.Isize.Checked.get_i64 [@inlined]) t i
    let get_f32 t i = (Buf.Isize.Checked.get_f32 [@inlined]) t i
    let get_f64 t i = (Buf.Isize.Checked.get_f64 [@inlined]) t i
    let set_i8 t i x = (Buf.Isize.Checked.set_i8 [@inlined]) t i x
    let set_u8 t i x = (Buf.Isize.Checked.set_u8 [@inlined]) t i x
    let set_i16 t i x = (Buf.Isize.Checked.set_i16 [@inlined]) t i x
    let set_i32 t i x = (Buf.Isize.Checked.set_i32 [@inlined]) t i x
    let set_i64 t i x = (Buf.Isize.Checked.set_i64 [@inlined]) t i x
    let set_f32 t i x = (Buf.Isize.Checked.set_f32 [@inlined]) t i x
    let set_f64 t i x = (Buf.Isize.Checked.set_f64 [@inlined]) t i x
  end

  [%%template
  [@@@kind.default k = (base_or_null, bits8, bits16, void)]
  [@@@mode.default v = (read_write, read, write), o = (many, once), u = (aliased, unique)]

  let with_bigstring buf ~f =
    (Buf.Isize.with_bigstring [@kind k] [@mode v o u] [@inlined]) buf ~f
  ;;]
end
