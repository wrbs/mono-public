open! Base
open! Ox_reexport

[%%template
[@@@kind_set.define s_kinds = (base_or_null, bits8, bits16, void, bits64 & bits64)]

module Isize = struct
  module Mem = Mem.Isize

  type t : (bits64 & word) mod external_ many stateless unyielding =
    #{ mem : Mem.t
     ; len : Isize.t
     }

  let[@inline] length t = t.#len
  let[@inline] mem t = t.#mem [@@mode l = (global, local), v = (read, write, read_write)]

  let[@inline] alloc_stack ~len = exclave_
    #{ mem = (Mem.alloc_stack [@inlined]) ~len; len }
  ;;

  let[@cold] raise_fractional_len ~len ~elt_len =
    match
      (Printf.invalid_argf
         "magic_to_slice: slice had length %s, but expected to be a multiple of %s"
         (Isize.to_string_hum len)
         (Isize.to_string_hum elt_len)
         ()
       : Nothing.t)
    with
    | _ -> .
  ;;

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]
  [@@@kind.default k = s_kinds]

  open Isize.O

  let[@inline] magic_of_slice (#{ ptr; len } : _ Slice.Ext.t) =
    #{ mem = (Mem.of_ptr [@mode v]) ptr
     ; len = len * (Ptr.Isize.Ext.array_element_size_in_bytes [@kind k] [@inlined]) ptr
     }
    [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;

  let[@inline] magic_to_slice_trunc #{ mem; len } =
    (let ptr = (Mem.to_ptr [@mode v]) mem in
     let elt_len = (Ptr.Isize.Ext.array_element_size_in_bytes [@kind k] [@inlined]) ptr in
     let len = len / elt_len in
     (Slice.Isize.Ext.unsafe_of_ptr [@mode l v] [@inlined]) ptr ~len)
    [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;

  let magic_to_slice #{ mem; len } =
    (let ptr = (Mem.to_ptr [@mode v]) mem in
     let elt_len = (Ptr.Isize.Ext.array_element_size_in_bytes [@kind k] [@inlined]) ptr in
     if rem len elt_len <> #0n
     then raise_fractional_len ~len ~elt_len
     else (
       let len = len / elt_len in
       (Slice.Isize.Ext.unsafe_of_ptr [@mode l v] [@inlined]) ptr ~len))
    [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;]

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let[@inline] of_slice slice =
    (magic_of_slice [@kind bits8] [@mode l v] [@inlined]) slice [@exclave_if_local l]
  ;;

  let[@inline] to_slice t =
    (magic_to_slice_trunc [@kind bits8] [@mode l v] [@inlined]) t [@exclave_if_local l]
  ;;

  let[@inline] unsafe_create mem ~len = #{ mem; len }]

  [%%template
  [@@@alloc.default a = (heap, stack)]

  let[@inline] to_bytes #{ mem; len } =
    (Mem.get_bytes [@alloc a] [@inlined]) mem ~len [@exclave_if_stack a]
  ;;

  let[@inline] to_string #{ mem; len } =
    (Mem.get_string [@alloc a] [@inlined]) mem ~len [@exclave_if_stack a]
  ;;]

  [%%template
  [@@@mode.default v = (read_write, read, write)]

  external unsafe_globalize : t @ local v -> t @ v @@ portable = "%identity" [@@noalloc]

  (* eta-expand to get [[@@zero_alloc]] *)
  let unsafe_globalize = [%eta1 unsafe_globalize [@mode v]] [@@zero_alloc]]

  module Unchecked = struct
    [%%template
    [@@@mode.default l = (global, local), v = (read_write, read, write)]

    let[@inline] sub t ~pos ~len =
      #{ mem = (Mem.add [@mode l v] [@inlined]) t.#mem pos; len }
      [@exclave_if_local l ~reasons:[ May_return_regional ]]
    ;;

    let[@inline] advance t ~pos =
      let len = Isize.O.(t.#len - pos) in
      (sub [@mode l v] [@inlined]) t ~pos ~len [@exclave_if_local l]
    ;;

    let[@inline] resize t ~len =
      (sub [@mode l v] [@inlined]) t ~pos:#0n ~len [@exclave_if_local l]
    ;;]

    let[@inline] get_i8 t i : I8.t =
      (Mem.magic_get [@mode read])
        ((Mem.add [@mode local read] [@inlined]) t.#mem i) [@nontail]
    ;;

    let[@inline] get_u8 t i : U8.t =
      (Mem.magic_get [@mode read])
        ((Mem.add [@mode local read] [@inlined]) t.#mem i) [@nontail]
    ;;

    let[@inline] get_i16 t i : I16.t =
      (Mem.magic_get [@mode read])
        ((Mem.add [@mode local read] [@inlined]) t.#mem i) [@nontail]
    ;;

    let[@inline] get_i32 t i : I32.t =
      (Mem.magic_get [@mode read])
        ((Mem.add [@mode local read] [@inlined]) t.#mem i) [@nontail]
    ;;

    let[@inline] get_i64 t i : I64.t =
      (Mem.magic_get [@mode read])
        ((Mem.add [@mode local read] [@inlined]) t.#mem i) [@nontail]
    ;;

    let[@inline] get_f32 t i : F32.t =
      (Mem.magic_get [@mode read])
        ((Mem.add [@mode local read] [@inlined]) t.#mem i) [@nontail]
    ;;

    let[@inline] get_f64 t i : F64.t =
      (Mem.magic_get [@mode read])
        ((Mem.add [@mode local read] [@inlined]) t.#mem i) [@nontail]
    ;;

    let[@inline] set_i8 t i x =
      Mem.magic_set ((Mem.add [@mode local write] [@inlined]) t.#mem i) x
    ;;

    let[@inline] set_u8 t i x =
      Mem.magic_set ((Mem.add [@mode local write] [@inlined]) t.#mem i) x
    ;;

    let[@inline] set_i16 t i x =
      Mem.magic_set ((Mem.add [@mode local write] [@inlined]) t.#mem i) x
    ;;

    let[@inline] set_i32 t i x =
      Mem.magic_set ((Mem.add [@mode local write] [@inlined]) t.#mem i) x
    ;;

    let[@inline] set_i64 t i x =
      Mem.magic_set ((Mem.add [@mode local write] [@inlined]) t.#mem i) x
    ;;

    let[@inline] set_f32 t i x =
      Mem.magic_set ((Mem.add [@mode local write] [@inlined]) t.#mem i) x
    ;;

    let[@inline] set_f64 t i x =
      Mem.magic_set ((Mem.add [@mode local write] [@inlined]) t.#mem i) x
    ;;
  end

  module Checked = struct
    (* These bounds-checks are borrowed from [Base.Ordered_collection_common] *)

    let[@cold] slow_check_pos_len_exn ~pos ~len ~total_length =
      let open Isize.O in
      if pos < #0n
      then Printf.invalid_argf "Negative position: %s" (Isize.to_string_hum pos) ();
      if len < #0n
      then Printf.invalid_argf "Negative length: %s" (Isize.to_string_hum len) ();
      if pos > total_length - len
      then
        Printf.invalid_argf
          "pos + len past end: %s + %s > %s"
          (Isize.to_string_hum pos)
          (Isize.to_string_hum len)
          (Isize.to_string_hum total_length)
          ()
    ;;

    let[@inline] check_pos_len_exn ~pos ~len ~total_length =
      let open Isize.O in
      let stop = pos + len in
      if pos lor len lor stop lor (total_length - stop) < #0n
      then (slow_check_pos_len_exn [@inlined never]) ~pos ~len ~total_length
    ;;

    let[@inline] check_pos_len_exn t ~pos ~len =
      (check_pos_len_exn [@inlined]) ~pos ~len ~total_length:t.#len
    ;;

    [%%template
    [@@@mode.default l = (global, local), v = (read_write, read, write)]

    let[@inline] sub t ~pos ~len =
      (check_pos_len_exn [@inlined]) t ~pos ~len;
      (Unchecked.sub [@mode l v] [@inlined]) t ~pos ~len [@exclave_if_local l]
    ;;

    let[@inline] advance t ~pos =
      (check_pos_len_exn [@inlined]) t ~pos ~len:#0n;
      (Unchecked.advance [@mode l v] [@inlined]) t ~pos [@exclave_if_local l]
    ;;

    let[@inline] resize t ~len =
      (check_pos_len_exn [@inlined]) t ~pos:#0n ~len;
      (Unchecked.resize [@mode l v] [@inlined]) t ~len [@exclave_if_local l]
    ;;]

    let[@inline] get_i8 t i =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#1n;
      (Unchecked.get_i8 [@inlined]) t i
    ;;

    let[@inline] get_u8 t i =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#1n;
      (Unchecked.get_u8 [@inlined]) t i
    ;;

    let[@inline] get_i16 t i =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#2n;
      (Unchecked.get_i16 [@inlined]) t i
    ;;

    let[@inline] get_i32 t i =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#4n;
      (Unchecked.get_i32 [@inlined]) t i
    ;;

    let[@inline] get_i64 t i =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#8n;
      (Unchecked.get_i64 [@inlined]) t i
    ;;

    let[@inline] get_f32 t i =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#4n;
      (Unchecked.get_f32 [@inlined]) t i
    ;;

    let[@inline] get_f64 t i =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#8n;
      (Unchecked.get_f64 [@inlined]) t i
    ;;

    let[@inline] set_i8 t i x =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#1n;
      (Unchecked.set_i8 [@inlined]) t i x
    ;;

    let[@inline] set_u8 t i x =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#1n;
      (Unchecked.set_u8 [@inlined]) t i x
    ;;

    let[@inline] set_i16 t i x =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#2n;
      (Unchecked.set_i16 [@inlined]) t i x
    ;;

    let[@inline] set_i32 t i x =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#4n;
      (Unchecked.set_i32 [@inlined]) t i x
    ;;

    let[@inline] set_i64 t i x =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#8n;
      (Unchecked.set_i64 [@inlined]) t i x
    ;;

    let[@inline] set_f32 t i x =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#4n;
      (Unchecked.set_f32 [@inlined]) t i x
    ;;

    let[@inline] set_f64 t i x =
      (check_pos_len_exn [@inlined]) t ~pos:i ~len:#8n;
      (Unchecked.set_f64 [@inlined]) t i x
    ;;
  end

  [%%template
  [@@@kind.default k = (base_or_null, bits8, bits16, void)]
  [@@@mode.default v = (read_write, read, write)]
  [@@@mode.default o = (many, once), u = (aliased, unique)]

  let[@inline] with_bigstring buf ~f =
    (Slice.Ext.with_bigstring [@kind k] [@mode v o u] [@inlined])
      buf
      ~f:(fun [@inline] slice ->
        f ((of_slice [@mode local v] [@inlined]) slice) [@nontail])
    [@nontail]
  ;;]
end

include Isize

let[@zero_alloc] length t = (length [@inlined]) t |> I64.of_isize

[%%template
[@@@mode.default l = (global, local), v = (read_write, read, write)]

let[@zero_alloc] unsafe_create mem ~len =
  (unsafe_create [@mode l v] [@inlined])
    mem
    ~len:(I64.to_isize_exn len) [@exclave_if_local l ~reasons:[ May_return_regional ]]
;;]

let[@inline] alloc_stack ~len = exclave_
  (alloc_stack [@inlined]) ~len:(I64.to_isize_exn len)
;;

module Checked = struct
  include Checked

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let[@inline] advance t ~pos =
    (check_pos_len_exn [@inlined]) t ~pos ~len:#0n;
    (Unchecked.advance [@mode l v] [@inlined]) t ~pos [@exclave_if_local l]
  ;;

  let[@zero_alloc] sub t ~pos ~len =
    (sub [@mode l v] [@inlined])
      t
      ~pos:(I64.to_isize_exn pos)
      ~len:(I64.to_isize_exn len) [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;

  let[@zero_alloc] advance t ~pos =
    (advance [@mode l v] [@inlined])
      t
      ~pos:(I64.to_isize_exn pos) [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;

  let[@zero_alloc] resize t ~len =
    (resize [@mode l v] [@inlined])
      t
      ~len:(I64.to_isize_exn len) [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;]

  let[@zero_alloc] get_i8 t i = (get_i8 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] get_u8 t i = (get_u8 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] get_i16 t i = (get_i16 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] get_i32 t i = (get_i32 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] get_i64 t i = (get_i64 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] get_f32 t i = (get_f32 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] get_f64 t i = (get_f64 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] set_i8 t i x = (set_i8 [@inlined]) t (I64.to_isize_exn i) x
  let[@zero_alloc] set_u8 t i x = (set_u8 [@inlined]) t (I64.to_isize_exn i) x
  let[@zero_alloc] set_i16 t i x = (set_i16 [@inlined]) t (I64.to_isize_exn i) x
  let[@zero_alloc] set_i32 t i x = (set_i32 [@inlined]) t (I64.to_isize_exn i) x
  let[@zero_alloc] set_i64 t i x = (set_i64 [@inlined]) t (I64.to_isize_exn i) x
  let[@zero_alloc] set_f32 t i x = (set_f32 [@inlined]) t (I64.to_isize_exn i) x
  let[@zero_alloc] set_f64 t i x = (set_f64 [@inlined]) t (I64.to_isize_exn i) x
end

module Unchecked = struct
  include Unchecked

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let[@zero_alloc] sub t ~pos ~len =
    (sub [@mode l v] [@inlined])
      t
      ~pos:(I64.to_isize_exn pos)
      ~len:(I64.to_isize_exn len) [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;

  let[@zero_alloc] advance t ~pos =
    (advance [@mode l v] [@inlined])
      t
      ~pos:(I64.to_isize_exn pos) [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;

  let[@zero_alloc] resize t ~len =
    (resize [@mode l v] [@inlined])
      t
      ~len:(I64.to_isize_exn len) [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;]

  let[@zero_alloc] get_i8 t i = (get_i8 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] get_u8 t i = (get_u8 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] get_i16 t i = (get_i16 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] get_i32 t i = (get_i32 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] get_i64 t i = (get_i64 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] get_f32 t i = (get_f32 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] get_f64 t i = (get_f64 [@inlined]) t (I64.to_isize_exn i)
  let[@zero_alloc] set_i8 t i x = (set_i8 [@inlined]) t (I64.to_isize_exn i) x
  let[@zero_alloc] set_u8 t i x = (set_u8 [@inlined]) t (I64.to_isize_exn i) x
  let[@zero_alloc] set_i16 t i x = (set_i16 [@inlined]) t (I64.to_isize_exn i) x
  let[@zero_alloc] set_i32 t i x = (set_i32 [@inlined]) t (I64.to_isize_exn i) x
  let[@zero_alloc] set_i64 t i x = (set_i64 [@inlined]) t (I64.to_isize_exn i) x
  let[@zero_alloc] set_f32 t i x = (set_f32 [@inlined]) t (I64.to_isize_exn i) x
  let[@zero_alloc] set_f64 t i x = (set_f64 [@inlined]) t (I64.to_isize_exn i) x
end]
