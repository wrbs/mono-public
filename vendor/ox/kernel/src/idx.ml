open! Base
open Idx_intf.Definitions

[%%template
[@@@kind_set.define
  s_kinds_non_void
  = ( base_or_null
    , bits8
    , bits16
    , bits64 & bits64
    , value_or_null & value_or_null
    , value_or_null & bits64
    , word & value_or_null
    , (_ : (_ : (value_or_null & bits64) & (value_or_null & bits64))) )]

[@@@kind_set.define s_kinds = (s_kinds_non_void, void)]

external to_i64
  : ('a : value_or_null) ('b : any).
  ('a, 'b) idx_mut -> I64.t
  @@ stateless
  = "%identity"

let[@inline] to_i64 (_ : Native_witness_kernel.t) t = to_i64 t

external unsafe_of_i64
  : ('a : value_or_null) ('b : any).
  I64.t -> ('a, 'b) idx_mut
  @@ stateless
  = "%identity"

let[@inline] unsafe_of_i64 (_ : Native_witness_kernel.t) i64 = unsafe_of_i64 i64

external imm_to_i64
  : ('a : value_or_null) ('b : any).
  ('a, 'b) idx_imm -> I64.t
  @@ stateless
  = "%identity"

let[@inline] imm_to_i64 (_ : Native_witness_kernel.t) t = imm_to_i64 t

external unsafe_imm_of_i64
  : ('a : value_or_null) ('b : any).
  I64.t -> ('a, 'b) idx_imm
  @@ stateless
  = "%identity"

let[@inline] unsafe_imm_of_i64 (_ : Native_witness_kernel.t) i64 = unsafe_imm_of_i64 i64

module Isize = struct
  module Idx = struct
    type ('a : value_or_null, 'b : any) t : bits64 mod everything = ('a, 'b) idx_mut

    let[@inline] to_i64 n t = (to_i64 [@inlined]) n t
    let[@inline] to_raw_bits n t = t |> (to_i64 [@inlined]) n |> I64.to_isize_exn
    let[@inline] unsafe_create n i = i |> I64.of_isize |> (unsafe_of_i64 [@inlined]) n

    (* See the comment on the interface [S] below *)
    let[@inline] to_comparison_isize
      : ('a : value_or_null) ('b : any). ('a, 'b) t -> Isize.t
      =
      fun t ->
      match Native_witness_kernel.am_on_native #() with
      | Native n -> (to_raw_bits [@inlined]) n t
      | Not_native ->
        let open struct
          external last_component
            : ('a : value_or_null) ('b : any).
            ('a, 'b) t -> int
            @@ stateless
            = "ox_idx_last_component" "ox_no_native_impl"
        end in
        Isize.of_int (last_component t)
    ;;

    external%template get
      : ('a : value_or_null) ('b : any).
      ('a[@local_opt]) @ v -> ('a, 'b) t -> ('b[@local_opt]) @ v
      @@ stateless
      = "%get_idx"
    [@@layout_poly] [@@mode v = (read_write, read)]

    external set
      : ('a : value_or_null) ('b : any).
      ('a[@local_opt]) @ write -> ('a, 'b) t -> 'b -> unit
      @@ stateless
      = "%set_idx"
    [@@layout_poly]

    external unsafe_of_array_index
      : ('a : any mod non_float).
      Isize.t -> ('a array, 'a) t
      @@ stateless
      = "%unsafe_array_idx_indexed_by_nativeint#"
    [@@layout_poly]
  end

  module Idx_imm = struct
    type ('a : value_or_null, +'b : any) t : bits64 mod everything = ('a, 'b) idx_imm

    let[@inline] to_i64 n t = (imm_to_i64 [@inlined]) n t
    let[@inline] to_raw_bits n t = t |> (imm_to_i64 [@inlined]) n |> I64.to_isize_exn
    let[@inline] unsafe_create n i = i |> I64.of_isize |> (unsafe_imm_of_i64 [@inlined]) n

    (* See the comment on the interface [S] below *)
    let[@inline] to_comparison_isize
      : ('a : value_or_null) ('b : any). ('a, 'b) t -> Isize.t
      =
      fun t ->
      match Native_witness_kernel.am_on_native #() with
      | Native n -> (to_raw_bits [@inlined]) n t
      | Not_native ->
        let open struct
          external last_component
            : ('a : value_or_null) ('b : any).
            ('a, 'b) t -> int
            @@ stateless
            = "ox_idx_last_component" "ox_no_native_impl"
        end in
        Isize.of_int (last_component t)
    ;;

    external%template get
      : ('a : value_or_null) ('b : any).
      ('a[@local_opt]) @ v -> ('a, 'b) t -> ('b[@local_opt]) @ v
      @@ stateless
      = "%get_idx_imm"
    [@@layout_poly] [@@mode v = (read_write, read, write, immutable)]

    external unsafe_of_iarray_index
      : ('a : any mod non_float).
      Isize.t -> ('a iarray, 'a) t
      @@ stateless
      = "%unsafe_array_idx_indexed_by_nativeint#"
    [@@layout_poly]
  end

  module type S = sig @@ portable
    type ('a : value_or_null, 'b : any) t : bits64 mod everything

    val to_i64
      : ('a : value_or_null) ('b : any).
      Native_witness_kernel.t -> ('a, 'b) t -> I64.t
    [@@zero_alloc]

    val to_raw_bits
      : ('a : value_or_null) ('b : any).
      Native_witness_kernel.t -> ('a, 'b) t -> Isize.t
    [@@zero_alloc]

    val unsafe_create
      : ('a : value_or_null) ('b : any).
      Native_witness_kernel.t -> Isize.t -> ('a, 'b) t
    [@@zero_alloc]

    (* [to_comparison_isize] converts an [idx] to an [isize] that can be used for internal
       calculations in [Raw_compare] and [raw_array_distance]. We don't expose this
       function because the exact value is difficult to reason about and
       backend-dependent.
       - On native code: this is the same as [to_raw_bits]
       - On JSOO/wasm: this is the last in the list of offsets into successively deeper
         blocks

       The property that is important to us is that, for two [idx]s where one can be
       derived from the other by [idx_b = unsafe_advance ~by idx_a],
       [to_comparison_isize idx_b = to_comparison_isize idx_a + by * element_size] (where
       [element_size = 1] on JSOO). This means we can use [to_comparison_isize] to quickly
       do comparison or offset calculations.
    *)
    val to_comparison_isize : ('a : value_or_null) ('b : any). ('a, 'b) t -> Isize.t
    [@@zero_alloc]
  end

  [%%inline_functor
  module Advance (M : S) : sig
    val unsafe_advance
      : ('a : k) ('b : value_or_null).
      ('b, 'a) M.t -> by:Isize.t -> ('b, 'a) M.t
      @@ portable
    [@@zero_alloc] [@@kind k = s_kinds]
  end = struct
    let%template[@inline] unsafe_advance
      (type a : k)
      (idx : (_ : value_or_null, a) M.t)
      ~by
      =
      match Native_witness_kernel.am_on_native #() with
      | Native n ->
        idx
        |> (M.to_raw_bits [@inlined]) n
        |> (fun [@inline] idx ->
             Isize.O.(idx + (by * (Array_element_size_in_bytes.get [@kind k]) ())))
        |> (M.unsafe_create [@inlined]) n
      | Not_native ->
        let open struct
          external bytecode_advance
            : ('a : value_or_null) ('b : any).
            ('a, 'b) M.t -> int -> ('a, 'b) M.t
            @@ stateless
            = "ox_idx_advance" "ox_no_native_impl"
        end in
        (bytecode_advance [@zero_alloc assume]) idx (Isize.to_int_exn by)
    [@@kind k = s_kinds]
    ;;
  end

  module Distance (M : S) : sig
    val raw_array_distance
      : ('a : value_or_null) ('b : k) ('c : value_or_null).
      from:('a, 'b) M.t -> to_:('c, 'b) M.t -> Isize.t
      @@ portable
    [@@zero_alloc] [@@kind k = s_kinds_non_void]
  end = struct
    let%template[@inline] raw_array_distance
      (type b : k)
      ~(from : (_ : value_or_null, b) M.t)
      ~(to_ : (_ : value_or_null, b) M.t)
      =
      let distance =
        Isize.O.(
          (M.to_comparison_isize [@inlined]) to_ - (M.to_comparison_isize [@inlined]) from)
      in
      match Native_witness_kernel.am_on_native #() with
      | Native _ ->
        (* On native, [to_comparison_isize] are byte offsets. *)
        Isize.O.(distance / (Array_element_size_in_bytes.get [@kind k]) ())
      | Not_native ->
        (* On JavaScript, [to_comparison_isize] are already element counts. *)
        distance
    [@@kind k = s_kinds_non_void]
    ;;
  end

  module Raw_compare (M : S) :
    Raw_compare with type ('a : value_or_null, 'b : any) t := ('a, 'b) M.t = struct
    open Isize.O

    let[@inline] ( < )
      : ('a : value_or_null) ('b : any) ('c : value_or_null) ('d : any).
      ('a, 'b) M.t -> ('c, 'd) M.t -> bool
      =
      fun t1 t2 ->
      (M.to_comparison_isize [@inlined]) t1 < (M.to_comparison_isize [@inlined]) t2
    ;;

    let[@inline] ( <= )
      : ('a : value_or_null) ('b : any) ('c : value_or_null) ('d : any).
      ('a, 'b) M.t -> ('c, 'd) M.t -> bool
      =
      fun t1 t2 ->
      (M.to_comparison_isize [@inlined]) t1 <= (M.to_comparison_isize [@inlined]) t2
    ;;

    let[@inline] ( > )
      : ('a : value_or_null) ('b : any) ('c : value_or_null) ('d : any).
      ('a, 'b) M.t -> ('c, 'd) M.t -> bool
      =
      fun t1 t2 ->
      (M.to_comparison_isize [@inlined]) t1 > (M.to_comparison_isize [@inlined]) t2
    ;;

    let[@inline] ( >= )
      : ('a : value_or_null) ('b : any) ('c : value_or_null) ('d : any).
      ('a, 'b) M.t -> ('c, 'd) M.t -> bool
      =
      fun t1 t2 ->
      (M.to_comparison_isize [@inlined]) t1 >= (M.to_comparison_isize [@inlined]) t2
    ;;

    let[@inline] ( = )
      : ('a : value_or_null) ('b : any) ('c : value_or_null) ('d : any).
      ('a, 'b) M.t -> ('c, 'd) M.t -> bool
      =
      fun t1 t2 ->
      (M.to_comparison_isize [@inlined]) t1 = (M.to_comparison_isize [@inlined]) t2
    ;;

    let[@inline] ( <> )
      : ('a : value_or_null) ('b : any) ('c : value_or_null) ('d : any).
      ('a, 'b) M.t -> ('c, 'd) M.t -> bool
      =
      fun t1 t2 ->
      (M.to_comparison_isize [@inlined]) t1 <> (M.to_comparison_isize [@inlined]) t2
    ;;
  end

  module Idx_advance = Advance (Idx)
  module Idx_imm_advance = Advance (Idx_imm)
  module Idx_distance = Distance (Idx)
  module Idx_imm_distance = Distance (Idx_imm)
  module Idx_raw_compare = Raw_compare (Idx)
  module Idx_imm_raw_compare = Raw_compare (Idx_imm)]

  include Idx
  include Idx_advance
  include Idx_distance
  module Raw_compare = Idx_raw_compare

  module Imm = struct
    include Idx_imm
    include Idx_imm_advance
    include Idx_imm_distance
    module Raw_compare = Idx_imm_raw_compare
  end
end

include Isize

let[@inline] to_raw_bits n t = (to_i64 [@inlined]) n t
let[@inline] unsafe_create n i = (unsafe_of_i64 [@inlined]) n i

external unsafe_of_array_index
  : ('a : any mod non_float).
  I64.t -> ('a array, 'a) t
  @@ stateless
  = "%unsafe_array_idx_indexed_by_int64#"
[@@layout_poly]

[%%template
[@@@kind.default k = s_kinds]

let[@inline] unsafe_advance idx ~by =
  (Isize.unsafe_advance [@kind k] [@inlined]) idx ~by:(I64.to_isize_exn by)
;;]

[%%template
[@@@kind.default k = s_kinds_non_void]

let[@inline] raw_array_distance ~from ~to_ =
  I64.of_isize ((Isize.raw_array_distance [@kind k] [@inlined]) ~from ~to_)
;;]

module Imm = struct
  include Isize.Imm

  let[@inline] to_raw_bits n t = (imm_to_i64 [@inlined]) n t
  let[@inline] unsafe_create n i = (unsafe_imm_of_i64 [@inlined]) n i

  external unsafe_of_iarray_index
    : ('a : any mod non_float).
    I64.t -> ('a iarray, 'a) t
    @@ stateless
    = "%unsafe_array_idx_indexed_by_int64#"
  [@@layout_poly]

  [%%template
  [@@@kind.default k = s_kinds]

  let[@inline] unsafe_advance idx ~by =
    (Isize.Imm.unsafe_advance [@kind k] [@inlined]) idx ~by:(I64.to_isize_exn by)
  ;;]

  [%%template
  [@@@kind.default k = s_kinds_non_void]

  let[@inline] raw_array_distance ~from ~to_ =
    I64.of_isize ((Isize.Imm.raw_array_distance [@kind k] [@inlined]) ~from ~to_)
  ;;]
end]
