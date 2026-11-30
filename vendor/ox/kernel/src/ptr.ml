open! Base
include Ptr_intf.Definitions

[%%template
[@@@kind_set.define
  s_kinds
  = ( base_or_null
    , bits8
    , bits16
    , void
    , bits64 & bits64
    , value_or_null & value_or_null
    , value_or_null & bits64
    , word & value_or_null
    , (_ : (_ : (value_or_null & bits64) & (value_or_null & bits64))) )]

external unsafe_value_as_isize__only_for_is_null
  : ('a : value_or_null).
  'a @ immutable local -> Isize.t
  @@ stateless
  = "caml_no_bytecode_impl" "caml_native_pointer_of_value"
[@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

let[@inline] unsafe_value_as_isize__only_for_is_null (_ : Native_witness_kernel.t) a =
  unsafe_value_as_isize__only_for_is_null a
;;

external opaque_identity
  : ('a : any).
  ('a[@local_opt]) @ immutable -> ('a[@local_opt]) @ immutable
  @@ stateless
  = "%opaque"
[@@layout_poly]

module Idx = struct
  include Idx.Isize

  external of_imm
    : ('a : value_or_null) ('b : any).
    ('a, 'b) Imm.t @ read -> ('a, 'b) t @ read
    @@ portable
    = "%identity"

  let[@inline] of_imm imm = of_imm imm
end

[%%template
[@@@mode.default (v, v') = ((read_write, read), (immutable, write))]

module type Idx = sig @@ portable
  type (_ : value_or_null, _ : any) t : bits64 mod everything

  val to_raw_bits
    : ('a : value_or_null) ('b : any).
    Native_witness_kernel.t -> ('a, 'b) t -> Isize.t
  [@@zero_alloc]

  val unsafe_create
    : ('a : value_or_null) ('b : any).
    Native_witness_kernel.t -> Isize.t -> ('a, 'b) t
  [@@zero_alloc]

  [@@@kind.default k = s_kinds]

  val unsafe_advance
    : ('a : value_or_null) ('b : k).
    ('a, 'b) t -> by:Isize.t -> ('a, 'b) t
  [@@zero_alloc]
end

module type T = sig
  type ('a : value_or_null, 'b : any) idx : bits64

  (* While a pointer contains an idx, it is not always safe to use the idx primitives on
     deconstructed pointers, as pointers to off-heap values can be created by magic with a
     base of NULL. If this off-heap data has layout [value], then the pointer primitives
     check for the NULL base, in which case they do a direct store instead of unsafely
     calling [caml_modify{,_local}]. The [Idx] primitives don't check for NULL, and are
     only safe to use for on-heap [value]s. *)
  type ('a : any) t : (value_or_null & bits64) mod many stateless unyielding v with 'a =
    | T : ('a : any) ('b : value_or_null). #(obj:'b * idx:('b, 'a) idx) -> 'a t
  [@@unboxed] [@@unsafe_allow_any_mode_crossing]
end]

module T = struct
  type ('a : any) t : (value_or_null & bits64) mod many stateless unyielding with 'a =
    | T : ('a : any) ('b : value_or_null). #(obj:'b * idx:('b, 'a) Idx.t) -> 'a t
  [@@unboxed] [@@unsafe_allow_any_mode_crossing]
end

module T_imm = struct
  type (+'a : any)
       t :
       (value_or_null & bits64) mod immutable many stateless unyielding with 'a =
    | T : ('a : any) ('b : value_or_null). #(obj:'b * idx:('b, 'a) Idx.Imm.t) -> 'a t
  [@@unboxed] [@@unsafe_allow_any_mode_crossing]
end

[%%inline_functor
[%%template
[@@@mode.default (v, v') = ((read_write, read), (immutable, write))]

module Make_ext (Idx : Idx [@mode v]) :
  With_i(Isize).External
  [@mode v]
  with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
   and type ('a : any) t := (Nothing.t or_null, 'a) Idx.t = struct
  let[@inline] create (type a : any) n ext : (_, a) Idx.t = Idx.unsafe_create n ext

  let[@inline] to_raw_address (type a : any) n (t : (Nothing.t or_null, a) Idx.t) =
    (Idx.to_raw_bits [@inlined]) n t
  ;;

  external equal_address
    : ('a : any) ('b : any).
    (Nothing.t or_null, 'a) Idx.t @ immutable
    -> (Nothing.t or_null, 'b) Idx.t @ immutable
    -> bool
    @@ stateless
    = "%int64#_equal"

  let[@inline] equal_address a b = equal_address a b

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

  let[@inline] deepen t ~(f : ('a : value_or_null). ('a, _) Idx.t -> ('a, _) Idx.t) =
    (f [@inlined hint]) t
  ;;

  [@@@kind.default k = s_kinds]

  let[@inline] advance t ~by = (Idx.unsafe_advance [@kind k] [@inlined]) t ~by]

  [%%template
  [@@@kind.default k = s_kinds]

  let[@inline] array_element_size_in_bytes (type a : k) (_ : (_, a) Idx.t) =
    (Array_element_size_in_bytes.get [@kind k]) ()
  ;;]

  [%%template
  [@@@mode.default v = (read_write, read, write, v)]

  external reinterpret_type
    : ('a : k) ('b : k).
    ((Nothing.t or_null, 'a) Idx.t[@local_opt]) @ v
    -> ((Nothing.t or_null, 'b) Idx.t[@local_opt]) @ v
    @@ stateless
    = "%identity"
  [@@kind k = s_kinds]

  external reinterpret_kind
    : ('a : any) ('b : any).
    ((Nothing.t or_null, 'a) Idx.t[@local_opt]) @ v
    -> ((Nothing.t or_null, 'b) Idx.t[@local_opt]) @ v
    @@ stateless
    = "%identity"

  [@@@mode.default l = (local, global)]

  let reinterpret_kind (_ : Native_witness_kernel.t) (t @ l v) =
    (reinterpret_kind [@mode v]) t [@exclave_if_local l]
  ;;]

  let[@inline] null n = Idx.unsafe_create n #0n

  let[@inline] is_null t =
    (* It is safe to assert this here, because [is_null] accepts an [Ext.t] as an
       argument, and [Ext.t]s can only be safely created on native code *)
    let n = Native_witness_kernel.am_on_native_exn #() in
    Isize.O.((Idx.to_raw_bits [@inlined]) n t = #0n)
  ;;

  module Destruct = struct
    type ('a : any) ptr = (Nothing.t or_null, 'a) Idx.t

    type ('a : any) t = T : ('a : any) ('b : value_or_null). ('b, 'a) Idx.t -> 'a t
    [@@unboxed]

    let[@inline] idx : ('a : any). 'a ptr @ immutable local -> 'a t = fun t -> T t
  end
end

module Make_generic
    (Idx : Idx
  [@mode v])
    (T : T [@mode v] with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t) :
  With_i(Isize).Generic
  [@mode v]
  with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
   and type ('a : any) ext := (Nothing.t or_null, 'a) Idx.t
   and type ('a : any) t := 'a T.t = struct
  include T

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

  let[@inline] of_ext idx = T #(~obj:Null, ~idx)
  let[@inline] of_idx obj idx = T #(~obj, ~idx)

  let[@inline] to_ext (type a : any) n (T #(~obj, ~idx) : a t @ l v) @ l v =
    if Obj.Nullable.is_null ((Obj.Nullable.repr [@mode immutable]) obj)
    then (
      let (idx : (Nothing.t or_null, a) Idx.t) =
        Idx.unsafe_create n (Idx.to_raw_bits n idx)
      in
      (Unboxed_datatypes.Option_u.some [@kind bits64]) idx)
    else (Unboxed_datatypes.Option_u.none [@kind bits64]) ()
  ;;

  let[@inline] reinterpret_value_internal obj =
    let idx =
      match Native_witness_kernel.am_on_native #() with
      | Native n -> (Idx.unsafe_create [@inlined]) n #0n
      | Not_native ->
        let open struct
          external bytecode_offset
            : ('a : value) ('b : any).
            'a @ immutable local -> ('a, 'b) Idx.t
            @@ portable
            = "ox_get_initial_idx" "ox_no_native_impl"
        end in
        (bytecode_offset [@zero_alloc assume]) obj
    in
    (of_idx [@mode l v]) obj idx [@exclave_if_local l]
  ;;

  let[@inline] reinterpret_value (_ : Native_witness_kernel.t) obj =
    (reinterpret_value_internal [@mode l v] [@inlined])
      obj [@exclave_if_local l ~reasons:[ May_return_local ]]
  ;;

  let[@inline] of_box (type a (b : any)) (_ : (a, b) Boxed.t) (obj : a @ l v) : b t @ l v =
    (reinterpret_value_internal [@mode l v] [@inlined]) obj [@exclave_if_local l]
  ;;

  let[@inline] deepen
    (T #(~obj, ~idx))
    ~(f : ('a : value_or_null). ('a, _) Idx.t -> ('a, _) Idx.t)
    =
    T #(~obj, ~idx:((f [@inlined hint]) idx))
  ;;]

  [%%template
  [@@@kind.default k = s_kinds]

  let[@inline] array_element_size_in_bytes (type a : k) (_ : a t) =
    (Array_element_size_in_bytes.get [@kind k]) ()
  ;;

  [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

  let[@inline] advance (T #(~obj, ~idx)) ~by =
    T #(~obj, ~idx:((Idx.unsafe_advance [@kind k] [@inlined]) idx ~by))
  ;;]

  [%%template
  [@@@mode.default v = (read_write, read, write, v)]

  external reinterpret_type
    : ('a : k) ('b : k).
    ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
    @@ stateless
    = "%identity"
  [@@kind k = s_kinds]

  external reinterpret_kind
    : ('a : any) ('b : any).
    ('a t[@local_opt]) @ v -> ('b t[@local_opt]) @ v
    @@ stateless
    = "%identity"

  [@@@mode.default l = (local, global)]

  let reinterpret_kind (_ : Native_witness_kernel.t) (t @ l v) =
    (reinterpret_kind [@mode v]) t [@exclave_if_local l]
  ;;]

  let[@inline] null () =
    let idx =
      match Native_witness_kernel.am_on_native #() with
      | Native n -> (Idx.unsafe_create [@inlined]) n #0n
      | Not_native ->
        let open struct
          external bytecode_null_offset
            : ('a : value_or_null) ('b : any).
            unit -> ('a, 'b) Idx.t
            @@ portable
            = "ox_null_offset" "ox_no_native_impl"
        end in
        (bytecode_null_offset [@zero_alloc assume]) ()
    in
    T #(~obj:Null, ~idx)
  ;;

  let[@inline] is_null (T #(~obj, ~idx) @ immutable local) =
    match Native_witness_kernel.am_on_native #() with
    | Native n ->
      let obj = ((unsafe_value_as_isize__only_for_is_null [@inlined]) n) obj in
      Isize.O.(obj lor Idx.to_raw_bits n idx = #0n)
    | Not_native ->
      let (T #(~obj:_, ~idx:null_offset)) = null () in
      let open struct
        external idx_equal
          : ('a : any) ('b : value_or_null) ('c : any) ('d : value_or_null).
          ('b, 'a) Idx.t @ local v -> ('d, 'c) Idx.t @ local v -> bool
          @@ portable
          = "ox_idx_equal" "ox_no_native_impl"
      end in
      Obj.Nullable.is_null ((Obj.Nullable.repr [@mode immutable]) obj)
      && (idx_equal [@zero_alloc assume]) idx null_offset
  ;;

  module Destruct = struct
    type ('a : any) ptr = 'a t

    type ('a : any) t = T : ('a : any) ('b : value_or_null). ('b, 'a) Idx.t -> 'a t
    [@@unboxed]

    let[@inline] idx : ('a : any). 'a ptr @ immutable local -> 'a t =
      fun (T #(~obj:_, ~idx)) -> T idx
    ;;
  end
end]

module Ptr_ext = Make_ext [@mode read_write] (Idx)
module Ptr_ext_imm = Make_ext [@mode immutable] (Idx.Imm)
module Ptr_generic = Make_generic [@mode read_write] (Idx) (T)
module Ptr_generic_imm = Make_generic [@mode immutable] (Idx.Imm) (T_imm)]

(** This module asserts that the mod bounds on ['a Ptr.t] are equivalent to those on
    [mutable_data with 'a], and that ['a ref] has the same bounds.

    An ['a Ptr.t] should have the same mode-crossing behavior as an ['a ref]. Using
    [reinterpret_value] to construct an ['a Ptr.t] from an ['a ref] should not destroy any
    mode-crossing information, and adding additional fields to the same block should not
    have any effect on the mode-crossing behavior of the ['a Ptr.t]. *)
module _ : sig end = struct
  module type A = sig
    type 'a t : mutable_data with 'a
  end

  module type B = sig
    type 'a t : value mod forkable many non_float stateless unyielding with 'a
  end

  module _ = functor (M : A) -> (M : B with type 'a t = 'a M.t)
  module _ = functor (M : B) -> (M : A with type 'a t = 'a M.t)
  module _ : A = Ref
end

module Isize = struct
  include With_i (Isize)

  module Ext = struct
    type ('a : any) t = (Nothing.t or_null, 'a) Idx.t

    include Ptr_ext

    module Imm = struct
      type ('a : any) t = (Nothing.t or_null, 'a) Idx.Imm.t

      include Ptr_ext_imm

      [%%template
      [@@@mode.default v = (read_write, read, write, immutable)]

      external unsafe_get
        : ('a : any).
        ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
        @@ portable
        = "%unsafe_get_ext_ptr_imm"
      [@@layout_poly]]
    end

    [%%template
    [@@@mode.default v = (read_write, read)]

    external unsafe_get
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
      @@ portable
      = "%unsafe_get_ext_ptr"
    [@@layout_poly]]

    (* This function promises not to call [caml_modify]. This is guaranteed by the
       [%unsafe_set_ext_ptr] primitive. *)
    external unsafe_set
      : ('a : any mod external64).
      ('a t[@local_opt]) @ write -> 'a -> unit
      @@ portable
      = "%unsafe_set_ext_ptr"
    [@@layout_poly]

    [%%template
    [@@@kind.default k = s_kinds]

    let[@inline] unsafe_swap (type a : k mod external64) (a : a t) (b : a t) =
      let a_val = unsafe_get a in
      let b_val = unsafe_get b in
      unsafe_set a b_val;
      unsafe_set b a_val
    ;;

    [@@@mode.default v = (read_write, read, write)]
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    let[@inline] magic_with_bigarray1 n arr ~f =
      (* Read the pointer to C memory out of the bigarray.

         This relies on the memory layout of custom blocks, and the memory layout of
         [struct caml_ba_array].
      *)
      let ptr =
        (Array_element_size_in_bytes.get [@kind word]) ()
        |> (Idx.Imm.unsafe_create [@inlined]) n
        |> (Idx.Imm.get [@mode v]) (This arr)
        |> (Idx.unsafe_create [@inlined]) n
      in
      let (x : (_ : k)) = f ptr in
      (* Ensure the bigarray stays alive across [f]. *)
      ignore (opaque_identity arr : _ Bigarray.Array1.t);
      x
    ;;

    let with_bigstring =
      [%eta (magic_with_bigarray1 [@kind k] [@mode v o u] [@inlined]) _ _ ~f:_]
    ;;]

    [%%template
    [@@@mode.default l = (global, local)]

    let[@inline] of_imm imm = (Idx.of_imm [@inlined]) imm]
  end

  include Ptr_generic
  include T

  [%%template
  [@@@mode.default v = (read_write, read)]

  external unsafe_get
    : ('a : any).
    ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
    @@ portable
    = "%unsafe_get_ptr"
  [@@layout_poly]]

  (* This function promises not to call [caml_modify]. For generic [Ptr.t]s, this relies
     on an optimization in [%unsafe_set_ptr] that we won't emit one when [k] is
     [mod external64], which, in general, is not safe to rely on because it should be OK
     to treat the subkind [k mod external64] as its superkind [k].
  *)
  external unsafe_set
    : ('a : any mod external64).
    ('a t[@local_opt]) @ write -> 'a -> unit
    @@ portable
    = "%unsafe_set_ptr"
  [@@layout_poly]

  external unsafe_modify
    : ('a : any).
    ('a t[@local_opt]) @ write -> 'a -> unit
    @@ portable
    = "%unsafe_set_ptr"
  [@@layout_poly]

  [%%template
  [@@@kind.default k = (s_kinds, value_or_null mod external64)]

  let[@inline] unsafe_swap_modify (type a : k) (a : a t) (b : a t) =
    let a_val = unsafe_get a in
    let b_val = unsafe_get b in
    unsafe_modify a b_val;
    unsafe_modify b a_val
  ;;]

  [%%template
  [@@@kind.default k = s_kinds]

  let[@inline] unsafe_swap (type a : k mod external64) (a : a t) (b : a t) =
    let a_val = unsafe_get a in
    let b_val = unsafe_get b in
    unsafe_set a b_val;
    unsafe_set b a_val
  ;;

  [@@@mode.default v = (read_write, read, write)]
  [@@@mode.default o = (many, once), u = (aliased, unique)]

  let[@inline] magic_with_bigarray1 n arr ~f =
    (Ext.magic_with_bigarray1 [@kind k] [@mode v o u] [@inlined]) n arr ~f:(fun ext ->
      f ((of_ext [@mode local v] [@inlined]) ext) [@nontail])
    [@nontail]
  ;;

  let[@inline] with_bigstring buf ~f =
    (* [Ext.magic_with_bigarray1 arr ~f] explicitly keeps [arr] alive across [f] with
       [Sys.opaque_identity]. This is required because the native version passes pointers
       with a [NULL] base, which do not themselves keep the backing memory alive.

       The JSOO bigstring pointer is, however, genuinely fat, and the presence of the
       bigstring in its base is sufficient to guarantee liveness. So we are free to simply
       call [f] on the pointer.
    *)
    match Native_witness_kernel.am_on_native #() with
    | Native n -> (magic_with_bigarray1 [@kind k] [@mode v o u] [@inlined]) n buf ~f
    | Not_native ->
      let open struct
        external bytecode_bigarray1_idx
          : ('a : value_or_null) ('b : any).
          unit -> ('a, 'b) Idx.t
          @@ portable
          = "ox_bigarray1_idx" "ox_no_native_impl"
      end in
      f
        ((of_idx [@mode local v]) buf ((bytecode_bigarray1_idx [@zero_alloc assume]) ()))
      [@nontail]
  ;;]

  module Imm = struct
    (** This module asserts that the mod bounds on ['a Ptr.Imm.t] are equivalent to those
        on [immutable_data with 'a], and that ['a box] has the same bounds.

        An ['a Ptr.Imm.t] should have the same mode-crossing behavior as an ['a box].
        Using [reinterpret_value] to construct an ['a Ptr.Imm.t] from an ['a box] should
        not destroy any mode-crossing information, and adding additional fields to the
        same block should not have any effect on the mode-crossing behavior of the
        ['a Ptr.Imm.t]. *)
    module _ : sig end = struct
      module type A = sig
        type 'a t : immutable_data with 'a
      end

      module type B = sig
        type 'a
             t :
             value mod forkable immutable many non_float stateless unyielding with 'a
      end

      module _ = functor (M : A) -> (M : B with type 'a t = 'a M.t)
      module _ = functor (M : B) -> (M : A with type 'a t = 'a M.t)

      module _ : A = struct
        type 'a t = { contents : 'a }
      end
    end

    include Ptr_generic_imm
    include T_imm

    [%%template
    [@@@mode.default v = (read_write, read, write, immutable)]

    external unsafe_get
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
      @@ portable
      = "%unsafe_get_ptr_imm"
    [@@layout_poly]]
  end

  [%%template
  [@@@mode.default l = (global, local)]

  let[@inline] of_imm (Imm.T #(~obj, ~idx)) : _ @ read =
    T #(~obj, ~idx:((Idx.of_imm [@inlined]) idx))
  ;;]

  [%%template
  [@@@mode.default l = (global, local)]

  let[@inline] of_idx_imm obj idx =
    (of_imm [@mode l] [@inlined])
      ((Imm.of_idx [@mode l] [@inlined]) obj idx)
    [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;]
end

include Isize
include With_i (I64)

module Ext = struct
  include Ext

  let[@inline] create n i = (create [@inlined]) n (I64.to_isize_exn i)
  let[@inline] to_raw_address n t = I64.of_isize ((to_raw_address [@inlined]) n t)

  include struct
    [@@@kind.default k = s_kinds]

    let[@inline] array_element_size_in_bytes t =
      t |> (array_element_size_in_bytes [@kind k] [@inlined]) |> I64.of_isize
    [@@zero_alloc]
    ;;

    [@@@mode.default l = (global, local), v = (read_write, read, write)]

    let[@inline] advance t ~by =
      (advance [@kind k] [@mode l v] [@inlined])
        t
        ~by:(I64.to_isize_exn by) [@exclave_if_local l ~reasons:[ May_return_regional ]]
    ;;
  end

  module Imm = struct
    include Imm

    let create n i = (create [@inlined]) n (I64.to_isize_exn i)
    let to_raw_address n t = I64.of_isize ((to_raw_address [@inlined]) n t)

    include struct
      [@@@kind.default k = s_kinds]

      let[@inline] array_element_size_in_bytes t =
        t |> (array_element_size_in_bytes [@kind k] [@inlined]) |> I64.of_isize
      [@@zero_alloc]
      ;;

      [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

      let[@inline] advance t ~by =
        (advance [@kind k] [@mode l v] [@inlined])
          t
          ~by:(I64.to_isize_exn by) [@exclave_if_local l ~reasons:[ May_return_regional ]]
      ;;
    end
  end
end

include struct
  [@@@kind.default k = s_kinds]

  let[@inline] array_element_size_in_bytes t =
    t |> (array_element_size_in_bytes [@kind k] [@inlined]) |> I64.of_isize
  [@@zero_alloc]
  ;;

  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let[@inline] advance t ~by =
    (advance [@kind k] [@mode l v] [@inlined])
      t
      ~by:(I64.to_isize_exn by) [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;
end

module Imm = struct
  include Imm

  include struct
    [@@@kind.default k = s_kinds]

    let[@inline] array_element_size_in_bytes t =
      t |> (array_element_size_in_bytes [@kind k] [@inlined]) |> I64.of_isize
    [@@zero_alloc]
    ;;

    [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

    let[@inline] advance t ~by =
      (advance [@kind k] [@mode l v] [@inlined])
        t
        ~by:(I64.to_isize_exn by) [@exclave_if_local l ~reasons:[ May_return_regional ]]
    ;;
  end
end]
