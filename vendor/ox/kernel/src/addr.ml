open! Base
include Addr_intf.Definitions

[%%template
[@@@kind_set.define
  s_kinds_non_value
  = ( base_non_value
    , bits8
    , bits16
    , void
    , bits64 & bits64
    , value_or_null & value_or_null
    , value_or_null & bits64
    , (_ : (_ : (value_or_null & bits64) & (value_or_null & bits64))) )]

[@@@kind_set.define s_kinds = (s_kinds_non_value, value_or_null, word & value_or_null)]

[%%inline_functor
module%template
  [@kind ptr_kind = (value_or_null & bits64, bits64)]
  [@mode (v, v') = ((read_write, read), (immutable, write))]
  Make
    (Idx : sig
       type ('a : value_or_null, 'b : any) t : bits64
     end)
    (Ptr : sig
       include
         Ptr.S
         [@kind ptr_kind] [@mode v]
         with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t

       [%%template:
       [@@@kind.default k = s_kinds]
       [@@@mode.default l = (global, local), v = (read_write, read)]

       val unsafe_get : ('a : k). 'a t @ l v -> 'a @ l v @@ portable [@@zero_alloc]]
     end) :
  S
  [@kind ptr_kind] [@mode v]
  with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
   and type ('a : any) ptr := 'a Ptr.t
   and type ('a : any) t = 'a Ptr.t = struct
  type ('a : any) t = 'a Ptr.t
  type ('a : k) t = 'a t [@@kind k = s_kinds_non_value]

  [%%template
  [@@@mode.default v = (read_write, read, write, v)]

  external unsafe_of_ptr
    : ('a : any).
    ('a Ptr.t[@local_opt]) @ v -> ('a t[@local_opt]) @ v
    @@ stateless
    = "%identity"

  external to_ptr
    : ('a : any).
    ('a t[@local_opt]) @ v -> ('a Ptr.t[@local_opt]) @ v
    @@ stateless
    = "%identity"

  [@@@mode.default l = (global, local)]

  let[@inline] deepen t ~(f : ('a : value_or_null). ('a, _) Idx.t -> ('a, _) Idx.t) =
    (Ptr.deepen [@mode l v] [@inlined]) t ~f [@exclave_if_local l]
  ;;]

  [%%template
  [@@@kind.default k = s_kinds]
  [@@@mode.default l = (global, local), v = (read_write, read)]

  let[@inline] compare compare_a x y =
    compare_a
      ((Ptr.unsafe_get [@kind k] [@mode l v] [@inlined]) x)
      ((Ptr.unsafe_get [@kind k] [@mode l v] [@inlined]) y) [@nontail]
  ;;

  let[@inline] equal equal_a x y =
    equal_a
      ((Ptr.unsafe_get [@kind k] [@mode l v] [@inlined]) x)
      ((Ptr.unsafe_get [@kind k] [@mode l v] [@inlined]) y) [@nontail]
  ;;]

  [%%template
  [@@@kind.default k = s_kinds]
  [@@@mode.default v = (read_write, read)]
  [@@@alloc.default a @ l = (heap @ global, stack @ local)]

  let[@inline] sexp_of_t sexp_of_a t =
    sexp_of_a ((Ptr.unsafe_get [@kind k] [@mode l v] [@inlined]) t) [@exclave_if_stack a]
  ;;]
end

module%template
  [@mode v = (read_write, immutable)]
  Make_generic
    (Idx : sig
       type ('a : value_or_null, 'b : any) t : bits64
     end)
    (Ptr : sig
       module Ext : sig
         type ('a : any) t : bits64
       end

       include
         Ptr.Generic
         [@mode v]
         with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
          and type ('a : any) ext := 'a Ext.t
     end)
    (Addr0 : S
             [@kind value_or_null & bits64] [@mode v]
             with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
              and type ('a : any) ptr := 'a Ptr.t
              and type ('a : any) t = 'a Ptr.t) :
  Generic
  [@mode v]
  with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
   and type ('a : any) ptr := 'a Ptr.t
   and type ('a : any) ext := 'a Ptr.Ext.t
   and type ('a : any) t = 'a Ptr.t = struct
  include Addr0

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

  let[@inline] of_void (type a : void) (_ : a) : a t = (Ptr.null [@inlined]) ()
  let[@inline] of_ext idx = (Ptr.of_ext [@mode l v] [@inlined]) idx [@exclave_if_local l]
  let[@inline] to_ext n t = (Ptr.to_ext [@mode l v] [@inlined]) n t [@exclave_if_local l]

  let[@inline] of_idx (type a) (obj : a) idx =
    (Ptr.of_idx [@mode l v] [@inlined]) obj idx [@exclave_if_local l]
  ;;]
end

module%template
  [@mode v = (read_write, immutable)]
  Make_external
    (Idx : sig
       type ('a : value_or_null, 'b : any) t : bits64
     end)
    (Ptr : sig
       include
         Ptr.External
         [@mode v]
         with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
     end)
    (Addr0 : S
             [@kind bits64] [@mode v]
             with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
              and type ('a : any) ptr := 'a Ptr.t
              and type ('a : any) t = 'a Ptr.t) :
  External
  [@mode v]
  with type ('a : value_or_null, 'b : any) idx := ('a, 'b) Idx.t
   and type ('a : any) ptr := 'a Ptr.t
   and type ('a : any) t = 'a Ptr.t = struct
  include Addr0

  let[@inline] equal_address a b = (Ptr.equal_address [@inlined]) a b

  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write, v)]

  let[@inline] of_void (type a : void) n (_ : a) : a t = (Ptr.null [@inlined]) n]
end

module%template
  [@kind ptr_kind = (value_or_null & bits64, bits64)]
  Make_mut (Ptr : sig
    module Imm : sig
      type ('a : any) t : ptr_kind
    end

    type ('a : any) t : ptr_kind

    include Ptr.Mut with type ('a : any) imm := 'a Imm.t and type ('a : any) t := 'a t
  end) : Mut with type ('a : any) imm := 'a Ptr.Imm.t and type ('a : any) t := 'a Ptr.t =
struct
  [%%template
  [@@@kind.default k = s_kinds]

  let[@inline] swap a b = (Ptr.unsafe_swap [@kind k] [@inlined]) a b]

  [%%template
  [@@@mode.default l = (global, local)]

  let[@inline] of_imm imm = (Ptr.of_imm [@mode l] [@inlined]) imm [@exclave_if_local l]]
end

module Addr =
  Make [@kind value_or_null & bits64] [@mode read_write]
    (Idx)
    (struct
      include Ptr

      [%%template
      [@@@kind.default k = s_kinds]
      [@@@mode.default l = (global, local), v = (read_write, read)]

      let[@inline] unsafe_get (type a : k) (t : a t @ l v) =
        (Ptr.unsafe_get [@mode v]) t [@exclave_if_local l]
      ;;]
    end)

module Addr_imm =
  Make [@kind value_or_null & bits64] [@mode immutable]
    (Idx.Imm)
    (struct
      include Ptr.Imm

      [%%template
      [@@@kind.default k = s_kinds]
      [@@@mode.default l = (global, local), v = (read_write, read)]

      let[@inline] unsafe_get (type a : k) (t : a t @ l v) =
        (Ptr.Imm.unsafe_get [@mode v]) t [@exclave_if_local l]
      ;;]
    end)

module Addr_mut = Make_mut [@kind value_or_null & bits64] (Ptr)
module Addr_generic = Make_generic [@mode read_write] (Idx) (Ptr) (Addr)

module Addr_generic_imm =
  Make_generic [@mode immutable]
    (Idx.Imm)
    (struct
      module Ext = Ptr.Ext.Imm
      include Ptr.Imm
    end)
    (Addr_imm)

module Addr_ext0 =
  Make [@kind bits64] [@mode read_write]
    (Idx)
    (struct
      include Ptr.Ext

      [%%template
      [@@@kind.default k = s_kinds]
      [@@@mode.default l = (global, local), v = (read_write, read)]

      let[@inline] unsafe_get (type a : k) (t : a t @ l v) =
        (Ptr.Ext.unsafe_get [@mode v]) t [@exclave_if_local l]
      ;;]
    end)

module Addr_ext_imm0 =
  Make [@kind bits64] [@mode immutable]
    (Idx.Imm)
    (struct
      include Ptr.Ext.Imm

      [%%template
      [@@@kind.default k = s_kinds]
      [@@@mode.default l = (global, local), v = (read_write, read)]

      let[@inline] unsafe_get (type a : k) (t : a t @ l v) =
        (Ptr.Ext.Imm.unsafe_get [@mode v]) t [@exclave_if_local l]
      ;;]
    end)

module Addr_ext_mut = Make_mut [@kind bits64] (Ptr.Ext)
module Addr_ext = Make_external [@mode read_write] (Idx) (Ptr.Ext) (Addr_ext0)

module Addr_ext_imm =
  Make_external [@mode immutable] (Idx.Imm) (Ptr.Ext.Imm) (Addr_ext_imm0)]

module Ext = struct
  include Addr_ext

  [%%template
  [@@@mode.default v = (read_write, read)]

  external get
    : ('a : any).
    ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
    @@ portable
    = "%unsafe_get_ext_ptr"
  [@@layout_poly]]

  include Addr_ext_mut

  external set
    : ('a : any mod external64).
    ('a t[@local_opt]) @ write -> 'a -> unit
    @@ portable
    = "%unsafe_set_ext_ptr"
  [@@layout_poly]

  module Imm = struct
    include Addr_ext_imm

    [%%template
    [@@@mode.default v = (read_write, read, write, immutable)]

    external get
      : ('a : any).
      ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
      @@ portable
      = "%unsafe_get_ext_ptr_imm"
    [@@layout_poly]]
  end
end

include Addr_generic

[%%template
[@@@mode.default v = (read_write, read)]

external get
  : ('a : any).
  ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
  @@ portable
  = "%unsafe_get_ptr"
[@@layout_poly]]

include Addr_mut

external set
  : ('a : any mod external64).
  ('a t[@local_opt]) @ write -> 'a -> unit
  @@ portable
  = "%unsafe_set_ptr"
[@@layout_poly]

module Imm = struct
  include Addr_generic_imm

  [%%template
  [@@@mode.default v = (read_write, read, write, immutable)]

  external get
    : ('a : any).
    ('a t[@local_opt]) @ v -> ('a[@local_opt]) @ v
    @@ portable
    = "%unsafe_get_ptr_imm"
  [@@layout_poly]]
end

[%%template
[@@@mode.default l = (global, local)]

let[@inline] of_idx_imm obj idx =
  (Ptr.of_idx_imm [@mode l] [@inlined]) obj idx [@exclave_if_local l]
;;]

[%%template
[@@@mode.default l = (global, local), v = (read_write, read, write)]

let[@inline] of_ref (type a : value_or_null) (ref : a ref) : a t =
  match Native_witness_kernel.am_on_native #() with
  | Native n -> (Ptr.reinterpret_value [@mode l v] [@inlined]) n ref [@exclave_if_local l]
  | Not_native ->
    (* It is safe to treat an [a ref] as something that boxes [a] *)
    let boxed : (a ref, a) Boxed.t = Obj.magic #() in
    (Ptr.of_box [@mode l v] [@inlined]) boxed ref [@exclave_if_local l]
;;]

external modify
  : ('a : any).
  ('a t[@local_opt]) @ write -> 'a -> unit
  @@ portable
  = "%unsafe_set_ptr"
[@@layout_poly]

[%%template
[@@@kind.default k = (s_kinds, value_or_null mod external64)]

let[@inline] swap_modify a b = (Ptr.unsafe_swap_modify [@kind k] [@inlined]) a b]]
