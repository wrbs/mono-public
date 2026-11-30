module Ox = Ox_kernel

type inner = { mutable bar : int64_u }
type outer = { mutable foo : inner# } [@@deriving box]
type inner_imm = { quux : int64_u }
type outer_imm = { baz : inner_imm# } [@@deriving box]

[@@@expand_inline
  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let f (x : outer) (y : outer# array) =
    let _ : inner# Ox.ptr = [%ptr x.foo] [@mode l v] in
    let _ : inner# Ox.addr = [%addr x.foo] [@mode l v] in
    let _ : int64_u Ox.ptr = [%ptr x.foo.#bar] [@mode l v] in
    let _ : int64_u Ox.addr = [%addr x.foo.#bar] [@mode l v] in
    let _ : outer# Ox.ptr = [%ptr y.(#1L)] [@mode l v] in
    let _ : outer# Ox.addr = [%addr y.(#1L)] [@mode l v] in
    let _ : outer# Ox.addr = [%addr.unsafe y.(#1L)] [@mode l v] in
    let _ : int64_u Ox.ptr = [%ptr y.(#1L).#foo.#bar] [@mode l v] in
    let _ : int64_u Ox.addr = [%addr y.(#1L).#foo.#bar] [@mode l v] in
    let _ : outer# Ox.ptr = [%ptr (x : outer)] in
    ()
  ;;

  let g
    (x : outer# Ox.ptr)
    (y : outer# Ox.addr)
    (z : outer# Ox.Ptr.Ext.t)
    (w : outer# Ox.Addr.Ext.t)
    =
    let _ : inner# Ox.ptr = [%ptr x.#foo] [@mode l v] in
    let _ : inner# Ox.addr = [%addr y.#foo] [@mode l v] in
    let _ : inner# Ox.Ptr.Ext.t = [%ptr.ext z.#foo] [@mode l v] in
    let _ : inner# Ox.Addr.Ext.t = [%addr.ext w.#foo] [@mode l v] in
    let _ : int64_u Ox.ptr = [%ptr x.#foo.#bar] [@mode l v] in
    let _ : int64_u Ox.addr = [%addr y.#foo.#bar] [@mode l v] in
    let _ : int64_u Ox.Ptr.Ext.t = [%ptr.ext z.#foo.#bar] [@mode l v] in
    let _ : int64_u Ox.Addr.Ext.t = [%addr.ext w.#foo.#bar] [@mode l v] in
    ()
  ;;]]

let f (x : outer) (y : outer# array) =
  let _ : inner# Ox.ptr = (Ppx_ox_runtime.Ptr.of_idx [@inlined]) x (.foo) in
  let _ : inner# Ox.addr = (Ppx_ox_runtime.Addr.of_idx [@inlined]) x (.foo) in
  let _ : int64_u Ox.ptr = (Ppx_ox_runtime.Ptr.of_idx [@inlined]) x (.foo.#bar) in
  let _ : int64_u Ox.addr = (Ppx_ox_runtime.Addr.of_idx [@inlined]) x (.foo.#bar) in
  let _ : outer# Ox.ptr =
    let ppx_ox_i__001_ = #1L in
    let ppx_ox_array__002_ = y in
    (Ppx_ox_runtime.Ptr.of_idx [@inlined])
      ppx_ox_array__002_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__001_)
  in
  let _ : outer# Ox.addr =
    let ppx_ox_i__003_ = #1L in
    let ppx_ox_array__004_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__003_
      ~len:(Ppx_ox_runtime.array_length ppx_ox_array__004_);
    (Ppx_ox_runtime.Addr.of_idx [@inlined])
      ppx_ox_array__004_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__003_)
  in
  let _ : outer# Ox.addr =
    let ppx_ox_i__005_ = #1L in
    let ppx_ox_array__006_ = y in
    (Ppx_ox_runtime.Addr.of_idx [@inlined])
      ppx_ox_array__006_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__005_)
  in
  let _ : int64_u Ox.ptr =
    let ppx_ox_i__007_ = #1L in
    let ppx_ox_array__008_ = y in
    (Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.of_idx [@inlined])
         ppx_ox_array__008_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__007_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__009_ -> (.idx_mut(ppx_ox_idx__009_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.addr =
    let ppx_ox_i__010_ = #1L in
    let ppx_ox_array__011_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__010_
      ~len:(Ppx_ox_runtime.array_length ppx_ox_array__011_);
    (Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.of_idx [@inlined])
         ppx_ox_array__011_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__010_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__012_ -> (.idx_mut(ppx_ox_idx__012_).#foo.#bar))
    [@nontail]
  in
  let _ : outer# Ox.ptr = (Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_outer ()) x in
  ()
;;

let g
  (x : outer# Ox.ptr)
  (y : outer# Ox.addr)
  (z : outer# Ox.Ptr.Ext.t)
  (w : outer# Ox.Addr.Ext.t)
  =
  let _ : inner# Ox.ptr =
    (Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__013_ -> (.idx_mut(ppx_ox_idx__013_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.addr =
    (Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__014_ -> (.idx_mut(ppx_ox_idx__014_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.Ptr.Ext.t =
    (Ppx_ox_runtime.Ptr.Ext.deepen [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__015_ -> (.idx_mut(ppx_ox_idx__015_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.Addr.Ext.t =
    (Ppx_ox_runtime.Addr.Ext.deepen [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__016_ -> (.idx_mut(ppx_ox_idx__016_).#foo))
    [@nontail]
  in
  let _ : int64_u Ox.ptr =
    (Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__017_ -> (.idx_mut(ppx_ox_idx__017_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.addr =
    (Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__018_ -> (.idx_mut(ppx_ox_idx__018_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.t =
    (Ppx_ox_runtime.Ptr.Ext.deepen [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__019_ -> (.idx_mut(ppx_ox_idx__019_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.t =
    (Ppx_ox_runtime.Addr.Ext.deepen [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__020_ -> (.idx_mut(ppx_ox_idx__020_).#foo.#bar))
    [@nontail]
  in
  ()
;;

let f__read (x : outer) (y : outer# array) =
  let _ : inner# Ox.ptr = (Ppx_ox_runtime.Ptr.of_idx__read [@inlined]) x (.foo) in
  let _ : inner# Ox.addr = (Ppx_ox_runtime.Addr.of_idx__read [@inlined]) x (.foo) in
  let _ : int64_u Ox.ptr = (Ppx_ox_runtime.Ptr.of_idx__read [@inlined]) x (.foo.#bar) in
  let _ : int64_u Ox.addr = (Ppx_ox_runtime.Addr.of_idx__read [@inlined]) x (.foo.#bar) in
  let _ : outer# Ox.ptr =
    let ppx_ox_i__021_ = #1L in
    let ppx_ox_array__022_ = y in
    (Ppx_ox_runtime.Ptr.of_idx__read [@inlined])
      ppx_ox_array__022_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__021_)
  in
  let _ : outer# Ox.addr =
    let ppx_ox_i__023_ = #1L in
    let ppx_ox_array__024_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__023_
      ~len:(Ppx_ox_runtime.array_length ppx_ox_array__024_);
    (Ppx_ox_runtime.Addr.of_idx__read [@inlined])
      ppx_ox_array__024_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__023_)
  in
  let _ : outer# Ox.addr =
    let ppx_ox_i__025_ = #1L in
    let ppx_ox_array__026_ = y in
    (Ppx_ox_runtime.Addr.of_idx__read [@inlined])
      ppx_ox_array__026_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__025_)
  in
  let _ : int64_u Ox.ptr =
    let ppx_ox_i__027_ = #1L in
    let ppx_ox_array__028_ = y in
    (Ppx_ox_runtime.Ptr.deepen__read [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.of_idx__read [@inlined])
         ppx_ox_array__028_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__027_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__029_ -> (.idx_mut(ppx_ox_idx__029_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.addr =
    let ppx_ox_i__030_ = #1L in
    let ppx_ox_array__031_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__030_
      ~len:(Ppx_ox_runtime.array_length ppx_ox_array__031_);
    (Ppx_ox_runtime.Addr.deepen__read [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.of_idx__read [@inlined])
         ppx_ox_array__031_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__030_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__032_ -> (.idx_mut(ppx_ox_idx__032_).#foo.#bar))
    [@nontail]
  in
  let _ : outer# Ox.ptr = (Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_outer ()) x in
  ()
;;

let g__read
  (x : outer# Ox.ptr)
  (y : outer# Ox.addr)
  (z : outer# Ox.Ptr.Ext.t)
  (w : outer# Ox.Addr.Ext.t)
  =
  let _ : inner# Ox.ptr =
    (Ppx_ox_runtime.Ptr.deepen__read [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__033_ -> (.idx_mut(ppx_ox_idx__033_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.addr =
    (Ppx_ox_runtime.Addr.deepen__read [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__034_ -> (.idx_mut(ppx_ox_idx__034_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.Ptr.Ext.t =
    (Ppx_ox_runtime.Ptr.Ext.deepen__read [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__035_ -> (.idx_mut(ppx_ox_idx__035_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.Addr.Ext.t =
    (Ppx_ox_runtime.Addr.Ext.deepen__read [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__036_ -> (.idx_mut(ppx_ox_idx__036_).#foo))
    [@nontail]
  in
  let _ : int64_u Ox.ptr =
    (Ppx_ox_runtime.Ptr.deepen__read [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__037_ -> (.idx_mut(ppx_ox_idx__037_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.addr =
    (Ppx_ox_runtime.Addr.deepen__read [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__038_ -> (.idx_mut(ppx_ox_idx__038_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.t =
    (Ppx_ox_runtime.Ptr.Ext.deepen__read [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__039_ -> (.idx_mut(ppx_ox_idx__039_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.t =
    (Ppx_ox_runtime.Addr.Ext.deepen__read [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__040_ -> (.idx_mut(ppx_ox_idx__040_).#foo.#bar))
    [@nontail]
  in
  ()
;;

let f__write (x : outer) (y : outer# array) =
  let _ : inner# Ox.ptr = (Ppx_ox_runtime.Ptr.of_idx__write [@inlined]) x (.foo) in
  let _ : inner# Ox.addr = (Ppx_ox_runtime.Addr.of_idx__write [@inlined]) x (.foo) in
  let _ : int64_u Ox.ptr = (Ppx_ox_runtime.Ptr.of_idx__write [@inlined]) x (.foo.#bar) in
  let _ : int64_u Ox.addr =
    (Ppx_ox_runtime.Addr.of_idx__write [@inlined]) x (.foo.#bar)
  in
  let _ : outer# Ox.ptr =
    let ppx_ox_i__041_ = #1L in
    let ppx_ox_array__042_ = y in
    (Ppx_ox_runtime.Ptr.of_idx__write [@inlined])
      ppx_ox_array__042_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__041_)
  in
  let _ : outer# Ox.addr =
    let ppx_ox_i__043_ = #1L in
    let ppx_ox_array__044_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__043_
      ~len:(Ppx_ox_runtime.array_length ppx_ox_array__044_);
    (Ppx_ox_runtime.Addr.of_idx__write [@inlined])
      ppx_ox_array__044_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__043_)
  in
  let _ : outer# Ox.addr =
    let ppx_ox_i__045_ = #1L in
    let ppx_ox_array__046_ = y in
    (Ppx_ox_runtime.Addr.of_idx__write [@inlined])
      ppx_ox_array__046_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__045_)
  in
  let _ : int64_u Ox.ptr =
    let ppx_ox_i__047_ = #1L in
    let ppx_ox_array__048_ = y in
    (Ppx_ox_runtime.Ptr.deepen__write [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.of_idx__write [@inlined])
         ppx_ox_array__048_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__047_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__049_ -> (.idx_mut(ppx_ox_idx__049_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.addr =
    let ppx_ox_i__050_ = #1L in
    let ppx_ox_array__051_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__050_
      ~len:(Ppx_ox_runtime.array_length ppx_ox_array__051_);
    (Ppx_ox_runtime.Addr.deepen__write [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.of_idx__write [@inlined])
         ppx_ox_array__051_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__050_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__052_ -> (.idx_mut(ppx_ox_idx__052_).#foo.#bar))
    [@nontail]
  in
  let _ : outer# Ox.ptr = (Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_outer ()) x in
  ()
;;

let g__write
  (x : outer# Ox.ptr)
  (y : outer# Ox.addr)
  (z : outer# Ox.Ptr.Ext.t)
  (w : outer# Ox.Addr.Ext.t)
  =
  let _ : inner# Ox.ptr =
    (Ppx_ox_runtime.Ptr.deepen__write [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__053_ -> (.idx_mut(ppx_ox_idx__053_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.addr =
    (Ppx_ox_runtime.Addr.deepen__write [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__054_ -> (.idx_mut(ppx_ox_idx__054_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.Ptr.Ext.t =
    (Ppx_ox_runtime.Ptr.Ext.deepen__write [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__055_ -> (.idx_mut(ppx_ox_idx__055_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.Addr.Ext.t =
    (Ppx_ox_runtime.Addr.Ext.deepen__write [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__056_ -> (.idx_mut(ppx_ox_idx__056_).#foo))
    [@nontail]
  in
  let _ : int64_u Ox.ptr =
    (Ppx_ox_runtime.Ptr.deepen__write [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__057_ -> (.idx_mut(ppx_ox_idx__057_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.addr =
    (Ppx_ox_runtime.Addr.deepen__write [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__058_ -> (.idx_mut(ppx_ox_idx__058_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.t =
    (Ppx_ox_runtime.Ptr.Ext.deepen__write [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__059_ -> (.idx_mut(ppx_ox_idx__059_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.t =
    (Ppx_ox_runtime.Addr.Ext.deepen__write [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__060_ -> (.idx_mut(ppx_ox_idx__060_).#foo.#bar))
    [@nontail]
  in
  ()
;;

let f__local (x : outer) (y : outer# array) =
  let _ : inner# Ox.ptr = (Ppx_ox_runtime.Ptr.of_idx__local [@inlined]) x (.foo) in
  let _ : inner# Ox.addr = (Ppx_ox_runtime.Addr.of_idx__local [@inlined]) x (.foo) in
  let _ : int64_u Ox.ptr = (Ppx_ox_runtime.Ptr.of_idx__local [@inlined]) x (.foo.#bar) in
  let _ : int64_u Ox.addr =
    (Ppx_ox_runtime.Addr.of_idx__local [@inlined]) x (.foo.#bar)
  in
  let _ : outer# Ox.ptr =
    let ppx_ox_i__061_ = #1L in
    let ppx_ox_array__062_ = y in
    (Ppx_ox_runtime.Ptr.of_idx__local [@inlined])
      ppx_ox_array__062_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__061_)
  in
  let _ : outer# Ox.addr =
    let ppx_ox_i__063_ = #1L in
    let ppx_ox_array__064_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__063_
      ~len:(Ppx_ox_runtime.array_length ppx_ox_array__064_);
    (Ppx_ox_runtime.Addr.of_idx__local [@inlined])
      ppx_ox_array__064_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__063_)
  in
  let _ : outer# Ox.addr =
    let ppx_ox_i__065_ = #1L in
    let ppx_ox_array__066_ = y in
    (Ppx_ox_runtime.Addr.of_idx__local [@inlined])
      ppx_ox_array__066_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__065_)
  in
  let _ : int64_u Ox.ptr =
    let ppx_ox_i__067_ = #1L in
    let ppx_ox_array__068_ = y in
    (Ppx_ox_runtime.Ptr.deepen__local [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.of_idx__local [@inlined])
         ppx_ox_array__068_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__067_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__069_ -> (.idx_mut(ppx_ox_idx__069_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.addr =
    let ppx_ox_i__070_ = #1L in
    let ppx_ox_array__071_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__070_
      ~len:(Ppx_ox_runtime.array_length ppx_ox_array__071_);
    (Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.of_idx__local [@inlined])
         ppx_ox_array__071_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__070_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__072_ -> (.idx_mut(ppx_ox_idx__072_).#foo.#bar))
    [@nontail]
  in
  let _ : outer# Ox.ptr = (Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_outer ()) x in
  ()
;;

let g__local
  (x : outer# Ox.ptr)
  (y : outer# Ox.addr)
  (z : outer# Ox.Ptr.Ext.t)
  (w : outer# Ox.Addr.Ext.t)
  =
  let _ : inner# Ox.ptr =
    (Ppx_ox_runtime.Ptr.deepen__local [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__073_ -> (.idx_mut(ppx_ox_idx__073_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.addr =
    (Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__074_ -> (.idx_mut(ppx_ox_idx__074_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.Ptr.Ext.t =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__075_ -> (.idx_mut(ppx_ox_idx__075_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.Addr.Ext.t =
    (Ppx_ox_runtime.Addr.Ext.deepen__local [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__076_ -> (.idx_mut(ppx_ox_idx__076_).#foo))
    [@nontail]
  in
  let _ : int64_u Ox.ptr =
    (Ppx_ox_runtime.Ptr.deepen__local [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__077_ -> (.idx_mut(ppx_ox_idx__077_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.addr =
    (Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__078_ -> (.idx_mut(ppx_ox_idx__078_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.t =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__079_ -> (.idx_mut(ppx_ox_idx__079_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.t =
    (Ppx_ox_runtime.Addr.Ext.deepen__local [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__080_ -> (.idx_mut(ppx_ox_idx__080_).#foo.#bar))
    [@nontail]
  in
  ()
;;

let f__local__read (x : outer) (y : outer# array) =
  let _ : inner# Ox.ptr = (Ppx_ox_runtime.Ptr.of_idx__local__read [@inlined]) x (.foo) in
  let _ : inner# Ox.addr =
    (Ppx_ox_runtime.Addr.of_idx__local__read [@inlined]) x (.foo)
  in
  let _ : int64_u Ox.ptr =
    (Ppx_ox_runtime.Ptr.of_idx__local__read [@inlined]) x (.foo.#bar)
  in
  let _ : int64_u Ox.addr =
    (Ppx_ox_runtime.Addr.of_idx__local__read [@inlined]) x (.foo.#bar)
  in
  let _ : outer# Ox.ptr =
    let ppx_ox_i__081_ = #1L in
    let ppx_ox_array__082_ = y in
    (Ppx_ox_runtime.Ptr.of_idx__local__read [@inlined])
      ppx_ox_array__082_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__081_)
  in
  let _ : outer# Ox.addr =
    let ppx_ox_i__083_ = #1L in
    let ppx_ox_array__084_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__083_
      ~len:(Ppx_ox_runtime.array_length ppx_ox_array__084_);
    (Ppx_ox_runtime.Addr.of_idx__local__read [@inlined])
      ppx_ox_array__084_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__083_)
  in
  let _ : outer# Ox.addr =
    let ppx_ox_i__085_ = #1L in
    let ppx_ox_array__086_ = y in
    (Ppx_ox_runtime.Addr.of_idx__local__read [@inlined])
      ppx_ox_array__086_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__085_)
  in
  let _ : int64_u Ox.ptr =
    let ppx_ox_i__087_ = #1L in
    let ppx_ox_array__088_ = y in
    (Ppx_ox_runtime.Ptr.deepen__local__read [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.of_idx__local__read [@inlined])
         ppx_ox_array__088_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__087_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__089_ -> (.idx_mut(ppx_ox_idx__089_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.addr =
    let ppx_ox_i__090_ = #1L in
    let ppx_ox_array__091_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__090_
      ~len:(Ppx_ox_runtime.array_length ppx_ox_array__091_);
    (Ppx_ox_runtime.Addr.deepen__local__read [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.of_idx__local__read [@inlined])
         ppx_ox_array__091_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__090_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__092_ -> (.idx_mut(ppx_ox_idx__092_).#foo.#bar))
    [@nontail]
  in
  let _ : outer# Ox.ptr = (Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_outer ()) x in
  ()
;;

let g__local__read
  (x : outer# Ox.ptr)
  (y : outer# Ox.addr)
  (z : outer# Ox.Ptr.Ext.t)
  (w : outer# Ox.Addr.Ext.t)
  =
  let _ : inner# Ox.ptr =
    (Ppx_ox_runtime.Ptr.deepen__local__read [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__093_ -> (.idx_mut(ppx_ox_idx__093_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.addr =
    (Ppx_ox_runtime.Addr.deepen__local__read [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__094_ -> (.idx_mut(ppx_ox_idx__094_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.Ptr.Ext.t =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local__read [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__095_ -> (.idx_mut(ppx_ox_idx__095_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.Addr.Ext.t =
    (Ppx_ox_runtime.Addr.Ext.deepen__local__read [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__096_ -> (.idx_mut(ppx_ox_idx__096_).#foo))
    [@nontail]
  in
  let _ : int64_u Ox.ptr =
    (Ppx_ox_runtime.Ptr.deepen__local__read [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__097_ -> (.idx_mut(ppx_ox_idx__097_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.addr =
    (Ppx_ox_runtime.Addr.deepen__local__read [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__098_ -> (.idx_mut(ppx_ox_idx__098_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.t =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local__read [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__099_ -> (.idx_mut(ppx_ox_idx__099_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.t =
    (Ppx_ox_runtime.Addr.Ext.deepen__local__read [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__100_ -> (.idx_mut(ppx_ox_idx__100_).#foo.#bar))
    [@nontail]
  in
  ()
;;

let f__local__write (x : outer) (y : outer# array) =
  let _ : inner# Ox.ptr = (Ppx_ox_runtime.Ptr.of_idx__local__write [@inlined]) x (.foo) in
  let _ : inner# Ox.addr =
    (Ppx_ox_runtime.Addr.of_idx__local__write [@inlined]) x (.foo)
  in
  let _ : int64_u Ox.ptr =
    (Ppx_ox_runtime.Ptr.of_idx__local__write [@inlined]) x (.foo.#bar)
  in
  let _ : int64_u Ox.addr =
    (Ppx_ox_runtime.Addr.of_idx__local__write [@inlined]) x (.foo.#bar)
  in
  let _ : outer# Ox.ptr =
    let ppx_ox_i__101_ = #1L in
    let ppx_ox_array__102_ = y in
    (Ppx_ox_runtime.Ptr.of_idx__local__write [@inlined])
      ppx_ox_array__102_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__101_)
  in
  let _ : outer# Ox.addr =
    let ppx_ox_i__103_ = #1L in
    let ppx_ox_array__104_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__103_
      ~len:(Ppx_ox_runtime.array_length ppx_ox_array__104_);
    (Ppx_ox_runtime.Addr.of_idx__local__write [@inlined])
      ppx_ox_array__104_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__103_)
  in
  let _ : outer# Ox.addr =
    let ppx_ox_i__105_ = #1L in
    let ppx_ox_array__106_ = y in
    (Ppx_ox_runtime.Addr.of_idx__local__write [@inlined])
      ppx_ox_array__106_
      (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__105_)
  in
  let _ : int64_u Ox.ptr =
    let ppx_ox_i__107_ = #1L in
    let ppx_ox_array__108_ = y in
    (Ppx_ox_runtime.Ptr.deepen__local__write [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.of_idx__local__write [@inlined])
         ppx_ox_array__108_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__107_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__109_ -> (.idx_mut(ppx_ox_idx__109_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.addr =
    let ppx_ox_i__110_ = #1L in
    let ppx_ox_array__111_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__110_
      ~len:(Ppx_ox_runtime.array_length ppx_ox_array__111_);
    (Ppx_ox_runtime.Addr.deepen__local__write [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.of_idx__local__write [@inlined])
         ppx_ox_array__111_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__110_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__112_ -> (.idx_mut(ppx_ox_idx__112_).#foo.#bar))
    [@nontail]
  in
  let _ : outer# Ox.ptr = (Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_outer ()) x in
  ()
;;

let g__local__write
  (x : outer# Ox.ptr)
  (y : outer# Ox.addr)
  (z : outer# Ox.Ptr.Ext.t)
  (w : outer# Ox.Addr.Ext.t)
  =
  let _ : inner# Ox.ptr =
    (Ppx_ox_runtime.Ptr.deepen__local__write [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__113_ -> (.idx_mut(ppx_ox_idx__113_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.addr =
    (Ppx_ox_runtime.Addr.deepen__local__write [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__114_ -> (.idx_mut(ppx_ox_idx__114_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.Ptr.Ext.t =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local__write [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__115_ -> (.idx_mut(ppx_ox_idx__115_).#foo))
    [@nontail]
  in
  let _ : inner# Ox.Addr.Ext.t =
    (Ppx_ox_runtime.Addr.Ext.deepen__local__write [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__116_ -> (.idx_mut(ppx_ox_idx__116_).#foo))
    [@nontail]
  in
  let _ : int64_u Ox.ptr =
    (Ppx_ox_runtime.Ptr.deepen__local__write [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__117_ -> (.idx_mut(ppx_ox_idx__117_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.addr =
    (Ppx_ox_runtime.Addr.deepen__local__write [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__118_ -> (.idx_mut(ppx_ox_idx__118_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.t =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local__write [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__119_ -> (.idx_mut(ppx_ox_idx__119_).#foo.#bar))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.t =
    (Ppx_ox_runtime.Addr.Ext.deepen__local__write [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__120_ -> (.idx_mut(ppx_ox_idx__120_).#foo.#bar))
    [@nontail]
  in
  ()
;;

[@@@end]

[@@@expand_inline
  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write, immutable)]

  let f_imm (x : outer_imm) (y : outer_imm# iarray) =
    let _ : inner_imm# Ox.ptr_imm = [%ptr.imm x.baz] [@mode l v] in
    let _ : inner_imm# Ox.addr_imm = [%addr.imm x.baz] [@mode l v] in
    let _ : int64_u Ox.ptr_imm = [%ptr.imm x.baz.#quux] [@mode l v] in
    let _ : int64_u Ox.addr_imm = [%addr.imm x.baz.#quux] [@mode l v] in
    let _ : outer_imm# Ox.ptr_imm = [%ptr.imm y.(#1L)] [@mode l v] in
    let _ : outer_imm# Ox.addr_imm = [%addr.imm y.(#1L)] [@mode l v] in
    let _ : int64_u Ox.ptr_imm = [%ptr.imm y.(#1L).#baz.#quux] [@mode l v] in
    let _ : int64_u Ox.addr_imm = [%addr.imm y.(#1L).#baz.#quux] [@mode l v] in
    let _ : outer_imm# Ox.ptr_imm = [%ptr.imm (x : outer_imm)] in
    ()
  ;;

  let g_imm
    (x : outer_imm# Ox.ptr_imm)
    (y : outer_imm# Ox.addr_imm)
    (z : outer_imm# Ox.Ptr.Ext.Imm.t)
    (w : outer_imm# Ox.Addr.Ext.Imm.t)
    =
    let _ : inner_imm# Ox.ptr_imm = [%ptr.imm x.#baz] [@mode l v] in
    let _ : inner_imm# Ox.addr_imm = [%addr.imm y.#baz] [@mode l v] in
    let _ : inner_imm# Ox.Ptr.Ext.Imm.t = [%ptr.ext.imm z.#baz] [@mode l v] in
    let _ : inner_imm# Ox.Addr.Ext.Imm.t = [%addr.ext.imm w.#baz] [@mode l v] in
    let _ : int64_u Ox.ptr_imm = [%ptr.imm x.#baz.#quux] [@mode l v] in
    let _ : int64_u Ox.addr_imm = [%addr.imm y.#baz.#quux] [@mode l v] in
    let _ : int64_u Ox.Ptr.Ext.Imm.t = [%ptr.ext.imm z.#baz.#quux] [@mode l v] in
    let _ : int64_u Ox.Addr.Ext.Imm.t = [%addr.ext.imm w.#baz.#quux] [@mode l v] in
    ()
  ;;]]

let f_imm (x : outer_imm) (y : outer_imm# iarray) =
  let _ : inner_imm# Ox.ptr_imm = (Ppx_ox_runtime.Ptr.Imm.of_idx [@inlined]) x (.baz) in
  let _ : inner_imm# Ox.addr_imm = (Ppx_ox_runtime.Addr.Imm.of_idx [@inlined]) x (.baz) in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx [@inlined]) x (.baz.#quux)
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx [@inlined]) x (.baz.#quux)
  in
  let _ : outer_imm# Ox.ptr_imm =
    let ppx_ox_i__241_ = #1L in
    let ppx_ox_array__242_ = y in
    (Ppx_ox_runtime.Ptr.Imm.of_idx [@inlined])
      ppx_ox_array__242_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__241_)
  in
  let _ : outer_imm# Ox.addr_imm =
    let ppx_ox_i__243_ = #1L in
    let ppx_ox_array__244_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__243_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__244_);
    (Ppx_ox_runtime.Addr.Imm.of_idx [@inlined])
      ppx_ox_array__244_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__243_)
  in
  let _ : int64_u Ox.ptr_imm =
    let ppx_ox_i__245_ = #1L in
    let ppx_ox_array__246_ = y in
    (Ppx_ox_runtime.Ptr.Imm.deepen [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.Imm.of_idx [@inlined])
         ppx_ox_array__246_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__245_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__247_ ->
        (.idx_imm(ppx_ox_idx__247_).#baz.#quux)) [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    let ppx_ox_i__248_ = #1L in
    let ppx_ox_array__249_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__248_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__249_);
    (Ppx_ox_runtime.Addr.Imm.deepen [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.Imm.of_idx [@inlined])
         ppx_ox_array__249_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__248_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__250_ ->
        (.idx_imm(ppx_ox_idx__250_).#baz.#quux)) [@nontail]
  in
  let _ : outer_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_outer_imm ()) x
  in
  ()
;;

let g_imm
  (x : outer_imm# Ox.ptr_imm)
  (y : outer_imm# Ox.addr_imm)
  (z : outer_imm# Ox.Ptr.Ext.Imm.t)
  (w : outer_imm# Ox.Addr.Ext.Imm.t)
  =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__251_ -> (.idx_imm(ppx_ox_idx__251_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__252_ -> (.idx_imm(ppx_ox_idx__252_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__253_ -> (.idx_imm(ppx_ox_idx__253_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__254_ -> (.idx_imm(ppx_ox_idx__254_).#baz))
    [@nontail]
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__255_ ->
        (.idx_imm(ppx_ox_idx__255_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__256_ ->
        (.idx_imm(ppx_ox_idx__256_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__257_ ->
        (.idx_imm(ppx_ox_idx__257_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__258_ ->
        (.idx_imm(ppx_ox_idx__258_).#baz.#quux))
    [@nontail]
  in
  ()
;;

let f_imm__read (x : outer_imm) (y : outer_imm# iarray) =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__read [@inlined]) x (.baz)
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__read [@inlined]) x (.baz)
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__read [@inlined]) x (.baz.#quux)
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__read [@inlined]) x (.baz.#quux)
  in
  let _ : outer_imm# Ox.ptr_imm =
    let ppx_ox_i__259_ = #1L in
    let ppx_ox_array__260_ = y in
    (Ppx_ox_runtime.Ptr.Imm.of_idx__read [@inlined])
      ppx_ox_array__260_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__259_)
  in
  let _ : outer_imm# Ox.addr_imm =
    let ppx_ox_i__261_ = #1L in
    let ppx_ox_array__262_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__261_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__262_);
    (Ppx_ox_runtime.Addr.Imm.of_idx__read [@inlined])
      ppx_ox_array__262_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__261_)
  in
  let _ : int64_u Ox.ptr_imm =
    let ppx_ox_i__263_ = #1L in
    let ppx_ox_array__264_ = y in
    (Ppx_ox_runtime.Ptr.Imm.deepen__read [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.Imm.of_idx__read [@inlined])
         ppx_ox_array__264_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__263_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__265_ ->
        (.idx_imm(ppx_ox_idx__265_).#baz.#quux)) [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    let ppx_ox_i__266_ = #1L in
    let ppx_ox_array__267_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__266_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__267_);
    (Ppx_ox_runtime.Addr.Imm.deepen__read [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.Imm.of_idx__read [@inlined])
         ppx_ox_array__267_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__266_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__268_ ->
        (.idx_imm(ppx_ox_idx__268_).#baz.#quux)) [@nontail]
  in
  let _ : outer_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_outer_imm ()) x
  in
  ()
;;

let g_imm__read
  (x : outer_imm# Ox.ptr_imm)
  (y : outer_imm# Ox.addr_imm)
  (z : outer_imm# Ox.Ptr.Ext.Imm.t)
  (w : outer_imm# Ox.Addr.Ext.Imm.t)
  =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__read [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__269_ -> (.idx_imm(ppx_ox_idx__269_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__read [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__270_ -> (.idx_imm(ppx_ox_idx__270_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__read [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__271_ -> (.idx_imm(ppx_ox_idx__271_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__read [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__272_ -> (.idx_imm(ppx_ox_idx__272_).#baz))
    [@nontail]
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__read [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__273_ ->
        (.idx_imm(ppx_ox_idx__273_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__read [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__274_ ->
        (.idx_imm(ppx_ox_idx__274_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__read [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__275_ ->
        (.idx_imm(ppx_ox_idx__275_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__read [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__276_ ->
        (.idx_imm(ppx_ox_idx__276_).#baz.#quux))
    [@nontail]
  in
  ()
;;

let f_imm__write (x : outer_imm) (y : outer_imm# iarray) =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__write [@inlined]) x (.baz)
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__write [@inlined]) x (.baz)
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__write [@inlined]) x (.baz.#quux)
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__write [@inlined]) x (.baz.#quux)
  in
  let _ : outer_imm# Ox.ptr_imm =
    let ppx_ox_i__277_ = #1L in
    let ppx_ox_array__278_ = y in
    (Ppx_ox_runtime.Ptr.Imm.of_idx__write [@inlined])
      ppx_ox_array__278_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__277_)
  in
  let _ : outer_imm# Ox.addr_imm =
    let ppx_ox_i__279_ = #1L in
    let ppx_ox_array__280_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__279_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__280_);
    (Ppx_ox_runtime.Addr.Imm.of_idx__write [@inlined])
      ppx_ox_array__280_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__279_)
  in
  let _ : int64_u Ox.ptr_imm =
    let ppx_ox_i__281_ = #1L in
    let ppx_ox_array__282_ = y in
    (Ppx_ox_runtime.Ptr.Imm.deepen__write [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.Imm.of_idx__write [@inlined])
         ppx_ox_array__282_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__281_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__283_ ->
        (.idx_imm(ppx_ox_idx__283_).#baz.#quux)) [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    let ppx_ox_i__284_ = #1L in
    let ppx_ox_array__285_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__284_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__285_);
    (Ppx_ox_runtime.Addr.Imm.deepen__write [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.Imm.of_idx__write [@inlined])
         ppx_ox_array__285_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__284_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__286_ ->
        (.idx_imm(ppx_ox_idx__286_).#baz.#quux)) [@nontail]
  in
  let _ : outer_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_outer_imm ()) x
  in
  ()
;;

let g_imm__write
  (x : outer_imm# Ox.ptr_imm)
  (y : outer_imm# Ox.addr_imm)
  (z : outer_imm# Ox.Ptr.Ext.Imm.t)
  (w : outer_imm# Ox.Addr.Ext.Imm.t)
  =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__write [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__287_ -> (.idx_imm(ppx_ox_idx__287_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__write [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__288_ -> (.idx_imm(ppx_ox_idx__288_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__write [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__289_ -> (.idx_imm(ppx_ox_idx__289_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__write [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__290_ -> (.idx_imm(ppx_ox_idx__290_).#baz))
    [@nontail]
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__write [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__291_ ->
        (.idx_imm(ppx_ox_idx__291_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__write [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__292_ ->
        (.idx_imm(ppx_ox_idx__292_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__write [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__293_ ->
        (.idx_imm(ppx_ox_idx__293_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__write [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__294_ ->
        (.idx_imm(ppx_ox_idx__294_).#baz.#quux))
    [@nontail]
  in
  ()
;;

let f_imm__immutable (x : outer_imm) (y : outer_imm# iarray) =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__immutable [@inlined]) x (.baz)
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__immutable [@inlined]) x (.baz)
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__immutable [@inlined]) x (.baz.#quux)
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__immutable [@inlined]) x (.baz.#quux)
  in
  let _ : outer_imm# Ox.ptr_imm =
    let ppx_ox_i__295_ = #1L in
    let ppx_ox_array__296_ = y in
    (Ppx_ox_runtime.Ptr.Imm.of_idx__immutable [@inlined])
      ppx_ox_array__296_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__295_)
  in
  let _ : outer_imm# Ox.addr_imm =
    let ppx_ox_i__297_ = #1L in
    let ppx_ox_array__298_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__297_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__298_);
    (Ppx_ox_runtime.Addr.Imm.of_idx__immutable [@inlined])
      ppx_ox_array__298_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__297_)
  in
  let _ : int64_u Ox.ptr_imm =
    let ppx_ox_i__299_ = #1L in
    let ppx_ox_array__300_ = y in
    (Ppx_ox_runtime.Ptr.Imm.deepen__immutable [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.Imm.of_idx__immutable [@inlined])
         ppx_ox_array__300_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__299_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__301_ ->
        (.idx_imm(ppx_ox_idx__301_).#baz.#quux)) [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    let ppx_ox_i__302_ = #1L in
    let ppx_ox_array__303_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__302_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__303_);
    (Ppx_ox_runtime.Addr.Imm.deepen__immutable [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.Imm.of_idx__immutable [@inlined])
         ppx_ox_array__303_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__302_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__304_ ->
        (.idx_imm(ppx_ox_idx__304_).#baz.#quux)) [@nontail]
  in
  let _ : outer_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_outer_imm ()) x
  in
  ()
;;

let g_imm__immutable
  (x : outer_imm# Ox.ptr_imm)
  (y : outer_imm# Ox.addr_imm)
  (z : outer_imm# Ox.Ptr.Ext.Imm.t)
  (w : outer_imm# Ox.Addr.Ext.Imm.t)
  =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__immutable [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__305_ -> (.idx_imm(ppx_ox_idx__305_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__immutable [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__306_ -> (.idx_imm(ppx_ox_idx__306_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__immutable [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__307_ -> (.idx_imm(ppx_ox_idx__307_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__immutable [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__308_ -> (.idx_imm(ppx_ox_idx__308_).#baz))
    [@nontail]
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__immutable [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__309_ ->
        (.idx_imm(ppx_ox_idx__309_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__immutable [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__310_ ->
        (.idx_imm(ppx_ox_idx__310_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__immutable [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__311_ ->
        (.idx_imm(ppx_ox_idx__311_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__immutable [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__312_ ->
        (.idx_imm(ppx_ox_idx__312_).#baz.#quux))
    [@nontail]
  in
  ()
;;

let f_imm__local (x : outer_imm) (y : outer_imm# iarray) =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__local [@inlined]) x (.baz)
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__local [@inlined]) x (.baz)
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__local [@inlined]) x (.baz.#quux)
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__local [@inlined]) x (.baz.#quux)
  in
  let _ : outer_imm# Ox.ptr_imm =
    let ppx_ox_i__313_ = #1L in
    let ppx_ox_array__314_ = y in
    (Ppx_ox_runtime.Ptr.Imm.of_idx__local [@inlined])
      ppx_ox_array__314_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__313_)
  in
  let _ : outer_imm# Ox.addr_imm =
    let ppx_ox_i__315_ = #1L in
    let ppx_ox_array__316_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__315_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__316_);
    (Ppx_ox_runtime.Addr.Imm.of_idx__local [@inlined])
      ppx_ox_array__316_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__315_)
  in
  let _ : int64_u Ox.ptr_imm =
    let ppx_ox_i__317_ = #1L in
    let ppx_ox_array__318_ = y in
    (Ppx_ox_runtime.Ptr.Imm.deepen__local [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.Imm.of_idx__local [@inlined])
         ppx_ox_array__318_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__317_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__319_ ->
        (.idx_imm(ppx_ox_idx__319_).#baz.#quux)) [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    let ppx_ox_i__320_ = #1L in
    let ppx_ox_array__321_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__320_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__321_);
    (Ppx_ox_runtime.Addr.Imm.deepen__local [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.Imm.of_idx__local [@inlined])
         ppx_ox_array__321_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__320_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__322_ ->
        (.idx_imm(ppx_ox_idx__322_).#baz.#quux)) [@nontail]
  in
  let _ : outer_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_outer_imm ()) x
  in
  ()
;;

let g_imm__local
  (x : outer_imm# Ox.ptr_imm)
  (y : outer_imm# Ox.addr_imm)
  (z : outer_imm# Ox.Ptr.Ext.Imm.t)
  (w : outer_imm# Ox.Addr.Ext.Imm.t)
  =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__local [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__323_ -> (.idx_imm(ppx_ox_idx__323_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__local [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__324_ -> (.idx_imm(ppx_ox_idx__324_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__local [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__325_ -> (.idx_imm(ppx_ox_idx__325_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__local [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__326_ -> (.idx_imm(ppx_ox_idx__326_).#baz))
    [@nontail]
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__local [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__327_ ->
        (.idx_imm(ppx_ox_idx__327_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__local [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__328_ ->
        (.idx_imm(ppx_ox_idx__328_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__local [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__329_ ->
        (.idx_imm(ppx_ox_idx__329_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__local [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__330_ ->
        (.idx_imm(ppx_ox_idx__330_).#baz.#quux))
    [@nontail]
  in
  ()
;;

let f_imm__local__read (x : outer_imm) (y : outer_imm# iarray) =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__local__read [@inlined]) x (.baz)
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__local__read [@inlined]) x (.baz)
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__local__read [@inlined]) x (.baz.#quux)
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__local__read [@inlined]) x (.baz.#quux)
  in
  let _ : outer_imm# Ox.ptr_imm =
    let ppx_ox_i__331_ = #1L in
    let ppx_ox_array__332_ = y in
    (Ppx_ox_runtime.Ptr.Imm.of_idx__local__read [@inlined])
      ppx_ox_array__332_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__331_)
  in
  let _ : outer_imm# Ox.addr_imm =
    let ppx_ox_i__333_ = #1L in
    let ppx_ox_array__334_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__333_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__334_);
    (Ppx_ox_runtime.Addr.Imm.of_idx__local__read [@inlined])
      ppx_ox_array__334_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__333_)
  in
  let _ : int64_u Ox.ptr_imm =
    let ppx_ox_i__335_ = #1L in
    let ppx_ox_array__336_ = y in
    (Ppx_ox_runtime.Ptr.Imm.deepen__local__read [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.Imm.of_idx__local__read [@inlined])
         ppx_ox_array__336_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__335_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__337_ ->
        (.idx_imm(ppx_ox_idx__337_).#baz.#quux)) [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    let ppx_ox_i__338_ = #1L in
    let ppx_ox_array__339_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__338_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__339_);
    (Ppx_ox_runtime.Addr.Imm.deepen__local__read [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.Imm.of_idx__local__read [@inlined])
         ppx_ox_array__339_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__338_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__340_ ->
        (.idx_imm(ppx_ox_idx__340_).#baz.#quux)) [@nontail]
  in
  let _ : outer_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_outer_imm ()) x
  in
  ()
;;

let g_imm__local__read
  (x : outer_imm# Ox.ptr_imm)
  (y : outer_imm# Ox.addr_imm)
  (z : outer_imm# Ox.Ptr.Ext.Imm.t)
  (w : outer_imm# Ox.Addr.Ext.Imm.t)
  =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__local__read [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__341_ -> (.idx_imm(ppx_ox_idx__341_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__local__read [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__342_ -> (.idx_imm(ppx_ox_idx__342_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__local__read [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__343_ -> (.idx_imm(ppx_ox_idx__343_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__local__read [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__344_ -> (.idx_imm(ppx_ox_idx__344_).#baz))
    [@nontail]
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__local__read [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__345_ ->
        (.idx_imm(ppx_ox_idx__345_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__local__read [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__346_ ->
        (.idx_imm(ppx_ox_idx__346_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__local__read [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__347_ ->
        (.idx_imm(ppx_ox_idx__347_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__local__read [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__348_ ->
        (.idx_imm(ppx_ox_idx__348_).#baz.#quux))
    [@nontail]
  in
  ()
;;

let f_imm__local__write (x : outer_imm) (y : outer_imm# iarray) =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__local__write [@inlined]) x (.baz)
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__local__write [@inlined]) x (.baz)
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__local__write [@inlined]) x (.baz.#quux)
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__local__write [@inlined]) x (.baz.#quux)
  in
  let _ : outer_imm# Ox.ptr_imm =
    let ppx_ox_i__349_ = #1L in
    let ppx_ox_array__350_ = y in
    (Ppx_ox_runtime.Ptr.Imm.of_idx__local__write [@inlined])
      ppx_ox_array__350_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__349_)
  in
  let _ : outer_imm# Ox.addr_imm =
    let ppx_ox_i__351_ = #1L in
    let ppx_ox_array__352_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__351_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__352_);
    (Ppx_ox_runtime.Addr.Imm.of_idx__local__write [@inlined])
      ppx_ox_array__352_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__351_)
  in
  let _ : int64_u Ox.ptr_imm =
    let ppx_ox_i__353_ = #1L in
    let ppx_ox_array__354_ = y in
    (Ppx_ox_runtime.Ptr.Imm.deepen__local__write [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.Imm.of_idx__local__write [@inlined])
         ppx_ox_array__354_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__353_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__355_ ->
        (.idx_imm(ppx_ox_idx__355_).#baz.#quux)) [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    let ppx_ox_i__356_ = #1L in
    let ppx_ox_array__357_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__356_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__357_);
    (Ppx_ox_runtime.Addr.Imm.deepen__local__write [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.Imm.of_idx__local__write [@inlined])
         ppx_ox_array__357_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__356_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__358_ ->
        (.idx_imm(ppx_ox_idx__358_).#baz.#quux)) [@nontail]
  in
  let _ : outer_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_outer_imm ()) x
  in
  ()
;;

let g_imm__local__write
  (x : outer_imm# Ox.ptr_imm)
  (y : outer_imm# Ox.addr_imm)
  (z : outer_imm# Ox.Ptr.Ext.Imm.t)
  (w : outer_imm# Ox.Addr.Ext.Imm.t)
  =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__local__write [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__359_ -> (.idx_imm(ppx_ox_idx__359_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__local__write [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__360_ -> (.idx_imm(ppx_ox_idx__360_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__local__write [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__361_ -> (.idx_imm(ppx_ox_idx__361_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__local__write [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__362_ -> (.idx_imm(ppx_ox_idx__362_).#baz))
    [@nontail]
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__local__write [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__363_ ->
        (.idx_imm(ppx_ox_idx__363_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__local__write [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__364_ ->
        (.idx_imm(ppx_ox_idx__364_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__local__write [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__365_ ->
        (.idx_imm(ppx_ox_idx__365_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__local__write [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__366_ ->
        (.idx_imm(ppx_ox_idx__366_).#baz.#quux))
    [@nontail]
  in
  ()
;;

let f_imm__local__immutable (x : outer_imm) (y : outer_imm# iarray) =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__local__immutable [@inlined]) x (.baz)
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__local__immutable [@inlined]) x (.baz)
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_idx__local__immutable [@inlined]) x (.baz.#quux)
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.of_idx__local__immutable [@inlined]) x (.baz.#quux)
  in
  let _ : outer_imm# Ox.ptr_imm =
    let ppx_ox_i__367_ = #1L in
    let ppx_ox_array__368_ = y in
    (Ppx_ox_runtime.Ptr.Imm.of_idx__local__immutable [@inlined])
      ppx_ox_array__368_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__367_)
  in
  let _ : outer_imm# Ox.addr_imm =
    let ppx_ox_i__369_ = #1L in
    let ppx_ox_array__370_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__369_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__370_);
    (Ppx_ox_runtime.Addr.Imm.of_idx__local__immutable [@inlined])
      ppx_ox_array__370_
      (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__369_)
  in
  let _ : int64_u Ox.ptr_imm =
    let ppx_ox_i__371_ = #1L in
    let ppx_ox_array__372_ = y in
    (Ppx_ox_runtime.Ptr.Imm.deepen__local__immutable [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Ptr.Imm.of_idx__local__immutable [@inlined])
         ppx_ox_array__372_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__371_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__373_ ->
        (.idx_imm(ppx_ox_idx__373_).#baz.#quux)) [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    let ppx_ox_i__374_ = #1L in
    let ppx_ox_array__375_ = y in
    Ppx_ox_runtime.check_bounds
      ~i:ppx_ox_i__374_
      ~len:(Ppx_ox_runtime.iarray_length ppx_ox_array__375_);
    (Ppx_ox_runtime.Addr.Imm.deepen__local__immutable [@inlined] [@zero_alloc assume])
      ((Ppx_ox_runtime.Addr.Imm.of_idx__local__immutable [@inlined])
         ppx_ox_array__375_
         (Ppx_ox_runtime.Idx.Imm.unsafe_of_iarray_index ppx_ox_i__374_))
      ~f:(stack_ fun [@inline] ppx_ox_idx__376_ ->
        (.idx_imm(ppx_ox_idx__376_).#baz.#quux)) [@nontail]
  in
  let _ : outer_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_outer_imm ()) x
  in
  ()
;;

let g_imm__local__immutable
  (x : outer_imm# Ox.ptr_imm)
  (y : outer_imm# Ox.addr_imm)
  (z : outer_imm# Ox.Ptr.Ext.Imm.t)
  (w : outer_imm# Ox.Addr.Ext.Imm.t)
  =
  let _ : inner_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__local__immutable [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__377_ -> (.idx_imm(ppx_ox_idx__377_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__local__immutable [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__378_ -> (.idx_imm(ppx_ox_idx__378_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__local__immutable [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__379_ -> (.idx_imm(ppx_ox_idx__379_).#baz))
    [@nontail]
  in
  let _ : inner_imm# Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__local__immutable [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__380_ -> (.idx_imm(ppx_ox_idx__380_).#baz))
    [@nontail]
  in
  let _ : int64_u Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.deepen__local__immutable [@inlined] [@zero_alloc assume])
      x
      ~f:(stack_ fun [@inline] ppx_ox_idx__381_ ->
        (.idx_imm(ppx_ox_idx__381_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.addr_imm =
    (Ppx_ox_runtime.Addr.Imm.deepen__local__immutable [@inlined] [@zero_alloc assume])
      y
      ~f:(stack_ fun [@inline] ppx_ox_idx__382_ ->
        (.idx_imm(ppx_ox_idx__382_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Ptr.Ext.Imm.t =
    (Ppx_ox_runtime.Ptr.Ext.Imm.deepen__local__immutable [@inlined] [@zero_alloc assume])
      z
      ~f:(stack_ fun [@inline] ppx_ox_idx__383_ ->
        (.idx_imm(ppx_ox_idx__383_).#baz.#quux))
    [@nontail]
  in
  let _ : int64_u Ox.Addr.Ext.Imm.t =
    (Ppx_ox_runtime.Addr.Ext.Imm.deepen__local__immutable [@inlined] [@zero_alloc assume])
      w
      ~f:(stack_ fun [@inline] ppx_ox_idx__384_ ->
        (.idx_imm(ppx_ox_idx__384_).#baz.#quux))
    [@nontail]
  in
  ()
;;

[@@@end]

type fat =
  { inner : inner#
  ; outer : outer#
  }

[@@@expand_inline
  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let h (x : fat# Ox.ptr @ l v) : #(inner# Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ l v =
    (let%ptr #{ inner; outer = #{ foo } as bar } @ l v = x in
     #(inner, foo, bar))
    [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;

  let h_ext (x : fat# Ox.Ptr.Ext.t @ l v)
    : #(inner# Ox.Ptr.Ext.t * inner# Ox.Ptr.Ext.t * outer# Ox.Ptr.Ext.t) @ l v
    =
    (let%ptr.ext #{ inner; outer = #{ foo } as bar } @ l v = x in
     #(inner, foo, bar))
    [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;]]

let h (x : fat# Ox.ptr @ global read_write)
  : #(inner# Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ global read_write
  =
  let ppx_ox_destruct__529_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__536_ () =
      let ppx_ox_destruct_exhaustive_witness__537_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__537_
        (fun () -> ppx_ox_destruct__529_)
        (fun #{ inner; outer = #{ foo } as bar } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__530_ =
    (Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__529_
      ~f:(stack_ fun [@inline] ppx_ox_idx__531_ -> (.idx_mut(ppx_ox_idx__531_).#inner))
    [@nontail]
  in
  let inner = ppx_ox_destruct__530_ in
  let ppx_ox_destruct__532_ =
    (Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__529_
      ~f:(stack_ fun [@inline] ppx_ox_idx__535_ -> (.idx_mut(ppx_ox_idx__535_).#outer))
    [@nontail]
  in
  let bar = ppx_ox_destruct__532_ in
  let ppx_ox_destruct__533_ =
    (Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
      bar
      ~f:(stack_ fun [@inline] ppx_ox_idx__534_ -> (.idx_mut(ppx_ox_idx__534_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__533_ in
  #(inner, foo, bar)
;;

let h_ext (x : fat# Ox.Ptr.Ext.t @ global read_write)
  : #(inner# Ox.Ptr.Ext.t * inner# Ox.Ptr.Ext.t * outer# Ox.Ptr.Ext.t) @ global read_write
  =
  let ppx_ox_destruct__538_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__545_ () =
      let ppx_ox_destruct_exhaustive_witness__546_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.Ext.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__546_
        (fun () -> ppx_ox_destruct__538_)
        (fun #{ inner; outer = #{ foo } as bar } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__539_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__538_
      ~f:(stack_ fun [@inline] ppx_ox_idx__540_ -> (.idx_mut(ppx_ox_idx__540_).#inner))
    [@nontail]
  in
  let inner = ppx_ox_destruct__539_ in
  let ppx_ox_destruct__541_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__538_
      ~f:(stack_ fun [@inline] ppx_ox_idx__544_ -> (.idx_mut(ppx_ox_idx__544_).#outer))
    [@nontail]
  in
  let bar = ppx_ox_destruct__541_ in
  let ppx_ox_destruct__542_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen [@inlined] [@zero_alloc assume])
      bar
      ~f:(stack_ fun [@inline] ppx_ox_idx__543_ -> (.idx_mut(ppx_ox_idx__543_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__542_ in
  #(inner, foo, bar)
;;

let h__read (x : fat# Ox.ptr @ global read)
  : #(inner# Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ global read
  =
  let ppx_ox_destruct__547_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__554_ () =
      let ppx_ox_destruct_exhaustive_witness__555_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__555_
        (fun () -> ppx_ox_destruct__547_)
        (fun #{ inner; outer = #{ foo } as bar } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__548_ =
    (Ppx_ox_runtime.Ptr.deepen__read [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__547_
      ~f:(stack_ fun [@inline] ppx_ox_idx__549_ -> (.idx_mut(ppx_ox_idx__549_).#inner))
    [@nontail]
  in
  let inner = ppx_ox_destruct__548_ in
  let ppx_ox_destruct__550_ =
    (Ppx_ox_runtime.Ptr.deepen__read [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__547_
      ~f:(stack_ fun [@inline] ppx_ox_idx__553_ -> (.idx_mut(ppx_ox_idx__553_).#outer))
    [@nontail]
  in
  let bar = ppx_ox_destruct__550_ in
  let ppx_ox_destruct__551_ =
    (Ppx_ox_runtime.Ptr.deepen__read [@inlined] [@zero_alloc assume])
      bar
      ~f:(stack_ fun [@inline] ppx_ox_idx__552_ -> (.idx_mut(ppx_ox_idx__552_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__551_ in
  #(inner, foo, bar)
;;

let h_ext__read (x : fat# Ox.Ptr.Ext.t @ global read)
  : #(inner# Ox.Ptr.Ext.t * inner# Ox.Ptr.Ext.t * outer# Ox.Ptr.Ext.t) @ global read
  =
  let ppx_ox_destruct__556_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__563_ () =
      let ppx_ox_destruct_exhaustive_witness__564_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.Ext.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__564_
        (fun () -> ppx_ox_destruct__556_)
        (fun #{ inner; outer = #{ foo } as bar } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__557_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__read [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__556_
      ~f:(stack_ fun [@inline] ppx_ox_idx__558_ -> (.idx_mut(ppx_ox_idx__558_).#inner))
    [@nontail]
  in
  let inner = ppx_ox_destruct__557_ in
  let ppx_ox_destruct__559_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__read [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__556_
      ~f:(stack_ fun [@inline] ppx_ox_idx__562_ -> (.idx_mut(ppx_ox_idx__562_).#outer))
    [@nontail]
  in
  let bar = ppx_ox_destruct__559_ in
  let ppx_ox_destruct__560_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__read [@inlined] [@zero_alloc assume])
      bar
      ~f:(stack_ fun [@inline] ppx_ox_idx__561_ -> (.idx_mut(ppx_ox_idx__561_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__560_ in
  #(inner, foo, bar)
;;

let h__write (x : fat# Ox.ptr @ global write)
  : #(inner# Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ global write
  =
  let ppx_ox_destruct__565_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__572_ () =
      let ppx_ox_destruct_exhaustive_witness__573_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__573_
        (fun () -> ppx_ox_destruct__565_)
        (fun #{ inner; outer = #{ foo } as bar } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__566_ =
    (Ppx_ox_runtime.Ptr.deepen__write [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__565_
      ~f:(stack_ fun [@inline] ppx_ox_idx__567_ -> (.idx_mut(ppx_ox_idx__567_).#inner))
    [@nontail]
  in
  let inner = ppx_ox_destruct__566_ in
  let ppx_ox_destruct__568_ =
    (Ppx_ox_runtime.Ptr.deepen__write [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__565_
      ~f:(stack_ fun [@inline] ppx_ox_idx__571_ -> (.idx_mut(ppx_ox_idx__571_).#outer))
    [@nontail]
  in
  let bar = ppx_ox_destruct__568_ in
  let ppx_ox_destruct__569_ =
    (Ppx_ox_runtime.Ptr.deepen__write [@inlined] [@zero_alloc assume])
      bar
      ~f:(stack_ fun [@inline] ppx_ox_idx__570_ -> (.idx_mut(ppx_ox_idx__570_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__569_ in
  #(inner, foo, bar)
;;

let h_ext__write (x : fat# Ox.Ptr.Ext.t @ global write)
  : #(inner# Ox.Ptr.Ext.t * inner# Ox.Ptr.Ext.t * outer# Ox.Ptr.Ext.t) @ global write
  =
  let ppx_ox_destruct__574_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__581_ () =
      let ppx_ox_destruct_exhaustive_witness__582_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.Ext.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__582_
        (fun () -> ppx_ox_destruct__574_)
        (fun #{ inner; outer = #{ foo } as bar } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__575_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__write [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__574_
      ~f:(stack_ fun [@inline] ppx_ox_idx__576_ -> (.idx_mut(ppx_ox_idx__576_).#inner))
    [@nontail]
  in
  let inner = ppx_ox_destruct__575_ in
  let ppx_ox_destruct__577_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__write [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__574_
      ~f:(stack_ fun [@inline] ppx_ox_idx__580_ -> (.idx_mut(ppx_ox_idx__580_).#outer))
    [@nontail]
  in
  let bar = ppx_ox_destruct__577_ in
  let ppx_ox_destruct__578_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__write [@inlined] [@zero_alloc assume])
      bar
      ~f:(stack_ fun [@inline] ppx_ox_idx__579_ -> (.idx_mut(ppx_ox_idx__579_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__578_ in
  #(inner, foo, bar)
;;

let h__local (x : fat# Ox.ptr @ local read_write)
  : #(inner# Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ local read_write
  = exclave_
  let ppx_ox_destruct__583_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__590_ () =
      let ppx_ox_destruct_exhaustive_witness__591_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__591_
        (fun () -> ppx_ox_destruct__583_)
        (fun #{ inner; outer = #{ foo } as bar } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__584_ =
    (Ppx_ox_runtime.Ptr.deepen__local [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__583_
      ~f:(stack_ fun [@inline] ppx_ox_idx__585_ -> (.idx_mut(ppx_ox_idx__585_).#inner))
    [@nontail]
  in
  let inner = ppx_ox_destruct__584_ in
  let ppx_ox_destruct__586_ =
    (Ppx_ox_runtime.Ptr.deepen__local [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__583_
      ~f:(stack_ fun [@inline] ppx_ox_idx__589_ -> (.idx_mut(ppx_ox_idx__589_).#outer))
    [@nontail]
  in
  let bar = ppx_ox_destruct__586_ in
  let ppx_ox_destruct__587_ =
    (Ppx_ox_runtime.Ptr.deepen__local [@inlined] [@zero_alloc assume])
      bar
      ~f:(stack_ fun [@inline] ppx_ox_idx__588_ -> (.idx_mut(ppx_ox_idx__588_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__587_ in
  #(inner, foo, bar)
;;

let h_ext__local (x : fat# Ox.Ptr.Ext.t @ local read_write)
  : #(inner# Ox.Ptr.Ext.t * inner# Ox.Ptr.Ext.t * outer# Ox.Ptr.Ext.t) @ local read_write
  = exclave_
  let ppx_ox_destruct__592_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__599_ () =
      let ppx_ox_destruct_exhaustive_witness__600_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.Ext.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__600_
        (fun () -> ppx_ox_destruct__592_)
        (fun #{ inner; outer = #{ foo } as bar } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__593_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__592_
      ~f:(stack_ fun [@inline] ppx_ox_idx__594_ -> (.idx_mut(ppx_ox_idx__594_).#inner))
    [@nontail]
  in
  let inner = ppx_ox_destruct__593_ in
  let ppx_ox_destruct__595_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__592_
      ~f:(stack_ fun [@inline] ppx_ox_idx__598_ -> (.idx_mut(ppx_ox_idx__598_).#outer))
    [@nontail]
  in
  let bar = ppx_ox_destruct__595_ in
  let ppx_ox_destruct__596_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local [@inlined] [@zero_alloc assume])
      bar
      ~f:(stack_ fun [@inline] ppx_ox_idx__597_ -> (.idx_mut(ppx_ox_idx__597_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__596_ in
  #(inner, foo, bar)
;;

let h__local__read (x : fat# Ox.ptr @ local read)
  : #(inner# Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ local read
  = exclave_
  let ppx_ox_destruct__601_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__608_ () =
      let ppx_ox_destruct_exhaustive_witness__609_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__609_
        (fun () -> ppx_ox_destruct__601_)
        (fun #{ inner; outer = #{ foo } as bar } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__602_ =
    (Ppx_ox_runtime.Ptr.deepen__local__read [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__601_
      ~f:(stack_ fun [@inline] ppx_ox_idx__603_ -> (.idx_mut(ppx_ox_idx__603_).#inner))
    [@nontail]
  in
  let inner = ppx_ox_destruct__602_ in
  let ppx_ox_destruct__604_ =
    (Ppx_ox_runtime.Ptr.deepen__local__read [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__601_
      ~f:(stack_ fun [@inline] ppx_ox_idx__607_ -> (.idx_mut(ppx_ox_idx__607_).#outer))
    [@nontail]
  in
  let bar = ppx_ox_destruct__604_ in
  let ppx_ox_destruct__605_ =
    (Ppx_ox_runtime.Ptr.deepen__local__read [@inlined] [@zero_alloc assume])
      bar
      ~f:(stack_ fun [@inline] ppx_ox_idx__606_ -> (.idx_mut(ppx_ox_idx__606_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__605_ in
  #(inner, foo, bar)
;;

let h_ext__local__read (x : fat# Ox.Ptr.Ext.t @ local read)
  : #(inner# Ox.Ptr.Ext.t * inner# Ox.Ptr.Ext.t * outer# Ox.Ptr.Ext.t) @ local read
  = exclave_
  let ppx_ox_destruct__610_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__617_ () =
      let ppx_ox_destruct_exhaustive_witness__618_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.Ext.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__618_
        (fun () -> ppx_ox_destruct__610_)
        (fun #{ inner; outer = #{ foo } as bar } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__611_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local__read [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__610_
      ~f:(stack_ fun [@inline] ppx_ox_idx__612_ -> (.idx_mut(ppx_ox_idx__612_).#inner))
    [@nontail]
  in
  let inner = ppx_ox_destruct__611_ in
  let ppx_ox_destruct__613_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local__read [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__610_
      ~f:(stack_ fun [@inline] ppx_ox_idx__616_ -> (.idx_mut(ppx_ox_idx__616_).#outer))
    [@nontail]
  in
  let bar = ppx_ox_destruct__613_ in
  let ppx_ox_destruct__614_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local__read [@inlined] [@zero_alloc assume])
      bar
      ~f:(stack_ fun [@inline] ppx_ox_idx__615_ -> (.idx_mut(ppx_ox_idx__615_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__614_ in
  #(inner, foo, bar)
;;

let h__local__write (x : fat# Ox.ptr @ local write)
  : #(inner# Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ local write
  = exclave_
  let ppx_ox_destruct__619_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__626_ () =
      let ppx_ox_destruct_exhaustive_witness__627_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__627_
        (fun () -> ppx_ox_destruct__619_)
        (fun #{ inner; outer = #{ foo } as bar } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__620_ =
    (Ppx_ox_runtime.Ptr.deepen__local__write [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__619_
      ~f:(stack_ fun [@inline] ppx_ox_idx__621_ -> (.idx_mut(ppx_ox_idx__621_).#inner))
    [@nontail]
  in
  let inner = ppx_ox_destruct__620_ in
  let ppx_ox_destruct__622_ =
    (Ppx_ox_runtime.Ptr.deepen__local__write [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__619_
      ~f:(stack_ fun [@inline] ppx_ox_idx__625_ -> (.idx_mut(ppx_ox_idx__625_).#outer))
    [@nontail]
  in
  let bar = ppx_ox_destruct__622_ in
  let ppx_ox_destruct__623_ =
    (Ppx_ox_runtime.Ptr.deepen__local__write [@inlined] [@zero_alloc assume])
      bar
      ~f:(stack_ fun [@inline] ppx_ox_idx__624_ -> (.idx_mut(ppx_ox_idx__624_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__623_ in
  #(inner, foo, bar)
;;

let h_ext__local__write (x : fat# Ox.Ptr.Ext.t @ local write)
  : #(inner# Ox.Ptr.Ext.t * inner# Ox.Ptr.Ext.t * outer# Ox.Ptr.Ext.t) @ local write
  = exclave_
  let ppx_ox_destruct__628_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__635_ () =
      let ppx_ox_destruct_exhaustive_witness__636_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.Ext.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__636_
        (fun () -> ppx_ox_destruct__628_)
        (fun #{ inner; outer = #{ foo } as bar } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__629_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local__write [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__628_
      ~f:(stack_ fun [@inline] ppx_ox_idx__630_ -> (.idx_mut(ppx_ox_idx__630_).#inner))
    [@nontail]
  in
  let inner = ppx_ox_destruct__629_ in
  let ppx_ox_destruct__631_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local__write [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__628_
      ~f:(stack_ fun [@inline] ppx_ox_idx__634_ -> (.idx_mut(ppx_ox_idx__634_).#outer))
    [@nontail]
  in
  let bar = ppx_ox_destruct__631_ in
  let ppx_ox_destruct__632_ =
    (Ppx_ox_runtime.Ptr.Ext.deepen__local__write [@inlined] [@zero_alloc assume])
      bar
      ~f:(stack_ fun [@inline] ppx_ox_idx__633_ -> (.idx_mut(ppx_ox_idx__633_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__632_ in
  #(inner, foo, bar)
;;

[@@@end]

type fat_box =
  { mutable inner : inner#
  ; mutable outer : outer#
  }

[@@@expand_inline
  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let h_box (x : fat_box @ l v) : #(int64_u Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ l v =
    (let%ptr { inner = #{ bar }; outer = #{ foo } as outer } @ l v = x in
     #(bar, foo, outer))
    [@exclave_if_local l ~reasons:[ May_return_regional ]]
  ;;]]

let h_box (x : fat_box @ global read_write)
  : #(int64_u Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ global read_write
  =
  let ppx_ox_destruct__745_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__752_ () =
      let ppx_ox_destruct_exhaustive_witness__753_
        (type a : any)
        (_ : unit -> a @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__753_
        (fun () -> ppx_ox_destruct__745_)
        (fun { inner = #{ bar }; outer = #{ foo } as outer } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__746_ =
    (Ppx_ox_runtime.Ptr.of_idx [@inlined]) ppx_ox_destruct__745_ (.inner)
  in
  let ppx_ox_destruct__747_ =
    (Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__746_
      ~f:(stack_ fun [@inline] ppx_ox_idx__748_ -> (.idx_mut(ppx_ox_idx__748_).#bar))
    [@nontail]
  in
  let bar = ppx_ox_destruct__747_ in
  let ppx_ox_destruct__749_ =
    (Ppx_ox_runtime.Ptr.of_idx [@inlined]) ppx_ox_destruct__745_ (.outer)
  in
  let outer = ppx_ox_destruct__749_ in
  let ppx_ox_destruct__750_ =
    (Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
      outer
      ~f:(stack_ fun [@inline] ppx_ox_idx__751_ -> (.idx_mut(ppx_ox_idx__751_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__750_ in
  #(bar, foo, outer)
;;

let h_box__read (x : fat_box @ global read)
  : #(int64_u Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ global read
  =
  let ppx_ox_destruct__754_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__761_ () =
      let ppx_ox_destruct_exhaustive_witness__762_
        (type a : any)
        (_ : unit -> a @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__762_
        (fun () -> ppx_ox_destruct__754_)
        (fun { inner = #{ bar }; outer = #{ foo } as outer } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__755_ =
    (Ppx_ox_runtime.Ptr.of_idx__read [@inlined]) ppx_ox_destruct__754_ (.inner)
  in
  let ppx_ox_destruct__756_ =
    (Ppx_ox_runtime.Ptr.deepen__read [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__755_
      ~f:(stack_ fun [@inline] ppx_ox_idx__757_ -> (.idx_mut(ppx_ox_idx__757_).#bar))
    [@nontail]
  in
  let bar = ppx_ox_destruct__756_ in
  let ppx_ox_destruct__758_ =
    (Ppx_ox_runtime.Ptr.of_idx__read [@inlined]) ppx_ox_destruct__754_ (.outer)
  in
  let outer = ppx_ox_destruct__758_ in
  let ppx_ox_destruct__759_ =
    (Ppx_ox_runtime.Ptr.deepen__read [@inlined] [@zero_alloc assume])
      outer
      ~f:(stack_ fun [@inline] ppx_ox_idx__760_ -> (.idx_mut(ppx_ox_idx__760_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__759_ in
  #(bar, foo, outer)
;;

let h_box__write (x : fat_box @ global write)
  : #(int64_u Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ global write
  =
  let ppx_ox_destruct__763_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__770_ () =
      let ppx_ox_destruct_exhaustive_witness__771_
        (type a : any)
        (_ : unit -> a @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__771_
        (fun () -> ppx_ox_destruct__763_)
        (fun { inner = #{ bar }; outer = #{ foo } as outer } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__764_ =
    (Ppx_ox_runtime.Ptr.of_idx__write [@inlined]) ppx_ox_destruct__763_ (.inner)
  in
  let ppx_ox_destruct__765_ =
    (Ppx_ox_runtime.Ptr.deepen__write [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__764_
      ~f:(stack_ fun [@inline] ppx_ox_idx__766_ -> (.idx_mut(ppx_ox_idx__766_).#bar))
    [@nontail]
  in
  let bar = ppx_ox_destruct__765_ in
  let ppx_ox_destruct__767_ =
    (Ppx_ox_runtime.Ptr.of_idx__write [@inlined]) ppx_ox_destruct__763_ (.outer)
  in
  let outer = ppx_ox_destruct__767_ in
  let ppx_ox_destruct__768_ =
    (Ppx_ox_runtime.Ptr.deepen__write [@inlined] [@zero_alloc assume])
      outer
      ~f:(stack_ fun [@inline] ppx_ox_idx__769_ -> (.idx_mut(ppx_ox_idx__769_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__768_ in
  #(bar, foo, outer)
;;

let h_box__local (x : fat_box @ local read_write)
  : #(int64_u Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ local read_write
  = exclave_
  let ppx_ox_destruct__772_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__779_ () =
      let ppx_ox_destruct_exhaustive_witness__780_
        (type a : any)
        (_ : unit -> a @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__780_
        (fun () -> ppx_ox_destruct__772_)
        (fun { inner = #{ bar }; outer = #{ foo } as outer } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__773_ =
    (Ppx_ox_runtime.Ptr.of_idx__local [@inlined]) ppx_ox_destruct__772_ (.inner)
  in
  let ppx_ox_destruct__774_ =
    (Ppx_ox_runtime.Ptr.deepen__local [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__773_
      ~f:(stack_ fun [@inline] ppx_ox_idx__775_ -> (.idx_mut(ppx_ox_idx__775_).#bar))
    [@nontail]
  in
  let bar = ppx_ox_destruct__774_ in
  let ppx_ox_destruct__776_ =
    (Ppx_ox_runtime.Ptr.of_idx__local [@inlined]) ppx_ox_destruct__772_ (.outer)
  in
  let outer = ppx_ox_destruct__776_ in
  let ppx_ox_destruct__777_ =
    (Ppx_ox_runtime.Ptr.deepen__local [@inlined] [@zero_alloc assume])
      outer
      ~f:(stack_ fun [@inline] ppx_ox_idx__778_ -> (.idx_mut(ppx_ox_idx__778_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__777_ in
  #(bar, foo, outer)
;;

let h_box__local__read (x : fat_box @ local read)
  : #(int64_u Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ local read
  = exclave_
  let ppx_ox_destruct__781_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__788_ () =
      let ppx_ox_destruct_exhaustive_witness__789_
        (type a : any)
        (_ : unit -> a @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__789_
        (fun () -> ppx_ox_destruct__781_)
        (fun { inner = #{ bar }; outer = #{ foo } as outer } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__782_ =
    (Ppx_ox_runtime.Ptr.of_idx__local__read [@inlined]) ppx_ox_destruct__781_ (.inner)
  in
  let ppx_ox_destruct__783_ =
    (Ppx_ox_runtime.Ptr.deepen__local__read [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__782_
      ~f:(stack_ fun [@inline] ppx_ox_idx__784_ -> (.idx_mut(ppx_ox_idx__784_).#bar))
    [@nontail]
  in
  let bar = ppx_ox_destruct__783_ in
  let ppx_ox_destruct__785_ =
    (Ppx_ox_runtime.Ptr.of_idx__local__read [@inlined]) ppx_ox_destruct__781_ (.outer)
  in
  let outer = ppx_ox_destruct__785_ in
  let ppx_ox_destruct__786_ =
    (Ppx_ox_runtime.Ptr.deepen__local__read [@inlined] [@zero_alloc assume])
      outer
      ~f:(stack_ fun [@inline] ppx_ox_idx__787_ -> (.idx_mut(ppx_ox_idx__787_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__786_ in
  #(bar, foo, outer)
;;

let h_box__local__write (x : fat_box @ local write)
  : #(int64_u Ox.ptr * inner# Ox.ptr * outer# Ox.ptr) @ local write
  = exclave_
  let ppx_ox_destruct__790_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__797_ () =
      let ppx_ox_destruct_exhaustive_witness__798_
        (type a : any)
        (_ : unit -> a @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__798_
        (fun () -> ppx_ox_destruct__790_)
        (fun { inner = #{ bar }; outer = #{ foo } as outer } -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__791_ =
    (Ppx_ox_runtime.Ptr.of_idx__local__write [@inlined]) ppx_ox_destruct__790_ (.inner)
  in
  let ppx_ox_destruct__792_ =
    (Ppx_ox_runtime.Ptr.deepen__local__write [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__791_
      ~f:(stack_ fun [@inline] ppx_ox_idx__793_ -> (.idx_mut(ppx_ox_idx__793_).#bar))
    [@nontail]
  in
  let bar = ppx_ox_destruct__792_ in
  let ppx_ox_destruct__794_ =
    (Ppx_ox_runtime.Ptr.of_idx__local__write [@inlined]) ppx_ox_destruct__790_ (.outer)
  in
  let outer = ppx_ox_destruct__794_ in
  let ppx_ox_destruct__795_ =
    (Ppx_ox_runtime.Ptr.deepen__local__write [@inlined] [@zero_alloc assume])
      outer
      ~f:(stack_ fun [@inline] ppx_ox_idx__796_ -> (.idx_mut(ppx_ox_idx__796_).#foo))
    [@nontail]
  in
  let foo = ppx_ox_destruct__795_ in
  #(bar, foo, outer)
;;

[@@@end]

[@@@expand_inline
  let h_box_imm (x : outer_imm) : #(int64_u Ox.ptr_imm * inner_imm# Ox.addr_imm) =
    let%ptr.imm { baz = #{ quux } } = x in
    let%addr.imm { baz } = x in
    #(quux, baz)
  ;;]

let h_box_imm (x : outer_imm) : #(int64_u Ox.ptr_imm * inner_imm# Ox.addr_imm) =
  let ppx_ox_destruct__853_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__857_ () =
      let ppx_ox_destruct_exhaustive_witness__858_
        (type a : any)
        (_ : unit -> a @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__858_
        (fun () -> ppx_ox_destruct__853_)
        (fun { baz = #{ quux } } -> ()) [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__854_ =
    (Ppx_ox_runtime.Ptr.Imm.of_idx [@inlined]) ppx_ox_destruct__853_ (.baz)
  in
  let ppx_ox_destruct__855_ =
    (Ppx_ox_runtime.Ptr.Imm.deepen [@inlined] [@zero_alloc assume])
      ppx_ox_destruct__854_
      ~f:(stack_ fun [@inline] ppx_ox_idx__856_ -> (.idx_imm(ppx_ox_idx__856_).#quux))
    [@nontail]
  in
  let quux = ppx_ox_destruct__855_ in
  let ppx_ox_destruct__859_ = x in
  let () =
    let _ppx_ox_destruct_exhaustive_check__861_ () =
      let ppx_ox_destruct_exhaustive_witness__862_
        (type a : any)
        (_ : unit -> a @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__862_
        (fun () -> ppx_ox_destruct__859_)
        (fun { baz } -> ()) [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  let ppx_ox_destruct__860_ =
    (Ppx_ox_runtime.Addr.Imm.of_idx [@inlined]) ppx_ox_destruct__859_ (.baz)
  in
  let baz = ppx_ox_destruct__860_ in
  #(quux, baz)
;;

[@@@end]

type 'a param = { mutable foo : 'a } [@@deriving box]
type 'a param_imm = { baz : 'a } [@@deriving box]

[@@@expand_inline
  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read, write)]

  let i (x : inner param) (y : inner_imm param_imm) =
    let _ : inner param# Ox.ptr = [%ptr (x : inner param)] in
    let _ : inner_imm param_imm# Ox.ptr_imm = [%ptr.imm (y : inner_imm param_imm)] in
    let _ : inner param# Ox.addr = [%addr.unsafe (x : inner param)] [@mode l v] in
    let _ : inner_imm param_imm# Ox.addr_imm =
      [%addr.imm.unsafe (y : inner_imm param_imm)]
    in
    ()
  ;;]]

let i (x : inner param) (y : inner_imm param_imm) =
  let _ : inner param# Ox.ptr =
    (Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_param ()) x
  in
  let _ : inner_imm param_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_param_imm ()) y
  in
  let _ : inner param# Ox.addr =
    Ppx_ox_runtime.Addr.unsafe_of_ptr
      ((Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_param ()) x)
  in
  let _ : inner_imm param_imm# Ox.addr_imm =
    Ppx_ox_runtime.Addr.Imm.unsafe_of_ptr
      ((Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_param_imm ()) y)
  in
  ()
;;

let i__read (x : inner param) (y : inner_imm param_imm) =
  let _ : inner param# Ox.ptr =
    (Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_param ()) x
  in
  let _ : inner_imm param_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_param_imm ()) y
  in
  let _ : inner param# Ox.addr =
    Ppx_ox_runtime.Addr.unsafe_of_ptr__read
      ((Ppx_ox_runtime.Ptr.of_box__read [@inlined]) (boxed_param ()) x)
  in
  let _ : inner_imm param_imm# Ox.addr_imm =
    Ppx_ox_runtime.Addr.Imm.unsafe_of_ptr
      ((Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_param_imm ()) y)
  in
  ()
;;

let i__write (x : inner param) (y : inner_imm param_imm) =
  let _ : inner param# Ox.ptr =
    (Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_param ()) x
  in
  let _ : inner_imm param_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_param_imm ()) y
  in
  let _ : inner param# Ox.addr =
    Ppx_ox_runtime.Addr.unsafe_of_ptr__write
      ((Ppx_ox_runtime.Ptr.of_box__write [@inlined]) (boxed_param ()) x)
  in
  let _ : inner_imm param_imm# Ox.addr_imm =
    Ppx_ox_runtime.Addr.Imm.unsafe_of_ptr
      ((Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_param_imm ()) y)
  in
  ()
;;

let i__local (x : inner param) (y : inner_imm param_imm) =
  let _ : inner param# Ox.ptr =
    (Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_param ()) x
  in
  let _ : inner_imm param_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_param_imm ()) y
  in
  let _ : inner param# Ox.addr =
    Ppx_ox_runtime.Addr.unsafe_of_ptr
      ((Ppx_ox_runtime.Ptr.of_box__local [@inlined]) (boxed_param ()) x)
  in
  let _ : inner_imm param_imm# Ox.addr_imm =
    Ppx_ox_runtime.Addr.Imm.unsafe_of_ptr
      ((Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_param_imm ()) y)
  in
  ()
;;

let i__local__read (x : inner param) (y : inner_imm param_imm) =
  let _ : inner param# Ox.ptr =
    (Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_param ()) x
  in
  let _ : inner_imm param_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_param_imm ()) y
  in
  let _ : inner param# Ox.addr =
    Ppx_ox_runtime.Addr.unsafe_of_ptr__read
      ((Ppx_ox_runtime.Ptr.of_box__local__read [@inlined]) (boxed_param ()) x)
  in
  let _ : inner_imm param_imm# Ox.addr_imm =
    Ppx_ox_runtime.Addr.Imm.unsafe_of_ptr
      ((Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_param_imm ()) y)
  in
  ()
;;

let i__local__write (x : inner param) (y : inner_imm param_imm) =
  let _ : inner param# Ox.ptr =
    (Ppx_ox_runtime.Ptr.of_box [@inlined]) (boxed_param ()) x
  in
  let _ : inner_imm param_imm# Ox.ptr_imm =
    (Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_param_imm ()) y
  in
  let _ : inner param# Ox.addr =
    Ppx_ox_runtime.Addr.unsafe_of_ptr__write
      ((Ppx_ox_runtime.Ptr.of_box__local__write [@inlined]) (boxed_param ()) x)
  in
  let _ : inner_imm param_imm# Ox.addr_imm =
    Ppx_ox_runtime.Addr.Imm.unsafe_of_ptr
      ((Ppx_ox_runtime.Ptr.Imm.of_box [@inlined]) (boxed_param_imm ()) y)
  in
  ()
;;

[@@@end]

(* Reads. The [get] runtime functions are templated only over visibility (locality is
   handled by [[@local_opt]]), so only the visibility mode should show up in the
   expansion. *)

[@@@expand_inline
  [%%template
  [@@@mode.default l = (global, local), v = (read_write, read)]

  let j
    (x : int64_u Ox.ptr)
    (y : outer# Ox.ptr)
    (z : int64_u Ox.addr)
    (p : int64_u Ox.ptr_imm)
    (arr : int64_u array)
    (ip : int64_u Ox.ptr)
    (ia : int64_u Ox.addr)
    =
    let _ : int64_u = [%ptr.unsafe !x] [@mode l v] in
    let _ : int64_u = [%addr !z] [@mode l v] in
    let _ : int64_u = [%ptr.imm.unsafe !p] [@mode l v] in
    let _ : int64_u = [%ptr.unsafe !(y.#foo.#bar)] [@mode l v] in
    let _ : int64_u = [%ptr.unsafe !(arr.(!ip))] [@mode l v] in
    let _ : int64_u = [%addr !(arr.(!ia))] [@mode l v] in
    ()
  ;;]]

let j
  (x : int64_u Ox.ptr)
  (y : outer# Ox.ptr)
  (z : int64_u Ox.addr)
  (p : int64_u Ox.ptr_imm)
  (arr : int64_u array)
  (ip : int64_u Ox.ptr)
  (ia : int64_u Ox.addr)
  =
  let _ : int64_u = Ppx_ox_runtime.Ptr.unsafe_get x in
  let _ : int64_u = Ppx_ox_runtime.Addr.get z in
  let _ : int64_u = Ppx_ox_runtime.Ptr.Imm.unsafe_get p in
  let _ : int64_u =
    Ppx_ox_runtime.Ptr.unsafe_get
      ((Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
         y
         ~f:(stack_ fun [@inline] ppx_ox_idx__873_ ->
           (.idx_mut(ppx_ox_idx__873_).#foo.#bar))
      [@nontail])
  in
  let _ : int64_u =
    Ppx_ox_runtime.Ptr.unsafe_get
      (let ppx_ox_i__874_ = Ppx_ox_runtime.Ptr.unsafe_get ip in
       let ppx_ox_array__875_ = arr in
       (Ppx_ox_runtime.Ptr.of_idx [@inlined])
         ppx_ox_array__875_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__874_))
  in
  let _ : int64_u =
    Ppx_ox_runtime.Addr.get
      (let ppx_ox_i__876_ = Ppx_ox_runtime.Addr.get ia in
       let ppx_ox_array__877_ = arr in
       Ppx_ox_runtime.check_bounds
         ~i:ppx_ox_i__876_
         ~len:(Ppx_ox_runtime.array_length ppx_ox_array__877_);
       (Ppx_ox_runtime.Addr.of_idx [@inlined])
         ppx_ox_array__877_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__876_))
  in
  ()
;;

let j__read
  (x : int64_u Ox.ptr)
  (y : outer# Ox.ptr)
  (z : int64_u Ox.addr)
  (p : int64_u Ox.ptr_imm)
  (arr : int64_u array)
  (ip : int64_u Ox.ptr)
  (ia : int64_u Ox.addr)
  =
  let _ : int64_u = Ppx_ox_runtime.Ptr.unsafe_get__read x in
  let _ : int64_u = Ppx_ox_runtime.Addr.get__read z in
  let _ : int64_u = Ppx_ox_runtime.Ptr.Imm.unsafe_get__read p in
  let _ : int64_u =
    Ppx_ox_runtime.Ptr.unsafe_get__read
      ((Ppx_ox_runtime.Ptr.deepen__read [@inlined] [@zero_alloc assume])
         y
         ~f:(stack_ fun [@inline] ppx_ox_idx__878_ ->
           (.idx_mut(ppx_ox_idx__878_).#foo.#bar))
      [@nontail])
  in
  let _ : int64_u =
    Ppx_ox_runtime.Ptr.unsafe_get__read
      (let ppx_ox_i__879_ = Ppx_ox_runtime.Ptr.unsafe_get__read ip in
       let ppx_ox_array__880_ = arr in
       (Ppx_ox_runtime.Ptr.of_idx__read [@inlined])
         ppx_ox_array__880_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__879_))
  in
  let _ : int64_u =
    Ppx_ox_runtime.Addr.get__read
      (let ppx_ox_i__881_ = Ppx_ox_runtime.Addr.get__read ia in
       let ppx_ox_array__882_ = arr in
       Ppx_ox_runtime.check_bounds
         ~i:ppx_ox_i__881_
         ~len:(Ppx_ox_runtime.array_length ppx_ox_array__882_);
       (Ppx_ox_runtime.Addr.of_idx__read [@inlined])
         ppx_ox_array__882_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__881_))
  in
  ()
;;

let j__local
  (x : int64_u Ox.ptr)
  (y : outer# Ox.ptr)
  (z : int64_u Ox.addr)
  (p : int64_u Ox.ptr_imm)
  (arr : int64_u array)
  (ip : int64_u Ox.ptr)
  (ia : int64_u Ox.addr)
  =
  let _ : int64_u = Ppx_ox_runtime.Ptr.unsafe_get x in
  let _ : int64_u = Ppx_ox_runtime.Addr.get z in
  let _ : int64_u = Ppx_ox_runtime.Ptr.Imm.unsafe_get p in
  let _ : int64_u =
    Ppx_ox_runtime.Ptr.unsafe_get
      ((Ppx_ox_runtime.Ptr.deepen__local [@inlined] [@zero_alloc assume])
         y
         ~f:(stack_ fun [@inline] ppx_ox_idx__883_ ->
           (.idx_mut(ppx_ox_idx__883_).#foo.#bar))
      [@nontail])
  in
  let _ : int64_u =
    Ppx_ox_runtime.Ptr.unsafe_get
      (let ppx_ox_i__884_ = Ppx_ox_runtime.Ptr.unsafe_get ip in
       let ppx_ox_array__885_ = arr in
       (Ppx_ox_runtime.Ptr.of_idx__local [@inlined])
         ppx_ox_array__885_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__884_))
  in
  let _ : int64_u =
    Ppx_ox_runtime.Addr.get
      (let ppx_ox_i__886_ = Ppx_ox_runtime.Addr.get ia in
       let ppx_ox_array__887_ = arr in
       Ppx_ox_runtime.check_bounds
         ~i:ppx_ox_i__886_
         ~len:(Ppx_ox_runtime.array_length ppx_ox_array__887_);
       (Ppx_ox_runtime.Addr.of_idx__local [@inlined])
         ppx_ox_array__887_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__886_))
  in
  ()
;;

let j__local__read
  (x : int64_u Ox.ptr)
  (y : outer# Ox.ptr)
  (z : int64_u Ox.addr)
  (p : int64_u Ox.ptr_imm)
  (arr : int64_u array)
  (ip : int64_u Ox.ptr)
  (ia : int64_u Ox.addr)
  =
  let _ : int64_u = Ppx_ox_runtime.Ptr.unsafe_get__read x in
  let _ : int64_u = Ppx_ox_runtime.Addr.get__read z in
  let _ : int64_u = Ppx_ox_runtime.Ptr.Imm.unsafe_get__read p in
  let _ : int64_u =
    Ppx_ox_runtime.Ptr.unsafe_get__read
      ((Ppx_ox_runtime.Ptr.deepen__local__read [@inlined] [@zero_alloc assume])
         y
         ~f:(stack_ fun [@inline] ppx_ox_idx__888_ ->
           (.idx_mut(ppx_ox_idx__888_).#foo.#bar))
      [@nontail])
  in
  let _ : int64_u =
    Ppx_ox_runtime.Ptr.unsafe_get__read
      (let ppx_ox_i__889_ = Ppx_ox_runtime.Ptr.unsafe_get__read ip in
       let ppx_ox_array__890_ = arr in
       (Ppx_ox_runtime.Ptr.of_idx__local__read [@inlined])
         ppx_ox_array__890_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__889_))
  in
  let _ : int64_u =
    Ppx_ox_runtime.Addr.get__read
      (let ppx_ox_i__891_ = Ppx_ox_runtime.Addr.get__read ia in
       let ppx_ox_array__892_ = arr in
       Ppx_ox_runtime.check_bounds
         ~i:ppx_ox_i__891_
         ~len:(Ppx_ox_runtime.array_length ppx_ox_array__892_);
       (Ppx_ox_runtime.Addr.of_idx__local__read [@inlined])
         ppx_ox_array__892_
         (Ppx_ox_runtime.Idx.unsafe_of_array_index ppx_ox_i__891_))
  in
  ()
;;

[@@@end]

(* Assignments. The [set] runtime functions are not templated (they take pointers
   [@ local write]), so no modes should show up on [set] in the expansion, but the nested
   [deepen]/[of_idx] calls are still mangled. The rhs is not transformed by the ppx: [!]
   and [.field] there are ordinary OCaml syntax, and reading through a pointer in the rhs
   requires an explicit nested extension point (with its own mode attributes). *)

[@@@expand_inline
  [%%template
  [@@@mode.default l = (global, local), v = (read_write, write)]

  let k (w : outer) (x : int64_u Ox.ptr) (y : outer# Ox.ptr) =
    [%ptr.unsafe x := #1L] [@mode l v];
    [%ptr.unsafe y.#foo.#bar := #2L] [@mode l v];
    [%addr w.foo.#bar := #3L] [@mode l v];
    [%ptr.unsafe y.#foo.#bar := !x] [@mode l]
  ;;]]

let k (w : outer) (x : int64_u Ox.ptr) (y : outer# Ox.ptr) =
  Ppx_ox_runtime.Ptr.unsafe_set x #1L;
  Ppx_ox_runtime.Ptr.unsafe_set
    ((Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
       y
       ~f:(stack_ fun [@inline] ppx_ox_idx__913_ ->
         (.idx_mut(ppx_ox_idx__913_).#foo.#bar))
    [@nontail])
    #2L;
  Ppx_ox_runtime.Addr.set ((Ppx_ox_runtime.Addr.of_idx [@inlined]) w (.foo.#bar)) #3L;
  Ppx_ox_runtime.Ptr.unsafe_set
    ((Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
       y
       ~f:(stack_ fun [@inline] ppx_ox_idx__914_ ->
         (.idx_mut(ppx_ox_idx__914_).#foo.#bar))
    [@nontail])
    (Ppx_ox_runtime.Ptr.unsafe_get x)
;;

let k__write (w : outer) (x : int64_u Ox.ptr) (y : outer# Ox.ptr) =
  Ppx_ox_runtime.Ptr.unsafe_set x #1L;
  Ppx_ox_runtime.Ptr.unsafe_set
    ((Ppx_ox_runtime.Ptr.deepen__write [@inlined] [@zero_alloc assume])
       y
       ~f:(stack_ fun [@inline] ppx_ox_idx__915_ ->
         (.idx_mut(ppx_ox_idx__915_).#foo.#bar))
    [@nontail])
    #2L;
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.of_idx__write [@inlined]) w (.foo.#bar))
    #3L;
  Ppx_ox_runtime.Ptr.unsafe_set
    ((Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
       y
       ~f:(stack_ fun [@inline] ppx_ox_idx__916_ ->
         (.idx_mut(ppx_ox_idx__916_).#foo.#bar))
    [@nontail])
    (Ppx_ox_runtime.Ptr.unsafe_get x)
;;

let k__local (w : outer) (x : int64_u Ox.ptr) (y : outer# Ox.ptr) =
  Ppx_ox_runtime.Ptr.unsafe_set x #1L;
  Ppx_ox_runtime.Ptr.unsafe_set
    ((Ppx_ox_runtime.Ptr.deepen__local [@inlined] [@zero_alloc assume])
       y
       ~f:(stack_ fun [@inline] ppx_ox_idx__917_ ->
         (.idx_mut(ppx_ox_idx__917_).#foo.#bar))
    [@nontail])
    #2L;
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.of_idx__local [@inlined]) w (.foo.#bar))
    #3L;
  Ppx_ox_runtime.Ptr.unsafe_set
    ((Ppx_ox_runtime.Ptr.deepen__local [@inlined] [@zero_alloc assume])
       y
       ~f:(stack_ fun [@inline] ppx_ox_idx__918_ ->
         (.idx_mut(ppx_ox_idx__918_).#foo.#bar))
    [@nontail])
    (Ppx_ox_runtime.Ptr.unsafe_get x)
;;

let k__local__write (w : outer) (x : int64_u Ox.ptr) (y : outer# Ox.ptr) =
  Ppx_ox_runtime.Ptr.unsafe_set x #1L;
  Ppx_ox_runtime.Ptr.unsafe_set
    ((Ppx_ox_runtime.Ptr.deepen__local__write [@inlined] [@zero_alloc assume])
       y
       ~f:(stack_ fun [@inline] ppx_ox_idx__919_ ->
         (.idx_mut(ppx_ox_idx__919_).#foo.#bar))
    [@nontail])
    #2L;
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.of_idx__local__write [@inlined]) w (.foo.#bar))
    #3L;
  Ppx_ox_runtime.Ptr.unsafe_set
    ((Ppx_ox_runtime.Ptr.deepen__local [@inlined] [@zero_alloc assume])
       y
       ~f:(stack_ fun [@inline] ppx_ox_idx__920_ ->
         (.idx_mut(ppx_ox_idx__920_).#foo.#bar))
    [@nontail])
    (Ppx_ox_runtime.Ptr.unsafe_get x)
;;

[@@@end]

(* Sequences. A payload that is a sequence of expressions transforms each expression in
   turn. *)

[@@@expand_inline
  let l (x : int64_u Ox.ptr) (y : outer# Ox.ptr) =
    [%ptr.unsafe
      x := #1L;
      y.#foo.#bar := !x]
  ;;]

let l (x : int64_u Ox.ptr) (y : outer# Ox.ptr) =
  Ppx_ox_runtime.Ptr.unsafe_set x #1L;
  Ppx_ox_runtime.Ptr.unsafe_set
    ((Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
       y
       ~f:(stack_ fun [@inline] ppx_ox_idx__929_ ->
         (.idx_mut(ppx_ox_idx__929_).#foo.#bar))
    [@nontail])
    (Ppx_ox_runtime.Ptr.unsafe_get x)
;;

[@@@end]

type assignment_fields =
  { mutable x : int64_u
  ; mutable y : int64_u
  }

type assignment_nested =
  { mutable fields : assignment_fields#
  ; mutable other : int64_u
  }

(* [[@exclusive]] write. Each RHS stays next to its write; nested records preserve source
   field order. *)

[@@@expand_inline
  [%%template
  [@@@mode.default l = (global, local)]

  let exclusive_assignment
    (a : assignment_fields# Ox.addr @ l)
    (b : assignment_fields @ l)
    =
    [%addr a := #{ x = !(b.x); y = !(b.y) } [@exclusive]] [@mode l]
  ;;

  let exclusive_projection_after_read
    (a : assignment_fields# Ox.addr @ l)
    (b : assignment_fields Ox.addr @ l)
    =
    [%addr a := #{ x = !b.x; y = !b.y } [@exclusive]] [@mode l]
  ;;

  let exclusive_nested_assignment
    (a : assignment_nested# Ox.addr @ l)
    (b : assignment_nested# Ox.addr @ l)
    =
    [%addr
      a
      := #{ fields = #{ y = !(b.#fields.#y); x = !(b.#fields.#x) }; other = !(b.#other) }
         [@exclusive]]
    [@mode l]
  ;;

  let exclusive_partial_assignment (a : assignment_nested# Ox.addr @ l) x =
    [%addr a := #{ _ with fields = #{ _ with x } } [@exclusive]] [@mode l]
  ;;

  let ordinary_record_assignment (a : assignment_fields# Ox.addr @ l) x =
    [%addr a := #{ x = x (); y = #2L }] [@mode l]
  ;;]]

let exclusive_assignment
  (a : assignment_fields# Ox.addr @ global)
  (b : assignment_fields @ global)
  =
  let ppx_ox_assign__931_ = a in
  let () =
    let _ppx_ox_destruct_exhaustive_check__934_ () =
      let ppx_ox_destruct_exhaustive_witness__935_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Addr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__935_
        (fun () -> ppx_ox_assign__931_)
        (fun (#{ x = _; y = _ } [@ocaml.warning "+9"] [@ocaml.warnerror "+9"]) -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__931_
       ~f:(stack_ fun [@inline] ppx_ox_idx__932_ -> (.idx_mut(ppx_ox_idx__932_).#x))
    [@nontail])
    (Ppx_ox_runtime.Addr.get ((Ppx_ox_runtime.Addr.of_idx [@inlined]) b (.x)));
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__931_
       ~f:(stack_ fun [@inline] ppx_ox_idx__933_ -> (.idx_mut(ppx_ox_idx__933_).#y))
    [@nontail])
    (Ppx_ox_runtime.Addr.get ((Ppx_ox_runtime.Addr.of_idx [@inlined]) b (.y)))
;;

let exclusive_projection_after_read
  (a : assignment_fields# Ox.addr @ global)
  (b : assignment_fields Ox.addr @ global)
  =
  let ppx_ox_assign__936_ = a in
  let () =
    let _ppx_ox_destruct_exhaustive_check__939_ () =
      let ppx_ox_destruct_exhaustive_witness__940_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Addr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__940_
        (fun () -> ppx_ox_assign__936_)
        (fun (#{ x = _; y = _ } [@ocaml.warning "+9"] [@ocaml.warnerror "+9"]) -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__936_
       ~f:(stack_ fun [@inline] ppx_ox_idx__937_ -> (.idx_mut(ppx_ox_idx__937_).#x))
    [@nontail])
    (Ppx_ox_runtime.Addr.get b).x;
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__936_
       ~f:(stack_ fun [@inline] ppx_ox_idx__938_ -> (.idx_mut(ppx_ox_idx__938_).#y))
    [@nontail])
    (Ppx_ox_runtime.Addr.get b).y
;;

let exclusive_nested_assignment
  (a : assignment_nested# Ox.addr @ global)
  (b : assignment_nested# Ox.addr @ global)
  =
  let ppx_ox_assign__944_ = a in
  let () =
    let _ppx_ox_destruct_exhaustive_check__948_ () =
      let ppx_ox_destruct_exhaustive_witness__949_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Addr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__949_
        (fun () -> ppx_ox_assign__944_)
        (fun (#{ fields = #{ y = _; x = _ }; other = _ }
               [@ocaml.warning "+9"] [@ocaml.warnerror "+9"]) -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__944_
       ~f:(stack_ fun [@inline] ppx_ox_idx__945_ ->
         (.idx_mut(ppx_ox_idx__945_).#fields.#y))
    [@nontail])
    (Ppx_ox_runtime.Addr.get
       ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
          b
          ~f:(stack_ fun [@inline] ppx_ox_idx__941_ ->
            (.idx_mut(ppx_ox_idx__941_).#fields.#y))
       [@nontail]));
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__944_
       ~f:(stack_ fun [@inline] ppx_ox_idx__946_ ->
         (.idx_mut(ppx_ox_idx__946_).#fields.#x))
    [@nontail])
    (Ppx_ox_runtime.Addr.get
       ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
          b
          ~f:(stack_ fun [@inline] ppx_ox_idx__942_ ->
            (.idx_mut(ppx_ox_idx__942_).#fields.#x))
       [@nontail]));
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__944_
       ~f:(stack_ fun [@inline] ppx_ox_idx__947_ -> (.idx_mut(ppx_ox_idx__947_).#other))
    [@nontail])
    (Ppx_ox_runtime.Addr.get
       ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
          b
          ~f:(stack_ fun [@inline] ppx_ox_idx__943_ ->
            (.idx_mut(ppx_ox_idx__943_).#other))
       [@nontail]))
;;

let exclusive_partial_assignment (a : assignment_nested# Ox.addr @ global) x =
  let ppx_ox_assign__950_ = a in
  let () =
    let _ppx_ox_destruct_exhaustive_check__952_ () =
      let ppx_ox_destruct_exhaustive_witness__953_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Addr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__953_
        (fun () -> ppx_ox_assign__950_)
        (fun (#{ fields = #{ x = _; _ }; _ }
               [@ocaml.warning "+9"] [@ocaml.warnerror "+9"]) -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__950_
       ~f:(stack_ fun [@inline] ppx_ox_idx__951_ ->
         (.idx_mut(ppx_ox_idx__951_).#fields.#x))
    [@nontail])
    x
;;

let ordinary_record_assignment (a : assignment_fields# Ox.addr @ global) x =
  Ppx_ox_runtime.Addr.set a #{ x = x (); y = #2L }
;;

let exclusive_assignment__local
  (a : assignment_fields# Ox.addr @ local)
  (b : assignment_fields @ local)
  =
  let ppx_ox_assign__954_ = a in
  let () =
    let _ppx_ox_destruct_exhaustive_check__957_ () =
      let ppx_ox_destruct_exhaustive_witness__958_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Addr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__958_
        (fun () -> ppx_ox_assign__954_)
        (fun (#{ x = _; y = _ } [@ocaml.warning "+9"] [@ocaml.warnerror "+9"]) -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
       ppx_ox_assign__954_
       ~f:(stack_ fun [@inline] ppx_ox_idx__955_ -> (.idx_mut(ppx_ox_idx__955_).#x))
    [@nontail])
    (Ppx_ox_runtime.Addr.get ((Ppx_ox_runtime.Addr.of_idx__local [@inlined]) b (.x)));
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
       ppx_ox_assign__954_
       ~f:(stack_ fun [@inline] ppx_ox_idx__956_ -> (.idx_mut(ppx_ox_idx__956_).#y))
    [@nontail])
    (Ppx_ox_runtime.Addr.get ((Ppx_ox_runtime.Addr.of_idx__local [@inlined]) b (.y)))
;;

let exclusive_projection_after_read__local
  (a : assignment_fields# Ox.addr @ local)
  (b : assignment_fields Ox.addr @ local)
  =
  let ppx_ox_assign__959_ = a in
  let () =
    let _ppx_ox_destruct_exhaustive_check__962_ () =
      let ppx_ox_destruct_exhaustive_witness__963_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Addr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__963_
        (fun () -> ppx_ox_assign__959_)
        (fun (#{ x = _; y = _ } [@ocaml.warning "+9"] [@ocaml.warnerror "+9"]) -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
       ppx_ox_assign__959_
       ~f:(stack_ fun [@inline] ppx_ox_idx__960_ -> (.idx_mut(ppx_ox_idx__960_).#x))
    [@nontail])
    (Ppx_ox_runtime.Addr.get b).x;
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
       ppx_ox_assign__959_
       ~f:(stack_ fun [@inline] ppx_ox_idx__961_ -> (.idx_mut(ppx_ox_idx__961_).#y))
    [@nontail])
    (Ppx_ox_runtime.Addr.get b).y
;;

let exclusive_nested_assignment__local
  (a : assignment_nested# Ox.addr @ local)
  (b : assignment_nested# Ox.addr @ local)
  =
  let ppx_ox_assign__967_ = a in
  let () =
    let _ppx_ox_destruct_exhaustive_check__971_ () =
      let ppx_ox_destruct_exhaustive_witness__972_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Addr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__972_
        (fun () -> ppx_ox_assign__967_)
        (fun (#{ fields = #{ y = _; x = _ }; other = _ }
               [@ocaml.warning "+9"] [@ocaml.warnerror "+9"]) -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
       ppx_ox_assign__967_
       ~f:(stack_ fun [@inline] ppx_ox_idx__968_ ->
         (.idx_mut(ppx_ox_idx__968_).#fields.#y))
    [@nontail])
    (Ppx_ox_runtime.Addr.get
       ((Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
          b
          ~f:(stack_ fun [@inline] ppx_ox_idx__964_ ->
            (.idx_mut(ppx_ox_idx__964_).#fields.#y))
       [@nontail]));
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
       ppx_ox_assign__967_
       ~f:(stack_ fun [@inline] ppx_ox_idx__969_ ->
         (.idx_mut(ppx_ox_idx__969_).#fields.#x))
    [@nontail])
    (Ppx_ox_runtime.Addr.get
       ((Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
          b
          ~f:(stack_ fun [@inline] ppx_ox_idx__965_ ->
            (.idx_mut(ppx_ox_idx__965_).#fields.#x))
       [@nontail]));
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
       ppx_ox_assign__967_
       ~f:(stack_ fun [@inline] ppx_ox_idx__970_ -> (.idx_mut(ppx_ox_idx__970_).#other))
    [@nontail])
    (Ppx_ox_runtime.Addr.get
       ((Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
          b
          ~f:(stack_ fun [@inline] ppx_ox_idx__966_ ->
            (.idx_mut(ppx_ox_idx__966_).#other))
       [@nontail]))
;;

let exclusive_partial_assignment__local (a : assignment_nested# Ox.addr @ local) x =
  let ppx_ox_assign__973_ = a in
  let () =
    let _ppx_ox_destruct_exhaustive_check__975_ () =
      let ppx_ox_destruct_exhaustive_witness__976_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Addr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__976_
        (fun () -> ppx_ox_assign__973_)
        (fun (#{ fields = #{ x = _; _ }; _ }
               [@ocaml.warning "+9"] [@ocaml.warnerror "+9"]) -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen__local [@inlined] [@zero_alloc assume])
       ppx_ox_assign__973_
       ~f:(stack_ fun [@inline] ppx_ox_idx__974_ ->
         (.idx_mut(ppx_ox_idx__974_).#fields.#x))
    [@nontail])
    x
;;

let ordinary_record_assignment__local (a : assignment_fields# Ox.addr @ local) x =
  Ppx_ox_runtime.Addr.set a #{ x = x (); y = #2L }
;;

[@@@end]

[@@@expand_inline
  [%%template
    let exclusive_mixed_reads (a : assignment_fields# Ox.ptr) (b : inner_imm) =
      [%ptr.unsafe
        a
        := #{ x = [%addr.imm !(b.quux)]; y = [%addr.imm !(b.quux)] [@mode read] }
           [@exclusive]]
    ;;]]

let exclusive_mixed_reads (a : assignment_fields# Ox.ptr) (b : inner_imm) =
  let ppx_ox_assign__1023_ = a in
  let () =
    let _ppx_ox_destruct_exhaustive_check__1026_ () =
      let ppx_ox_destruct_exhaustive_witness__1027_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Ptr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__1027_
        (fun () -> ppx_ox_assign__1023_)
        (fun (#{ x = _; y = _ } [@ocaml.warning "+9"] [@ocaml.warnerror "+9"]) -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  Ppx_ox_runtime.Ptr.unsafe_set
    ((Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__1023_
       ~f:(stack_ fun [@inline] ppx_ox_idx__1024_ -> (.idx_mut(ppx_ox_idx__1024_).#x))
    [@nontail])
    (Ppx_ox_runtime.Addr.Imm.get ((Ppx_ox_runtime.Addr.Imm.of_idx [@inlined]) b (.quux)));
  Ppx_ox_runtime.Ptr.unsafe_set
    ((Ppx_ox_runtime.Ptr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__1023_
       ~f:(stack_ fun [@inline] ppx_ox_idx__1025_ -> (.idx_mut(ppx_ox_idx__1025_).#y))
    [@nontail])
    (Ppx_ox_runtime.Addr.Imm.get__read
       ((Ppx_ox_runtime.Addr.Imm.of_idx__read [@inlined]) b (.quux)))
;;

[@@@end]

[@@@expand_inline
  let exclusive_literals_and_array_reads
    (a : assignment_fields# Ox.addr)
    (values : assignment_fields array)
    =
    [%addr a := #{ x = -#1L; y = values.(0).y } [@exclusive]]
  ;;]

let exclusive_literals_and_array_reads
  (a : assignment_fields# Ox.addr)
  (values : assignment_fields array)
  =
  let ppx_ox_assign__1033_ = a in
  let () =
    let _ppx_ox_destruct_exhaustive_check__1036_ () =
      let ppx_ox_destruct_exhaustive_witness__1037_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Addr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__1037_
        (fun () -> ppx_ox_assign__1033_)
        (fun (#{ x = _; y = _ } [@ocaml.warning "+9"] [@ocaml.warnerror "+9"]) -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__1033_
       ~f:(stack_ fun [@inline] ppx_ox_idx__1034_ -> (.idx_mut(ppx_ox_idx__1034_).#x))
    [@nontail])
    (-#1L);
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__1033_
       ~f:(stack_ fun [@inline] ppx_ox_idx__1035_ -> (.idx_mut(ppx_ox_idx__1035_).#y))
    [@nontail])
    values.(0).y
;;

[@@@end]

[@@@expand_inline
  let exclusive_skipped_unboxed_fields (a : assignment_nested# Ox.addr) y =
    [%addr a := #{ fields = #{ x = _; y }; other = _ } [@exclusive]]
  ;;]

let exclusive_skipped_unboxed_fields (a : assignment_nested# Ox.addr) y =
  let ppx_ox_assign__1043_ = a in
  let () =
    let _ppx_ox_destruct_exhaustive_check__1045_ () =
      let ppx_ox_destruct_exhaustive_witness__1046_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Addr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__1046_
        (fun () -> ppx_ox_assign__1043_)
        (fun (#{ fields = #{ x = _; y = _ }; other = _ }
               [@ocaml.warning "+9"] [@ocaml.warnerror "+9"]) -> ())
      [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__1043_
       ~f:(stack_ fun [@inline] ppx_ox_idx__1044_ ->
         (.idx_mut(ppx_ox_idx__1044_).#fields.#y))
    [@nontail])
    y
;;

[@@@end]

[@@@expand_inline
  let exclusive_arbitrary_rhs (a : assignment_nested# Ox.addr) f source choose =
    [%addr
      a
      := #{ fields = f ()
          ; other =
              (let value = !(source.#other) in
               match choose with
               | true -> value
               | false -> #0L)
          }
         [@exclusive]]
  ;;]

let exclusive_arbitrary_rhs (a : assignment_nested# Ox.addr) f source choose =
  let ppx_ox_assign__1052_ = a in
  let () =
    let _ppx_ox_destruct_exhaustive_check__1055_ () =
      let ppx_ox_destruct_exhaustive_witness__1056_
        (type a : any)
        (_ : unit -> a Ppx_ox_runtime.Addr.t @ immutable local)
        (_ : a -> unit)
        =
        ()
      in
      ppx_ox_destruct_exhaustive_witness__1056_
        (fun () -> ppx_ox_assign__1052_)
        (fun (#{ fields = _; other = _ } [@ocaml.warning "+9"] [@ocaml.warnerror "+9"]) ->
          ()) [@ocaml.warning "-26-27"] [@nontail]
    in
    ()
  in
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__1052_
       ~f:(stack_ fun [@inline] ppx_ox_idx__1053_ ->
         (.idx_mut(ppx_ox_idx__1053_).#fields))
    [@nontail])
    (f ());
  Ppx_ox_runtime.Addr.set
    ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
       ppx_ox_assign__1052_
       ~f:(stack_ fun [@inline] ppx_ox_idx__1054_ -> (.idx_mut(ppx_ox_idx__1054_).#other))
    [@nontail])
    (let value =
       Ppx_ox_runtime.Addr.get
         ((Ppx_ox_runtime.Addr.deepen [@inlined] [@zero_alloc assume])
            source
            ~f:(stack_ fun [@inline] ppx_ox_idx__1051_ ->
              (.idx_mut(ppx_ox_idx__1051_).#other))
         [@nontail])
     in
     match choose with
     | true -> value
     | false -> #0L)
;;

[@@@end]
