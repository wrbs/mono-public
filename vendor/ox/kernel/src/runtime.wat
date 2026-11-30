;; Wasm_of_ocaml runtime support for ox_kernel.

(module
   (import "env" "caml_equal"
      (func $caml_equal (param (ref eq)) (param (ref eq)) (result i32)))
   (import "env" "caml_failwith" (func $caml_failwith (param (ref eq))))

   (type $block (array (mut (ref eq))))
   (type $string (array (mut i8)))

   ;;; Block indices

   ;; ox_idx_equal : idx -> idx -> bool
   (func (export "ox_idx_equal")
      (param $a (ref eq)) (param $b (ref eq)) (result (ref eq))
      (ref.i31 (call $caml_equal (local.get $a) (local.get $b))))

   (data $ox_idx_last_component_error
      "ox_idx_last_component: expected an index with exactly one offset")

   ;; ox_idx_last_component : idx -> int
   ;; Extract the field offset or string index of a valid block index, or the
   ;; advance count of an invalid (tag-1) one. Comparisons of these values are
   ;; only meaningful for indices with exactly one offset, so we assert that
   ;; the index has exactly one.
   ;;
   ;; Once unboxed arrays are allowed inside other structures, the requirement
   ;; will instead be that there is a shared prefix between the two indices
   ;; being compared, which differ only in their final offset.
   (func (export "ox_idx_last_component")
      (param $idx (ref eq)) (result (ref eq))
      (local $b (ref $block))
      (local.set $b (ref.cast (ref $block) (local.get $idx)))
      (if (i32.ne (array.len (local.get $b)) (i32.const 2))
         (then
            (call $caml_failwith
               (array.new_data $string $ox_idx_last_component_error
                  (i32.const 0) (i32.const 64)))))
      (array.get $block (local.get $b) (i32.const 1)))

   ;; ox_null_offset : unit -> idx
   ;; The offset that corresponds to the null pointer has tag 1 and field 0: it
   ;; is an invalid index that has never been advanced.
   (func (export "ox_null_offset")
      (param (ref eq)) (result (ref eq))
      (array.new_fixed $block 2
         (ref.i31 (i32.const 1))
         (ref.i31 (i32.const 0))))

   ;; ox_idx_advance : idx -> by -> idx
   ;; Copy the block index and add [by] to the deepest offset.
   ;; If the index has no offsets, return a fresh tag-1 block [1; 1],
   ;; representing an invalid index.
   ;; Note that this handles every tag correctly: for valid (tag-0) block
   ;; indices, we advance the deepest field position; for invalid (tag-1)
   ;; indices, we bump the count of advances; and for string-like (tag-2,
   ;; tag-3, tag-4) indices, we advance the offset.
   (func (export "ox_idx_advance")
      (param $idx (ref eq)) (param $by (ref eq)) (result (ref eq))
      (local $idx_block (ref $block))
      (local $depth i32)
      (local $result (ref $block))
      (local $last i32)
      (local.set $idx_block (ref.cast (ref $block) (local.get $idx)))
      (local.set $depth
         (i32.sub (array.len (local.get $idx_block)) (i32.const 1)))
      ;; No offsets: produce an invalid index [1; 1].
      (if (i32.le_s (local.get $depth) (i32.const 0))
         (then
            (return
               (array.new $block (ref.i31 (i32.const 1)) (i32.const 2)))))
      ;; Copy the whole block first.
      (local.set $result
         (array.new $block (ref.i31 (i32.const 0))
            (array.len (local.get $idx_block))))
      (array.copy $block $block
         (local.get $result)
         (i32.const 0)
         (local.get $idx_block)
         (i32.const 0)
         (array.len (local.get $idx_block)))
      ;; Advance the deepest offset entry.
      (local.set $last
         ;; Offset entries are written by this file as [ref.i31]s.
         ;; lint-ignore-start manual-portability-handling-unsafe
         (i31.get_s
            (ref.cast (ref i31)
               (array.get $block (local.get $idx_block) (local.get $depth)))))
         ;; lint-ignore-end manual-portability-handling-unsafe
      ;; [$by] is a block-field offset, so it always fits in an [i31].
      ;; lint-ignore-start manual-portability-handling-unsafe
      (array.set $block
         (local.get $result)
         (local.get $depth)
         (ref.i31
            (i32.add
               (local.get $last)
               (i31.get_s (ref.cast (ref i31) (local.get $by))))))
      ;; lint-ignore-end manual-portability-handling-unsafe
      (local.get $result))

   ;; ox_string_idx : unit -> idx
   ;; A tag-2 block [2; 0]: an index pointing at byte 0 of the string that is
   ;; the base value of the enclosing pointer.
   (func (export "ox_string_idx")
      (param (ref eq)) (result (ref eq))
      (array.new_fixed $block 2
         (ref.i31 (i32.const 2))
         (ref.i31 (i32.const 0))))

   ;; ox_bytes_idx : unit -> idx
   ;; A tag-3 block [3; 0]: an index pointing at byte 0 of the bytes that is
   ;; the base value of the enclosing pointer.
   (func (export "ox_bytes_idx")
      (param (ref eq)) (result (ref eq))
      (array.new_fixed $block 2
         (ref.i31 (i32.const 3))
         (ref.i31 (i32.const 0))))

   ;; ox_bigarray1_idx : unit -> idx
   ;; A tag-4 block [4; 0]: an index pointing at element 0 of the
   ;; one-dimensional bigarray that is the base value of the enclosing
   ;; pointer.
   (func (export "ox_bigarray1_idx")
      (param (ref eq)) (result (ref eq))
      (array.new_fixed $block 2
         (ref.i31 (i32.const 4))
         (ref.i31 (i32.const 0))))

   ;; ox_get_initial_idx : block -> idx
   ;; Return an initial block index for the given block.
   ;; Multi-field blocks get a 1-element index [0].
   ;; Single-field blocks get a 2-element index [0; 0] (see comment in [runtime.js]).
   (func (export "ox_get_initial_idx")
      (param $block (ref eq)) (result (ref eq))
      (local $b (ref $block))
      (local.set $b (ref.cast (ref $block) (local.get $block)))
      (if (result (ref eq)) (i32.ne (array.len (local.get $b)) (i32.const 2))
         (then
            ;; Multi-field block: 1-element index [0]
            (array.new $block (ref.i31 (i32.const 0)) (i32.const 1)))
         (else
            ;; Single-field block: 2-element index [0; 0]
            (array.new $block (ref.i31 (i32.const 0)) (i32.const 2)))))
)
