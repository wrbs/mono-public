(module
   (import "env" "Int32_val" (func $Int32_val (param (ref eq)) (result i32)))
   (import "env" "Int64_val" (func $Int64_val (param (ref eq)) (result i64)))
   (import "env" "Double_val"
      (func $Double_val (param (ref eq)) (result f64)))
   (import "env" "caml_copy_int32"
      (func $caml_copy_int32 (param $i i32) (result (ref eq))))
   (import "env" "caml_hash_mix_int"
      (func $caml_hash_mix_int (param i32) (param i32) (result i32)))
   (import "env" "caml_hash_mix_int64"
      (func $caml_hash_mix_int64 (param i32) (param i64) (result i32)))
   (import "env" "caml_hash_mix_double"
      (func $caml_hash_mix_double (param i32) (param f64) (result i32)))
   (import "env" "caml_hash_mix_string"
      (func $caml_hash_mix_string
         (param i32) (param (ref $string)) (result i32)))
   (import "env" "caml_hash_mix_final"
      (func $caml_hash_mix_final (param i32) (result i32)))
   (@if $portable-int
   (@then
      ;; Mirrors native [Long_val] truncated to a uint32.
      (import "env" "portable_int_val_32"
         (func $state_val (param (ref eq)) (result i32)))
      (import "env" "portable_int_val"
         (func $int_val (param (ref eq)) (result i64)))
   ))

   (type $string (array (mut i8)))
   (type $compare
      (func (param (ref eq)) (param (ref eq)) (param i32) (result i32)))
   (type $hash
      (func (param (ref eq)) (result i32)))
   (type $fixed_length (struct (field $bsize_32 i32) (field $bsize_64 i32)))
   (type $serialize
      (func (param (ref eq)) (param (ref eq)) (result i32) (result i32)))
   (type $deserialize (func (param (ref eq)) (result (ref eq)) (result i32)))
   (type $dup (func (param (ref eq)) (result (ref eq))))
   (type $custom_operations
      (struct
         (field $id (ref $string))
         (field $compare (ref null $compare))
         (field $compare_ext (ref null $compare))
         (field $hash (ref null $hash))
         (field $fixed_length (ref null $fixed_length))
         (field $serialize (ref null $serialize))
         (field $deserialize (ref null $deserialize))
         (field $dup (ref null $dup))))
   (type $custom (sub (struct (field (ref $custom_operations)))))
   (type $int32
      (sub final $custom (struct (field (ref $custom_operations)) (field i32))))

   (@if $portable-int
   (@then
      ;; In portable-int mode, [Sys.word_size] is 64, so
      ;; [Base_internalhash_types.state] uses the [Immediate] representation:
      ;; the state is a plain OCaml int holding a uint32 (mirroring the
      ;; native stubs, which pretend the int32 hash state is stored in an
      ;; OCaml int). Since a uint32 does not fit in an i31, the state may be
      ;; a boxed large int.
      (type $ocaml_large_int (struct (field i64)))

      (func $val_state (param $h i32) (result (ref eq))
         ;; Mirrors native [Val_long] of a uint32: always non-negative.
         (if (result (ref eq))
             (i32.lt_u (local.get $h) (i32.const 0x40000000))
            (then (ref.i31 (local.get $h)))
            (else
               (struct.new $ocaml_large_int
                  (i64.extend_i32_u (local.get $h))))))

      (func (export "Base_internalhash_fold_int64")
         (param $st (ref eq)) (param $i (ref eq)) (result (ref eq))
         (call $val_state
            (call $caml_hash_mix_int64
               (call $state_val (local.get $st))
               (call $Int64_val (local.get $i)))))

      (func (export "Base_internalhash_fold_int")
         (param $st (ref eq)) (param $i (ref eq)) (result (ref eq))
         (local $d i64)
         (local.set $d (call $int_val (local.get $i)))
         ;; Mirrors native [caml_hash_mix_intnat]: fold the 64-bit int to 32
         ;; bits before mixing.
         (call $val_state
            (call $caml_hash_mix_int
               (call $state_val (local.get $st))
               (i32.wrap_i64
                  (i64.xor
                     (i64.xor (local.get $d)
                        (i64.shr_s (local.get $d) (i64.const 32)))
                     (i64.shr_s (local.get $d) (i64.const 63)))))))

      (func (export "Base_internalhash_fold_float")
         (param $st (ref eq)) (param $f (ref eq)) (result (ref eq))
         (call $val_state
            (call $caml_hash_mix_double
               (call $state_val (local.get $st))
               (call $Double_val (local.get $f)))))

      (func (export "Base_internalhash_fold_string")
         (param $st (ref eq)) (param $s (ref eq)) (result (ref eq))
         (call $val_state
            (call $caml_hash_mix_string
               (call $state_val (local.get $st))
               (ref.cast (ref $string) (local.get $s)))))

      (func (export "Base_internalhash_get_hash_value")
         (param $st (ref eq)) (result (ref eq))
         (ref.i31
            (i32.and
               (call $caml_hash_mix_final (call $state_val (local.get $st)))
               (i32.const 0x3FFFFFFF))))
   )
   (@else
      (func (export "Base_internalhash_fold_int64")
         (param $st (ref eq)) (param $i (ref eq)) (result (ref eq))
         (call $caml_copy_int32
            (call $caml_hash_mix_int64
               (call $Int32_val (local.get $st))
               (call $Int64_val (local.get $i)))))

      (func (export "Base_internalhash_fold_int")
         (param $st (ref eq)) (param $i (ref eq)) (result (ref eq))
         (call $caml_copy_int32
            (call $caml_hash_mix_int
               (call $Int32_val (local.get $st))
               (i31.get_s (ref.cast (ref i31) (local.get $i))))))

      (func (export "Base_internalhash_fold_float")
         (param $st (ref eq)) (param $f (ref eq)) (result (ref eq))
         (call $caml_copy_int32
            (call $caml_hash_mix_double
               (call $Int32_val (local.get $st))
               (call $Double_val (local.get $f)))))

      (func (export "Base_internalhash_fold_string")
         (param $st (ref eq)) (param $s (ref eq)) (result (ref eq))
         (call $caml_copy_int32
            (call $caml_hash_mix_string
               (call $Int32_val (local.get $st))
               (ref.cast (ref $string) (local.get $s)))))

      (func (export "Base_internalhash_get_hash_value")
         (param $st (ref eq)) (result (ref eq))
         (ref.i31
            (i32.and
               (call $caml_hash_mix_final (call $Int32_val (local.get $st)))
               (i32.const 0x3FFFFFFF))))))
)
