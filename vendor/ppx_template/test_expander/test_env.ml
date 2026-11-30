open! Base
open Expect_test_helpers_base
open Ppx_template_expander

let%expect_test "Env.initial" =
  print_s (Env.sexp_of_t (force Env.initial));
  [%expect
    {|
    ((base (: (Set Kind)) (= base) (~ bits64 bits32 word float64 float32 value))
     (base_non_value
       (: (Set Kind))
       (= base_non_value)
       (~ bits64 bits32 word float64 float32))
     (base_or_null
       (: (Set Kind))
       (= base_or_null)
       (~ bits64 bits32 word float64 float32 value_or_null))
     (base_or_null_with_imm
       (: (Set Kind))
       (= base_or_null_with_imm)
       (~ bits64 bits32 word float64 float32 immediate immediate64 value_or_null))
     (base_with_imm
       (: (Set Kind))
       (= base_with_imm)
       (~ bits64 bits32 word float64 float32 immediate immediate64 value))
     (heap (: (Set Alloc)) (= heap))
     (heap_global (: (Tuple Alloc (Mode Locality))) (= (Tuple heap global)))
     (stack (: (Set Alloc)) (= stack))
     (stack_local (: (Tuple Alloc (Mode Locality))) (= (Tuple stack local)))
     (sync (: (Set Synchro)) (= sync))
     (sync_contended
       (: (Tuple Synchro (Mode Contention)))
       (= (Tuple sync contended)))
     (sync_shared (: (Tuple Synchro (Mode Contention))) (= (Tuple sync shared)))
     (unsync (: (Set Synchro)) (= unsync))
     (unsync_uncontended
       (: (Tuple Synchro (Mode Contention)))
       (= (Tuple unsync uncontended)))
     (value_or_null_with_imm
       (: (Set Kind))
       (= value_or_null_with_imm)
       (~ immediate immediate64 value_or_null))
     (value_with_imm
       (: (Set Kind))
       (= value_with_imm)
       (~ immediate immediate64 value)))
    |}]
;;
