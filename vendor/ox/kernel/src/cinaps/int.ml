open! Base
open Stdio

type signedness =
  | Signed
  | Unsigned

type sig_or_struct =
  | Sig
  | Struct

let generate ~module_name ~size_bits ~literal_suffix signedness ~include_constants =
  let std_module, type_sigil =
    if size_bits < 32
    then {%string|Stdlib_stable.Int%{size_bits#Int}_u|}, {%string|#|}
    else {%string|Int%{size_bits#Int}_u|}, {%string|_u|}
  in
  let signed_predef_type = {%string|int%{size_bits#Int}%{type_sigil}|} in
  let compare_f =
    match signedness with
    | Signed -> "compare"
    | Unsigned -> "unsigned_compare"
  in
  let min, max =
    match signedness with
    | Signed ->
      "I64.O.(-(#1L lsl Int.O.(size - 1)))", "I64.O.((#1L lsl Int.O.(size - 1)) - #1L)"
    | Unsigned -> "#0L", "I64.O.((#1L lsl size) - #1L)"
  in
  let to_int name module_ =
    match signedness with
    | Signed -> ""
    | Unsigned ->
      {%string_dedent|
      > let[@inline] %{name} t =
      >   let open %{module_}.O in
      >   %{name} t land ((%{module_}.one lsl size) - %{module_}.one)
      |}
  in
  let of_int_exn name module_ conv =
    {%string_dedent|
    > let[@inline] %{name}_exn i =
    >   let open %{module_}.O in
    >   if i >= (%{conv} min_value_i64) && i <= (%{conv} max_value_i64)
    >   then %{name}_trunc i
    >   else (
    >     match
    >       Printf.failwithf
    >         "%{module_name}.%{name}_exn got integer out of range: %s"
    >         (%{module_}.to_string i)
    >         ()
    >     with
    >     | (_ : Nothing.t) -> .)
    > ;;
    |}
  in
  let t_of_sexp =
    match signedness with
    | Signed ->
      let name = {%string|%{String.lowercase module_name}_of_sexp|} in
      {%string_dedent|
      > let t_of_sexp sexp =
      >   let[@inline] of_sexp_error reason =
      >     match Sexplib0.Sexp_conv.of_sexp_error reason sexp with
      >     | (_ : Nothing.t) -> .
      >   in
      >   match sexp with
      >   | Atom atom ->
      >     (try %{std_module}.of_string atom with
      >      | exn -> of_sexp_error ("%{name}: " ^ Exn.to_string exn))
      >   | List _ -> of_sexp_error "%{name}: atom needed"
      > ;;
      |}
    | Unsigned ->
      {%string_dedent|
      > let t_of_sexp sexp =
      >   let i = I64.t_of_sexp sexp in
      >   try of_i64_exn i with
      >   | exn ->
      >     (match Sexplib0.Sexp_conv.of_sexp_error_exn exn sexp with
      >      | (_ : Nothing.t) -> .)
      > ;;
      |}
  in
  let int_conversions (type_, alias, module_, of_i64) =
    {%string_dedent|
    > (* [%{alias}] conversions *)
    >
    > external to_%{alias} : t -> %{module_}.t @@ portable = "%%{type_}_of_int%{size_bits#Int}#"
    >
    > %{to_int ("to_" ^ alias) module_}
    >
    > external of_%{alias}_trunc : %{module_}.t -> t @@ portable = "%int%{size_bits#Int}#_of_%{type_}"
    >
    > %{of_int_exn ("of_" ^ alias) module_ of_i64}
    |}
  in
  let int_conversions =
    ("int64#", "i64", "I64", "")
    ::
    (if size_bits < 32
     then [ "int", "int", "Int", "I64.to_int_trunc" ]
     else (* [i32] and friends need special [int] conversions *)
       [])
    |> List.rev_map ~f:int_conversions
    |> String.concat_lines
  in
  let wrapping_conversions =
    match signedness with
    | Signed -> ""
    | Unsigned ->
      let alias = {%string|i%{size_bits#Int}|} in
      "\n"
      ^ {%string_dedent|
        > (* [%{alias}] conversions *)
        >
        >
        > external of_%{alias}_wrapping : %{signed_predef_type} -> t @@ portable = "%identity"
        > let _ = of_%{alias}_wrapping
        > external to_%{alias}_wrapping : t -> %{signed_predef_type} @@ portable = "%identity"
        > let _ = to_%{alias}_wrapping
        |}
  in
  let quickcheck =
    let ~shim, ~to_shim, ~of_shim =
      if size_bits < 32
      then
        ( ~shim:{%string|int64|}
        , ~to_shim:"(fun x -> to_i64 x |> I64.box)"
        , ~of_shim:"(fun x -> I64.unbox x |> of_i64_trunc)" )
      else (
        match signedness with
        | Signed -> ~shim:{%string|int%{size_bits#Int}|}, ~to_shim:"box", ~of_shim:"unbox"
        | Unsigned ->
          let boxing_module = {%string|I%{size_bits#Int}.|} in
          ( ~shim:{%string|int%{size_bits#Int}|}
          , ~to_shim:{%string|%{boxing_module}box @@ to_i%{size_bits#Int}_wrapping|}
          , ~of_shim:{%string|of_i%{size_bits#Int}_wrapping @@ %{boxing_module}unbox|} ))
    in
    {%string_dedent|
      > (* quickcheck *)
      >
      > include struct
      >   open Base_quickcheck
      >
      >   let quickcheck_generator =
      >     (Generator.Via_thunk.map [@mode portable]) Generator.%{shim} ~f:(fun f () ->
      >       %{of_shim} (f ()))
      >   ;;
      >
      >   let quickcheck_observer =
      >     (Observer.Via_thunk.unmap [@mode portable]) Observer.%{shim} ~f:(fun f () ->
      >       %{to_shim} (f ()))
      >   ;;
      >
      >   let quickcheck_shrinker =
      >     (Shrinker.Via_thunk.map [@mode portable])
      >       Shrinker.%{shim}
      >       ~f:(fun f () -> %{of_shim} (f ()))
      >       ~f_inverse:(fun f () -> %{to_shim} (f ()))
      >   ;;
      > end
      |}
  in
  let mk_lit i =
    let signed_lit = {%string|#%{i#Int}%{literal_suffix}|} in
    match signedness with
    | Signed -> signed_lit
    | Unsigned -> {%string|of_i%{size_bits#Int}_wrapping %{signed_lit}|}
  in
  let minus_one =
    match signedness with
    | Signed -> {%string|let minus_one = -%{mk_lit 1}|}
    | Unsigned -> ""
  in
  print_endline
    {%string_dedent|
    > let size = %{size_bits#Int}
    > let min_value_i64 = %{min}
    > let max_value_i64 = %{max}
    >
    > %{int_conversions}
    > %{wrapping_conversions}
    >
    > (* derivers *)
    >
    > [%%template
    > [@@@mode.default l = (global, local)]
    >
    > external compare : t @ l -> t @ l -> int @@ portable = "%int%{size_bits#Int}#_%{compare_f}"
    > external equal : t @ l -> t @ l -> bool @@ portable = "%int%{size_bits#Int}#_equal"]
    >
    > let%template[@alloc a = (heap, stack)] sexp_of_t t =
    >   (I64.sexp_of_t [@alloc a]) (to_i64 t) [@exclave_if_stack a]
    > ;;
    >
    > %{t_of_sexp}
    |};
  if include_constants
  then
    print_endline
      {%string_dedent|
      >
      > (* constants *)
      >
      > let zero = %{mk_lit 0}
      > let one = %{mk_lit 1}
      > %{minus_one}
      > let min_value = of_i64_trunc min_value_i64
      > let max_value = of_i64_trunc max_value_i64
      > let num_bits = %{mk_lit size_bits}
      >
      |};
  print_endline
    {%string_dedent|
    > %{quickcheck}
    |}
;;

type flavor =
  | Boxable
  | Taggable

type int_size =
  | Native
  | Fixed of string

type backing_stdlib =
  | Stdlib
  | Stdlib_stable

type int_desc =
  { size : int_size
  ; signedness : signedness
  ; flavor : flavor
  ; backing_stdlib : backing_stdlib
  }

let mk_int size signedness flavor backing_stdlib =
  { size; signedness; flavor; backing_stdlib }
;;

let i8_desc = mk_int (Fixed "8") Signed Taggable Stdlib_stable
let u8_desc = mk_int (Fixed "8") Unsigned Taggable Stdlib_stable
let i16_desc = mk_int (Fixed "16") Signed Taggable Stdlib_stable
let u16_desc = mk_int (Fixed "16") Unsigned Taggable Stdlib_stable
let i32_desc = mk_int (Fixed "32") Signed Boxable Stdlib
let u32_desc = mk_int (Fixed "32") Unsigned Boxable Stdlib
let i64_desc = mk_int (Fixed "64") Signed Boxable Stdlib
let u64_desc = mk_int (Fixed "64") Unsigned Boxable Stdlib
let isize_desc = mk_int Native Signed Boxable Stdlib
let usize_desc = mk_int Native Unsigned Boxable Stdlib

type of_or_to =
  | Of
  | To

let generate0 { size; flavor; signedness; backing_stdlib } sig_or_struct =
  let base_backing_type =
    match size with
    | Native -> "nativeint"
    | Fixed width -> "int" ^ width
  in
  let ox_name =
    (match signedness with
     | Signed -> "i"
     | Unsigned -> "u")
    ^
    match size with
    | Native -> "size"
    | Fixed width -> width
  in
  let backing_type = base_backing_type ^ "#" in
  let constant ~name value =
    match sig_or_struct with
    | Sig -> {%string|val %{name} : t|}
    | Struct -> {%string|let %{name} = %{value}|}
  in
  let backing_module =
    (match backing_stdlib with
     | Stdlib -> ""
     | Stdlib_stable -> "Stdlib_stable.")
    ^ String.capitalize base_backing_type
  in
  let conversion_primitive of_or_to other_type =
    let other_type =
      if String.is_suffix other_type ~suffix:"_u"
      then String.drop_suffix other_type 2 ^ "#"
      else other_type
    in
    if String.equal backing_type other_type
    then "%identity"
    else (
      match of_or_to with
      | Of -> {%string|%%{backing_type}_of_%{other_type}|}
      | To -> {%string|%%{other_type}_of_%{backing_type}|})
  in
  let begin_module =
    match sig_or_struct with
    | Sig -> ": sig @@  portable"
    | Struct -> "= struct"
  in
  let modality =
    match sig_or_struct with
    | Sig -> ""
    | Struct -> "@@ portable"
  in
  let begin_include, end_include =
    match sig_or_struct with
    | Sig -> "include module type of struct", "end"
    | Struct -> "", ""
  in
  print_endline
    {%string_dedent|
    > open Numeric_types
    > type t = %{ox_name}
    |};
  let unboxed_or_untagged =
    match flavor with
    | Boxable -> "unboxed"
    | Taggable -> "untagged"
  in
  let boxing_ops =
    match flavor with
    | Boxable | Taggable ->
      {%string_dedent|
      > external box : t -> (%{base_backing_type}[@local_opt]) %{modality} = "%%{base_backing_type}_of_%{backing_type}"
      > external unbox : (%{base_backing_type}[@local_opt]) -> t %{modality} = "%%{backing_type}_of_%{base_backing_type}"
      |}
  in
  let sign_oblivious_prims =
    (* It's ok to use "%identity" for [globalize] because the on-heap integers are all in
       Base/Core; they won't be redefined by this module *)
    {%string_dedent|
    > external globalize : t @ local -> t %{modality} = "%identity"
    > external equal : t -> t -> bool %{modality} = "%%{backing_type}_equal"
    > external equal__local : t @ local -> t @ local -> bool %{modality} = "%%{backing_type}_equal"
    |}
  in
  let bitwise_prims =
    {%string_dedent|
    >
    > external bit_and : t -> t -> t %{modality} = "%%{backing_type}_and"
    > external bit_or : t -> t -> t %{modality} = "%%{backing_type}_or"
    > external bit_xor : t -> t -> t %{modality} = "%%{backing_type}_xor"
    > external bswap : t -> t %{modality} = "%%{backing_type}_bswap"
    > external select : bool -> t -> t -> t %{modality}
    >   = "caml_csel_value" "caml_csel_%{base_backing_type}_%{unboxed_or_untagged}"
    > [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]
    |}
  in
  let intrinsics =
    match sig_or_struct, signedness with
    | Sig, Signed ->
      {%string_dedent|
      > val popcount : t -> t %{modality}
      > val clz : t -> t %{modality}
      > val ctz : t -> t %{modality}
      > val shift_left : t -> t -> t %{modality}
      > val shift_right_arithmetic : t -> t -> t %{modality}
      > val shift_right_logical : t -> t -> t %{modality}
      |}
    | Sig, Unsigned ->
      {%string_dedent|
      > val popcount : t -> t %{modality}
      > val clz : t -> t %{modality}
      > val ctz : t -> t %{modality}
      > val shift_left : t -> t -> t %{modality}
      > val shift_right : t -> t -> t %{modality}
      |}
    | Struct, Signed ->
      {%string_dedent|
      > module Intrinsics %{begin_module}
      >   external count_set_bits : t -> t %{modality}
      >     = "caml_%{base_backing_type}_popcnt"
      >       "caml_%{base_backing_type}_popcnt_%{unboxed_or_untagged}_to_untagged"
      >   [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]
      >
      >   external count_leading_zeros : t -> t %{modality}
      >     = "caml_%{base_backing_type}_clz"
      >       "caml_%{base_backing_type}_clz_%{unboxed_or_untagged}_to_untagged"
      >   [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]
      >
      >   external count_trailing_zeros : t -> t %{modality}
      >     = "caml_%{base_backing_type}_ctz"
      >       "caml_%{base_backing_type}_ctz_%{unboxed_or_untagged}_to_untagged"
      >   [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]
      >
      >   external shift_left : t -> t -> t %{modality}
      >     = "caml_%{base_backing_type}_shift_left_by_%{base_backing_type}"
      >       "caml_%{base_backing_type}_shift_left_by_%{base_backing_type}_%{unboxed_or_untagged}"
      >   [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]
      >
      >   external shift_right : t -> t -> t %{modality}
      >     = "caml_%{base_backing_type}_shift_right_by_%{base_backing_type}"
      >       "caml_%{base_backing_type}_shift_right_by_%{base_backing_type}_%{unboxed_or_untagged}"
      >   [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]
      >
      >   external shift_right_logical : t -> t -> t %{modality}
      >     = "caml_%{base_backing_type}_shift_right_logical_by_%{base_backing_type}"
      >       "caml_%{base_backing_type}_shift_right_logical_by_%{base_backing_type}_%{unboxed_or_untagged}"
      >   [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]
      > end
      >
      > module Emu = Ocaml_intrinsics_kernel.Emu.Make (struct
      >   type nonrec t = %{base_backing_type}
      >
      >   let logand x y = box (bit_and (unbox x) (unbox y))
      >   let zero = box Constants.zero
      >   let one = box Constants.one
      >   let equal x y = equal (unbox x) (unbox y)
      >   let compare x y = compare (unbox x) (unbox y)
      >   external shift_left : (t[@local_opt]) -> int -> (t[@local_opt]) %{modality} = "%%{base_backing_type}_lsl"
      >   external shift_right : (t[@local_opt]) -> int -> (t[@local_opt]) %{modality} = "%%{base_backing_type}_asr"
      >   external shift_right_logical : (t[@local_opt]) -> int -> (t[@local_opt]) %{modality} = "%%{base_backing_type}_lsr"
      >   let bitwidth = box Constants.num_bits
      >   let to_int x = Conversions.to_int (unbox x)
      >   let of_int x = box (Conversions.of_int x)
      > end)
      >
      > let[@inline always] popcount n =
      >   match Ocaml_intrinsics_kernel.Common.available #() with
      >   | true -> Intrinsics.count_set_bits n
      >   | false -> unbox (Emu.count_set_bits (box n))
      >
      > let[@inline always] clz n =
      >   match Ocaml_intrinsics_kernel.Common.available #() with
      >   | true -> Intrinsics.count_leading_zeros n
      >   | false -> unbox (Emu.count_leading_zeros (box n))
      >
      > let[@inline always] ctz n =
      >   match Ocaml_intrinsics_kernel.Common.available #() with
      >   | true -> Intrinsics.count_trailing_zeros n
      >   | false -> unbox (Emu.count_trailing_zeros (box n))
      >
      > let[@inline always] shift_left n m =
      >   match Ocaml_intrinsics_kernel.Common.available #() with
      >   | true -> Intrinsics.shift_left n m
      >   | false -> unbox (Emu.shift_left (box n) (box m))
      >
      > let[@inline always] shift_right_arithmetic n m =
      >   match Ocaml_intrinsics_kernel.Common.available #() with
      >   | true -> Intrinsics.shift_right n m
      >   | false -> unbox (Emu.shift_right (box n) (box m))
      >
      > let[@inline always] shift_right_logical n m =
      >   match Ocaml_intrinsics_kernel.Common.available #() with
      >   | true -> Intrinsics.shift_right_logical n m
      >   | false -> unbox (Emu.shift_right_logical (box n) (box m))
      |}
    | Struct, Unsigned ->
      let signed_version =
        match size with
        | Native -> "isize"
        | Fixed width -> "i" ^ width
      in
      let signed_module = String.capitalize signed_version in
      {%string_dedent|
      > let[@inline always] popcount n =
      >   let n = Conversions.to_%{signed_version} n in
      >   Conversions.of_%{signed_version} (%{signed_module}_0.Never_overflows.popcount n)
      >
      > let[@inline always] clz n =
      >   let n = Conversions.to_%{signed_version} n in
      >   Conversions.of_%{signed_version} (%{signed_module}_0.Never_overflows.clz n)
      >
      > let[@inline always] ctz n =
      >   let n = Conversions.to_%{signed_version} n in
      >   Conversions.of_%{signed_version} (%{signed_module}_0.Never_overflows.ctz n)
      >
      > let[@inline always] shift_left n m =
      >   let n = Conversions.to_%{signed_version} n in
      >   let m = Conversions.to_%{signed_version} m in
      >   Conversions.of_%{signed_version}
      >     (%{signed_module}_0.Never_overflows.shift_left n m)
      >
      > let[@inline always] shift_right n m =
      >   let n = Conversions.to_%{signed_version} n in
      >   let m = Conversions.to_%{signed_version} m in
      >   Conversions.of_%{signed_version}
      >     (%{signed_module}_0.Never_overflows.shift_right_logical n m)
      |}
  in
  let bitwise_prims_o =
    {%string_dedent|
    > external ( land ) : t -> t -> t %{modality} = "%%{backing_type}_and"
    > external ( lor ) : t -> t -> t %{modality} = "%%{backing_type}_or"
    > external ( lxor ) : t -> t -> t %{modality} = "%%{backing_type}_xor"
    |}
    ^
    match sig_or_struct, signedness with
    | Sig, Signed ->
      {%string_dedent|
      > val ( lsl ) : t -> t -> t %{modality}
      > val ( asr ) : t -> t -> t %{modality}
      > val ( lsr ) : t -> t -> t %{modality}
      |}
    | Sig, Unsigned ->
      {%string_dedent|
      > val ( lsl ) : t -> t -> t %{modality}
      > val ( lsr ) : t -> t -> t %{modality}
      |}
    | Struct, Signed ->
      {%string_dedent|
      > let ( lsl ) = Never_overflows.shift_left
      > let ( asr ) = Never_overflows.shift_right_arithmetic
      > let ( lsr ) = Never_overflows.shift_right_logical
      |}
    | Struct, Unsigned ->
      {%string_dedent|
      > let ( lsl ) = Never_overflows.shift_left
      > let ( lsr ) = Never_overflows.shift_right
      |}
  in
  match signedness with
  | Signed ->
    let reexport name = {%string|Conversions.unbox %{backing_module}.%{name}|} in
    let num_bits_as_int =
      match size with
      | Native -> backing_module ^ ".size"
      | Fixed size -> size
    in
    print_endline
      {%string_dedent|
      > module Conversions %{begin_module}
      >   %{boxing_ops}
      >
      >   external of_f64 : f64 -> t %{modality} = "%{conversion_primitive Of "float_u"}"
      >   external of_f32 : f32 -> t %{modality} = "%{conversion_primitive Of "float32_u"}"
      >   external of_int : int -> t %{modality} = "%{conversion_primitive Of "int"}"
      >   external of_i8 : i8 -> t %{modality} = "%{conversion_primitive Of "int8_u"}"
      >   external of_i16 : i16 -> t %{modality} = "%{conversion_primitive Of "int16_u"}"
      >   external of_i32 : i32 -> t %{modality} = "%{conversion_primitive Of "int32_u"}"
      >   external of_i64 : i64 -> t %{modality} = "%{conversion_primitive Of "int64_u"}"
      >   external of_isize : isize -> t %{modality} = "%{conversion_primitive Of "nativeint_u"}"
      >   external to_f64 : t -> f64 %{modality} = "%{conversion_primitive To "float_u"}"
      >   external to_f32 : t -> f32 %{modality} = "%{conversion_primitive To "float32_u"}"
      >   external to_int : t -> int %{modality} = "%{conversion_primitive To "int"}"
      >   external to_i8 : t -> i8 %{modality} = "%{conversion_primitive To "int8_u"}"
      >   external to_i16 : t -> i16 %{modality} = "%{conversion_primitive To "int16_u"}"
      >   external to_i32 : t -> i32 %{modality} = "%{conversion_primitive To "int32_u"}"
      >   external to_i64 : t -> i64 %{modality} = "%{conversion_primitive To "int64_u"}"
      >   external to_isize : t -> isize %{modality} = "%{conversion_primitive To "nativeint_u"}"
      > end
      >
      > module Constants %{begin_module}
      >   %{constant ~name:"zero" (reexport "zero")}
      >   %{constant ~name:"one" (reexport "one")}
      >   %{constant ~name:"minus_one" (reexport "minus_one")}
      >   %{constant ~name:"min_value" (reexport "min_int")}
      >   %{constant ~name:"max_value" (reexport "max_int")}
      >   %{constant ~name:"num_bits" ("Conversions.of_int " ^ num_bits_as_int)}
      > end
      >
      > module May_overflow %{begin_module}
      >   external add : t -> t -> t %{modality} = "%%{backing_type}_add"
      >   external succ : t -> t %{modality} = "%%{backing_type}_succ"
      >   external mul : t -> t -> t %{modality} = "%%{backing_type}_mul"
      >   external div : t -> t -> t %{modality} = "%%{backing_type}_div"
      >   external unsafe_div : t -> t -> t %{modality} = "%%{backing_type}_unsafe_div"
      >   external neg : t -> t %{modality} = "%%{backing_type}_neg"
      >   external pred : t -> t %{modality} = "%%{backing_type}_pred"
      >   external sub : t -> t -> t %{modality} = "%%{backing_type}_sub"
      > end
      >
      > module Never_overflows %{begin_module}
      >   external rem : t -> t -> t %{modality} = "%%{backing_type}_mod"
      >   external unsafe_rem : t -> t -> t %{modality} = "%%{backing_type}_unsafe_mod"
      >
      >   %{boxing_ops}
      >   %{sign_oblivious_prims}
      >   external compare : t -> t -> int %{modality} = "%%{backing_type}_compare"
      >   external compare__local : t @ local -> t @ local -> int %{modality} = "%%{backing_type}_compare"
      >
      >   %{bitwise_prims}
      >   %{intrinsics}
      > end
      >
      > module O %{begin_module}
      >   module May_overflow %{begin_module}
      >     external ( + ) : t -> t -> t %{modality} = "%%{backing_type}_add"
      >     external ( * ) : t -> t -> t %{modality} = "%%{backing_type}_mul"
      >     external ( / ) : t -> t -> t %{modality} = "%%{backing_type}_div"
      >     external rem : t -> t -> t %{modality} = "%%{backing_type}_mod"
      >     external ( ~- ) : t -> t %{modality} = "%%{backing_type}_neg"
      >     external ( - ) : t -> t -> t %{modality} = "%%{backing_type}_sub"
      >   end
      >
      >   module Never_overflows %{begin_module}
      >     external ( = ) : t -> t -> bool %{modality} = "%%{backing_type}_equal"
      >     external ( <> ) : t -> t -> bool %{modality} = "%%{backing_type}_notequal"
      >     external ( >= ) : t -> t -> bool %{modality} = "%%{backing_type}_greaterequal"
      >     external ( > ) : t -> t -> bool %{modality} = "%%{backing_type}_greaterthan"
      >     external ( <= ) : t -> t -> bool %{modality} = "%%{backing_type}_lessequal"
      >     external ( < ) : t -> t -> bool %{modality} = "%%{backing_type}_lessthan"
      >
      >     %{bitwise_prims_o}
      >   end
      > end
      >
      > %{begin_include}
      > include Constants
      > include Conversions
      > include May_overflow
      > include Never_overflows
      > %{end_include}
      |}
  | Unsigned ->
    let signed_version =
      match size with
      | Native -> "isize"
      | Fixed width -> "i" ^ width
    in
    let signed_constants_module = String.capitalize signed_version ^ "_0.Constants" in
    let reexport name =
      {%string|Conversions.of_%{signed_version} %{signed_constants_module}.%{name}|}
    in
    print_endline
      {%string_dedent|
      > module Conversions %{begin_module}
      >   external of_%{signed_version} : %{signed_version} -> t %{modality} = "%identity"
      >   external to_%{signed_version} : t -> %{signed_version} %{modality} = "%identity"
      > end
      >
      > module Constants %{begin_module}
      >   %{constant ~name:"zero" (reexport "zero")}
      >   %{constant ~name:"one" (reexport "one")}
      >   %{constant ~name:"min_value" (reexport "zero")}
      >   %{constant ~name:"max_value" (reexport "minus_one")}
      >   %{constant ~name:"num_bits" (reexport "num_bits")}
      > end
      >
      > module May_overflow_past_max_int %{begin_module}
      >   external add : t -> t -> t %{modality} = "%%{backing_type}_add"
      >   external succ : t -> t %{modality} = "%%{backing_type}_succ"
      >   external mul : t -> t -> t %{modality} = "%%{backing_type}_mul"
      > end
      >
      > module May_overflow_past_min_int %{begin_module}
      >   external pred : t -> t %{modality} = "%%{backing_type}_pred"
      >   external sub : t -> t -> t %{modality} = "%%{backing_type}_sub"
      > end
      >
      > module Never_overflows %{begin_module}
      >   external div : t -> t -> t %{modality} = "%%{backing_type}_unsigned_div"
      >   external rem : t -> t -> t %{modality} = "%%{backing_type}_unsigned_mod"
      >   external unsafe_div : t -> t -> t %{modality} = "%%{backing_type}_unsafe_unsigned_div"
      >   external unsafe_rem : t -> t -> t %{modality} = "%%{backing_type}_unsafe_unsigned_mod"
      >
      >   %{sign_oblivious_prims}
      >   external compare : t -> t -> int %{modality} = "%%{backing_type}_unsigned_compare"
      >   external compare__local : t @ local -> t @ local -> int %{modality} = "%%{backing_type}_unsigned_compare"
      >
      >   %{bitwise_prims}
      >   %{intrinsics}
      > end
      >
      > module O %{begin_module}
      >   module May_overflow_past_max_int %{begin_module}
      >     external ( + ) : t -> t -> t %{modality} = "%%{backing_type}_add"
      >     external ( * ) : t -> t -> t %{modality} = "%%{backing_type}_mul"
      >   end
      >
      >   module May_overflow_past_min_int %{begin_module}
      >     external ( - ) : t -> t -> t %{modality} = "%%{backing_type}_sub"
      >   end
      >
      >   module Never_overflows %{begin_module}
      >     external ( / ) : t -> t -> t %{modality} = "%%{backing_type}_unsigned_div"
      >     external rem : t -> t -> t %{modality} = "%%{backing_type}_unsigned_mod"
      >
      >     external ( = ) : t -> t -> bool %{modality} = "%%{backing_type}_equal"
      >     external ( <> ) : t -> t -> bool %{modality} = "%%{backing_type}_notequal"
      >     external ( >= ) : t -> t -> bool %{modality} = "%%{backing_type}_unsigned_greaterequal"
      >     external ( > ) : t -> t -> bool %{modality} = "%%{backing_type}_unsigned_greaterthan"
      >     external ( <= ) : t -> t -> bool %{modality} = "%%{backing_type}_unsigned_lessequal"
      >     external ( < ) : t -> t -> bool %{modality} = "%%{backing_type}_unsigned_lessthan"
      >
      >     %{bitwise_prims_o}
      >   end
      > end
      >
      > %{begin_include}
      > include Constants
      > include Conversions
      > include May_overflow_past_max_int
      > include May_overflow_past_min_int
      > include Never_overflows
      > %{end_include}
      |}
;;
