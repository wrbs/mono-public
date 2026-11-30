open! Core

type what_to_generate =
  | Intf
  | Impl

let module_start = function
  | Impl -> {|= struct|}
  | Intf -> {|: sig|}
;;

let unsafe_strings ~unsafe =
  if unsafe then ~unsafe_:{|unsafe_|}, ~u:{|u|} else ~unsafe_:{||}, ~u:{||}
;;

module Index = struct
  type t =
    | Tagged_int
    | Unboxed of
        { type_name : string
        ; kind : string
        ; small : bool (* always fits in int *)
        }

  let infos ~for_reference index =
    match index with
    | Unboxed { type_name; kind; small } when not for_reference ->
      let boxed_index_module = String.capitalize type_name in
      let index_module = {%string|%{boxed_index_module}_u|} in
      let index_to_int_exn, index_to_int_trunc, type_sigil =
        if small
        then {|to_int|}, {|to_int|}, {|#|}
        else {|to_int_exn|}, {|to_int_trunc|}, {|_u|}
      in
      ( ~index_name:{%string|%{type_name}%{type_sigil}|}
      , ~index_sigil:{%string|_indexed_by_%{type_name}#|}
      , ~index_kind:kind
      , ~index_module
      , ~index_to_int_exn:{%string|%{index_module}.%{index_to_int_exn}|}
      , ~index_to_int_trunc:{%string|%{index_module}.%{index_to_int_trunc}|} )
    | Unboxed _ | Tagged_int ->
      ( ~index_name:{|int|}
      , ~index_sigil:{||}
      , ~index_kind:{|value|}
      , ~index_module:{|Int|}
      , ~index_to_int_exn:{||}
      , ~index_to_int_trunc:{||} )
  ;;

  let all =
    [ Tagged_int
    ; Unboxed { type_name = "int8"; kind = "bits8"; small = true }
    ; Unboxed { type_name = "int16"; kind = "bits16"; small = true }
    ; Unboxed { type_name = "int32"; kind = "bits32"; small = false }
    ; Unboxed { type_name = "int64"; kind = "bits64"; small = false }
    ; Unboxed { type_name = "nativeint"; kind = "word"; small = false }
    ]
  ;;

  let generate_per_index all ~f what =
    List.iter all ~f:(fun index ->
      (match index with
       | Tagged_int -> ()
       | Unboxed { type_name; _ } ->
         print_endline {%string|module Indexed_by_%{type_name}%{module_start what}|});
      f index;
      match index with
      | Tagged_int -> ()
      | Unboxed _ -> print_endline {|end|})
  ;;
end

module Stringlike = struct
  module Container = struct
    type t =
      { name : string
      ; ref_module_override : string option
      (** Some of the functions we add in this library don't have counterparts in the
          corresponding unboxed library. In that case, we might choose to test against the
          implementation in a different container (we use [Bigstring] as the reference
          implementation). *)
      ; generate_setters : bool
      }

    let all =
      [ { name = "bytes"
        ; ref_module_override = Some "Bigstring"
        ; generate_setters = true
        }
      ; { name = "string"
        ; ref_module_override = Some "Bigstring"
        ; generate_setters = false
        }
      ; { name = "bigstring"; ref_module_override = None; generate_setters = true }
      ]
    ;;

    let getters_and_maybe_setters { generate_setters; _ } ~getters ~setters =
      getters :: (if generate_setters then [ setters ] else []) |> String.concat_lines
    ;;
  end

  module Data = struct
    type reference_repr =
      | Boxed_self
      | Int
      (** The upstream reference type we use when testing our bindings. E.g., since there
          are upstream functions that support [int64], the [reference_repr] for [int64_u]
          is [Boxed_self]. Since there is no upstream support for [int16], and functions
          for manipulating 16-bit data read/write to/from [int]s, the [reference_repr] for
          [int16#] is [Int]. *)

    type int_desc =
      { bits : string
      ; reference_repr : reference_repr
      }

    type t =
      | Float of { bits : string }
      | Int of int_desc

    let infos ~for_reference data =
      let ~data_width, ~type_family, ~kind_family, ~data_sigil =
        match data with
        | Int { bits; _ } ->
          ~data_width:bits, ~type_family:{|int|}, ~kind_family:{|bits|}, ~data_sigil:{||}
        | Float { bits } ->
          ( ~data_width:bits
          , ~type_family:{|float|}
          , ~kind_family:{|float|}
          , ~data_sigil:{|f|} )
      in
      let data_name = {%string|%{type_family}%{data_width}|} in
      let type_sigil =
        match data with
        | Int { reference_repr = Boxed_self; bits = _ } | Float _ -> {|_u|}
        | Int { reference_repr = Int; bits = _ } -> {|#|}
      in
      let reference_repr =
        match data with
        | Int { reference_repr; _ } -> reference_repr
        | Float _ -> Boxed_self
      in
      match reference_repr with
      | Int when for_reference ->
        (* If an int type is not upstream compatible, our reference implementation uses
           [int]s to represent data. *)
        ( ~data_name
        , ~data_type:{|int|}
        , ~data_width
        , ~unboxed_sigil:{||}
        , ~data_module:{|Int|}
        , ~data_kind:{|value|}
        , ~exn_suffix:{|_exn|}
        , ~t_infix:{||}
        , ~data_sigil
        , ~sign_sigil:{||}
        , ~reference_repr )
      | Int | Boxed_self ->
        (* Otherwise, we use the numeric type that corresponds to the data width. If we
           are generating bindings for reference, we use the boxed version; otherwise, we
           use the unboxed version. *)
        let unboxed_sigil, type_sigil =
          if for_reference then {||}, {||} else {|#|}, type_sigil
        in
        let sign_sigil, t_infix =
          match reference_repr with
          | Boxed_self -> {||}, {|_t|}
          | Int -> {|i|}, {||}
        in
        let data_module = {%string|%{String.capitalize data_name}_u|} in
        ( ~data_name
        , ~data_type:{%string|%{data_name}%{type_sigil}|}
        , ~data_width
        , ~unboxed_sigil
        , ~data_module
        , ~data_kind:{%string|%{kind_family}%{data_width}|}
        , ~exn_suffix:{||}
        , ~t_infix
        , ~data_sigil
        , ~sign_sigil
        , ~reference_repr )
    ;;

    let all =
      [ Int { bits = "8"; reference_repr = Int }
      ; Int { bits = "16"; reference_repr = Int }
      ; Int { bits = "32"; reference_repr = Boxed_self }
      ; Int { bits = "64"; reference_repr = Boxed_self }
      ; Float { bits = "32" }
      ]
    ;;
  end

  let externals
    ~for_reference
    ~unsafe
    ~(container : Container.t)
    ~index
    ~(data : Data.t)
    ~what
    : string
    =
    let%tydi { name = container_name; _ } = container in
    let ~unsafe_, ~u = unsafe_strings ~unsafe in
    let ~index_name, ~index_sigil, .. = Index.infos ~for_reference index in
    let ~data_name, ~data_type, ~data_width, ~unboxed_sigil, ~data_sigil, ~sign_sigil, .. =
      Data.infos ~for_reference data
    in
    let prim_suffix =
      {%string|%{data_sigil}%{data_width}%{u}%{unboxed_sigil}%{index_sigil}|}
    in
    let portability =
      match what with
      | Intf -> ""
      | Impl -> "@@ portable"
    in
    (* The names of the upstream one-byte getting/setting functions are special *)
    let getter =
      match {%string|%caml_%{container_name}_get%{sign_sigil}%{prim_suffix}|} with
      | "%caml_bytes_get8" -> "%bytes_safe_get"
      | "%caml_string_get8" -> "%string_safe_get"
      | "%caml_bigstring_get8" -> "%caml_ba_ref_1"
      | getter -> getter
    in
    let setter =
      match {%string|%caml_%{container_name}_set%{prim_suffix}|} with
      | "%caml_bytes_set8" -> "%bytes_safe_set"
      | "%caml_bigstring_set8" -> "%caml_ba_set_1"
      | setter -> setter
    in
    Container.getters_and_maybe_setters
      container
      ~getters:
        {%string_dedent|
          > external %{unsafe_}get_%{data_name}
          >   :  (%{container_name}[@local_opt])
          >   -> %{index_name}
          >   -> %{data_type}
          >   %{portability}
          >   =  "%{getter}"
          |}
      ~setters:
        {%string_dedent|
          > external %{unsafe_}set_%{data_name}
          >   :  (%{container_name}[@local_opt])
          >   -> %{index_name}
          >   -> %{data_type}
          >   -> unit
          >   %{portability}
          >   =  "%{setter}"
          |}
  ;;

  let make_le_be
    ~what
    ~unsafe
    ~(container : Container.t)
    ~index
    (int_desc : Data.int_desc)
    : string
    =
    (* This is the more general shape of wrapper that gets used for 16, 32, and 64-bit
       access. In the 16-bit case, they handle integer bounds checks and sign-extension.
    *)
    let%tydi { bits; _ } = int_desc in
    let%tydi { name = container_name; _ } = container in
    let unsafe_pref = if unsafe then {|unsafe_|} else {||} in
    let ~data_type, ~exn_suffix, .. = Data.infos ~for_reference:false (Int int_desc) in
    let exn_suffix = if unsafe then {||} else exn_suffix in
    let exported_get end_ = {%string|%{unsafe_pref}get_int%{bits}_%{end_}|} in
    let exported_set end_ =
      {%string|%{unsafe_pref}set_int%{bits}_%{end_}%{exn_suffix}|}
    in
    match what with
    | Impl ->
      (* [[@@zero_alloc]] in signatures requires that the corresponding binding in the
         implementation is syntactically a function. So, after defining each getter and
         setter as a top-level [if/then/else] between the swapped and unswapped versions
         based on system endianness, we re-export an eta-expanded version that is actually
         a syntactic function.

         We could move the [if/then/else] into an eta-expanded version of the function
         instead of keeping it at the top-level and then eta-expanding separately, but
         this could (and seemingly does) introduce runtime branching, even with [-O3]. *)
      Container.getters_and_maybe_setters
        container
        ~getters:
          {%string_dedent|
           > let[@zero_alloc] %{unsafe_pref}get_int%{bits}_swap
           >   t ~pos
           >   =
           >   (swap%{bits} (%{unsafe_pref}get_int%{bits} t pos))
           >
           > let[@zero_alloc] %{unsafe_pref}get_int%{bits}_noswap
           >   t ~pos
           >   =
           >   (%{unsafe_pref}get_int%{bits} t pos)
           >
           > let %{exported_get "le"} =
           >   if Stdlib.Sys.big_endian
           >   then %{unsafe_pref}get_int%{bits}_swap
           >   else %{unsafe_pref}get_int%{bits}_noswap
           >
           > let[@inline always][@zero_alloc] %{exported_get "le"} t ~pos =
           >   (%{exported_get "le"} [@inlined always]) t ~pos
           >
           > let %{exported_get "be"} =
           >   if Stdlib.Sys.big_endian
           >   then %{unsafe_pref}get_int%{bits}_noswap
           >   else %{unsafe_pref}get_int%{bits}_swap
           >
           > let[@inline always][@zero_alloc] %{exported_get "be"} t ~pos =
           >   (%{exported_get "be"} [@inlined always]) t ~pos
           |}
        ~setters:
          {%string_dedent|
           > let[@zero_alloc] %{unsafe_pref}set_int%{bits}_swap
           >   t ~pos x
           >   =
           >   %{unsafe_pref}set_int%{bits} t pos (swap%{bits} x)
           >
           > let[@zero_alloc] %{unsafe_pref}set_int%{bits}_noswap
           >   t ~pos x
           >   =
           >   %{unsafe_pref}set_int%{bits} t pos x
           >
           > let %{exported_set "le"} =
           >   if Stdlib.Sys.big_endian
           >   then %{unsafe_pref}set_int%{bits}_swap
           >   else %{unsafe_pref}set_int%{bits}_noswap
           >
           > let[@inline always][@zero_alloc] %{exported_set "le"} t ~pos x =
           >   (%{exported_set "le"}[@inlined always]) t ~pos x
           >
           > let %{exported_set "be"} =
           >   if Stdlib.Sys.big_endian
           >   then %{unsafe_pref}set_int%{bits}_noswap
           >   else %{unsafe_pref}set_int%{bits}_swap
           >
           > let[@inline always][@zero_alloc] %{exported_set "be"} t ~pos x =
           >   (%{exported_set "be"}[@inlined always]) t ~pos x
           |}
    | Intf ->
      let ~index_name, .. = Index.infos ~for_reference:false index in
      Container.getters_and_maybe_setters
        container
        ~getters:
          {%string_dedent|
           > val %{exported_get "le"}
           >   :  %{container_name} @ local
           >   -> pos:%{index_name}
           >   -> %{data_type}
           > [@@zero_alloc]
           >
           > val %{exported_get "be"}
           >   :  %{container_name} @ local
           >   -> pos:%{index_name}
           >   -> %{data_type}
           > [@@zero_alloc]
           |}
        ~setters:
          {%string_dedent|
           > val %{exported_set "le"}
           >   :  %{container_name} @ local
           >   -> pos:%{index_name}
           >   -> %{data_type}
           >   -> unit
           > [@@zero_alloc]
           >
           > val %{exported_set "be"}
           >   :  %{container_name} @ local
           >   -> pos:%{index_name}
           >   -> %{data_type}
           >   -> unit
           > [@@zero_alloc]
           |}
  ;;

  let generate what =
    List.iter Container.all ~f:(fun ({ name = container_name; _ } as container) ->
      print_endline
        {%string|module %{String.capitalize container_name}%{module_start what}|};
      Index.generate_per_index Index.all what ~f:(fun index ->
        List.bind Data.all ~f:(fun data ->
          externals ~for_reference:false ~unsafe:false ~container ~index ~data ~what
          :: externals ~for_reference:false ~unsafe:true ~container ~index ~data ~what
          ::
          (match data with
           | Int data when not (String.equal data.bits "8") ->
             [ make_le_be ~what ~unsafe:false ~container ~index data
             ; make_le_be ~what ~unsafe:true ~container ~index data
             ]
           | Int _ | Float _ -> []))
        |> String.concat_lines
        |> print_endline);
      print_endline {|end|})
  ;;

  module Test = struct
    let setup_with_override ~ref_module_override setup =
      setup ~override_suffix:{||} ~override:None
      ::
      (match ref_module_override with
       | Some _ -> [ setup ~override_suffix:{|_custom|} ~override:ref_module_override ]
       | None -> [])
      |> String.concat_lines
    ;;

    let per_container_setup ~container:({ name; ref_module_override; _ } : Container.t) =
      let module_name = String.capitalize name in
      setup_with_override ~ref_module_override (fun ~override_suffix ~override ->
        let ref_arg =
          match override with
          | None -> module_name
          | Some override ->
            {%string_dedent|
            > struct
            >   include %{override}
            >
            >   let copy t = of_%{name} t
            > end
            |}
        in
        {%string_dedent|
        > module Test_helpers%{override_suffix} =
        >   Make_test_helpers (%{module_name}) (%{ref_arg}) (Arg)
        |})
    ;;

    let per_index_setup ~index ~container:({ ref_module_override; _ } : Container.t) =
      let ~index_kind, ~index_module, .. = Index.infos ~for_reference:false index in
      setup_with_override ~ref_module_override (fun ~override_suffix ~override:_ ->
        {%string_dedent|
        > module Test_helpers%{override_suffix} =
        >   Test_helpers%{override_suffix}.Make_for_index[@kind %{index_kind}]
        >   (%{index_module})
        |})
    ;;

    let per_data_setup ~container ~ref_module_override ~index ~data =
      let ~data_name, ~data_module, ~data_kind, .. =
        Data.infos ~for_reference:false data
      in
      let functors =
        setup_with_override ~ref_module_override (fun ~override_suffix ~override:_ ->
          {%string_dedent|
          > module Test_%{data_name}%{override_suffix} =
          >   Test_helpers%{override_suffix}.Make_for_data[@kind %{data_kind}]
          >     (%{data_module})
          |})
      in
      let externals =
        {%string_dedent|
        > %{externals ~for_reference:true ~unsafe:false ~container ~index ~data ~what:Impl}
        |}
      in
      [ functors; externals ] |> String.concat_lines
    ;;

    let test_le_be
      ~ref_module_override
      ~le_or_be
      ~labelled
      ~(container : Container.t)
      ~index
      ~data
      =
      let%tydi { name; _ } = container in
      let ~data_name, ~exn_suffix, ~t_infix, ~reference_repr, .. =
        Data.infos ~for_reference:false data
      in
      let ~index_name, .. = Index.infos ~for_reference:false index in
      let wrapper_prefix = if labelled then {|labelled_|} else {||} in
      let t_infix = if String.is_empty le_or_be then {||} else t_infix in
      let submodule =
        match index with
        | Tagged_int -> {||}
        | Unboxed { type_name; _ } -> {%string|.Indexed_by_%{type_name}|}
      in
      let name = String.capitalize name in
      let ref_module, override_suffix =
        match ref_module_override with
        | Some override -> {%string|%{override}.|}, {|_custom|}
        | None -> (if labelled then {%string|%{name}.|} else {||}), {||}
      in
      let ref_set_exn_suffix =
        match reference_repr with
        | Int when not (String.is_empty ref_module) -> {|_exn|}
        | Int | Boxed_self -> {||}
      in
      let f_ref_get = {%string|%{ref_module}get_%{data_name}%{t_infix}%{le_or_be}|} in
      let f_ref_set =
        {%string|%{ref_module}set_%{data_name}%{t_infix}%{le_or_be}%{ref_set_exn_suffix}|}
      in
      let f_ref_get, f_ref_set =
        match reference_repr with
        | Boxed_self -> f_ref_get, f_ref_set
        | Int ->
          let boxed_data_module = String.capitalize data_name in
          let label_sigil = if labelled then {|~|} else {||} in
          ( {%string_dedent|
            > (fun a %{label_sigil}pos ->
            >   %{boxed_data_module}.of_int (%{f_ref_get} a %{label_sigil}pos))
            |}
          , {%string_dedent|
            > (fun a %{label_sigil}pos x ->
            >   %{f_ref_set} a %{label_sigil}pos (%{boxed_data_module}.to_int x))
            |}
          )
      in
      Container.getters_and_maybe_setters
        container
        ~getters:
          {%string_dedent|
          > let _test_get_%{data_name}%{le_or_be} : unit =
          >   Test_%{data_name}%{override_suffix}.test_%{wrapper_prefix}getter
          >     ~test_name:"%{name} %{index_name} get_%{data_name}%{le_or_be}"
          >     ~f:T.%{name}%{submodule}.get_%{data_name}%{le_or_be}
          >     ~f_ref:%{f_ref_get}
          >     ~unsafe:
          >       T.%{name}%{submodule}.unsafe_get_%{data_name}%{le_or_be}
          |}
        ~setters:
          {%string_dedent|
          > let _test_set_%{data_name}%{le_or_be} : unit =
          >   Test_%{data_name}%{override_suffix}.test_%{wrapper_prefix}setter
          >     ~test_name:"%{name} %{index_name} set_%{data_name}%{le_or_be}%{exn_suffix}"
          >     ~f:
          >       (T.%{name}%{submodule}.get_%{data_name}%{le_or_be},
          >        T.%{name}%{submodule}.set_%{data_name}%{le_or_be}%{exn_suffix})
          >     ~f_ref:(%{f_ref_get}, %{f_ref_set})
          >     ~unsafe:
          >       (T.%{name}%{submodule}.unsafe_get_%{data_name}%{le_or_be},
          >        T.%{name}%{submodule}.unsafe_set_%{data_name}%{le_or_be})
          |}
    ;;

    let generate indices =
      List.iter Container.all ~f:(fun ({ ref_module_override; _ } as container) ->
        print_endline {|module _ = struct|};
        print_endline (per_container_setup ~container);
        List.iter indices ~f:(fun index ->
          print_endline {|module _ = struct|};
          print_endline (per_index_setup ~index ~container);
          List.iter Data.all ~f:(fun data ->
            let print_header ~ref_module_override =
              print_endline (per_data_setup ~ref_module_override ~container ~index ~data)
            in
            let test ~ref_module_override ~le_or_be ~labelled =
              print_endline
                (test_le_be
                   ~ref_module_override
                   ~le_or_be
                   ~labelled
                   ~container
                   ~index
                   ~data)
            in
            match data with
            | Float _ | Int { bits = "8"; _ } ->
              print_header ~ref_module_override:None;
              test ~ref_module_override:None ~le_or_be:{||} ~labelled:false
            | Int _ ->
              print_header ~ref_module_override;
              test ~ref_module_override:None ~le_or_be:{||} ~labelled:false;
              test ~ref_module_override ~le_or_be:{|_le|} ~labelled:true;
              test ~ref_module_override ~le_or_be:{|_be|} ~labelled:true);
          print_endline {|let () = print_endline (String.make 80 '=')|};
          print_endline {|end|});
        print_endline {|end|})
    ;;
  end

  let test indices = Test.generate indices
end

module Bigarray = struct
  type t =
    | Float16
    | Float32
    | Float64
    | Int8_signed
    | Int8_unsigned
    | Int16_signed
    | Int16_unsigned
    | Int32
    | Int64
    | Int
    | Nativeint
    | Complex32
    | Complex64
    | Char
  [@@deriving string ~capitalize:"snake_case", enumerate]

  (* show that we're not missing any [Bigarray] elements *)
  let _one_to_one : type a b. (a, b) Bigarray.kind -> t = function
    | Float16 -> Float16
    | Float32 -> Float32
    | Float64 -> Float64
    | Int8_signed -> Int8_signed
    | Int8_unsigned -> Int8_unsigned
    | Int16_signed -> Int16_signed
    | Int16_unsigned -> Int16_unsigned
    | Int32 -> Int32
    | Int64 -> Int64
    | Int -> Int
    | Nativeint -> Nativeint
    | Complex32 -> Complex32
    | Complex64 -> Complex64
    | Char -> Char
  ;;

  let bigarray_module t dim =
    let parent_module =
      match t with
      | Float32 ->
        (* We are not able to use the functions exposed in [Stdlib_stable.Float32_u]. They
           result in allocations because type-based specialization of primitives happens
           before flambda inlining. So we use [Stdlib_stable.Float32], which exposes the
           [Bigarray] operations as [external]s in the [mli], and re-do the unboxing
           ourselves. *)
        {|Float32.Bigarray|}
      | Float16
      | Float64
      | Int8_signed
      | Int8_unsigned
      | Int16_signed
      | Int16_unsigned
      | Int32
      | Int64
      | Int
      | Nativeint
      | Complex32
      | Complex64
      | Char -> {|Bigarray|}
    in
    {%string|%{parent_module}.Array%{dim#Int}|}
  ;;

  let rec bigarray_elt = function
    | Char -> bigarray_elt Int8_unsigned
    | t -> {%string|%{to_string t}_elt|}
  ;;

  let bigarray_elt_type = function
    | Float16 | Float32 | Float64 -> {|float|}
    | Int8_signed | Int8_unsigned | Int16_signed | Int16_unsigned | Int -> {|int|}
    | Complex32 | Complex64 -> {|Stdlib.Complex.t|}
    | (Int32 | Int64 | Nativeint | Char) as t -> to_string t
  ;;

  (* [Bigarray] says that [float32_elt] operates on [float]s, but we actually have the
     ability to operate on [float32]s directly *)
  let manipulated_elt_type = function
    | Float32 as t -> to_string t
    | ( Float16
      | Float64
      | Int8_signed
      | Int8_unsigned
      | Int16_signed
      | Int16_unsigned
      | Int32
      | Int64
      | Int
      | Nativeint
      | Complex32
      | Complex64
      | Char ) as t -> bigarray_elt_type t
  ;;

  let bigarray_type t dim =
    {%string_dedent|
    > (%{bigarray_elt_type t}, %{bigarray_elt t}, c_layout)
    >   Bigarray.Array%{dim#Int}.t
    |}
  ;;

  let type_sigil = function
    | Float64 -> Some "#"
    | Int32 | Int64 | Nativeint | Float32 -> Some "_u"
    | Float16
    | Int8_signed
    | Int8_unsigned
    | Int16_signed
    | Int16_unsigned
    | Int
    | Complex32
    | Complex64
    | Char -> None
  ;;

  let returned_type t =
    let type_sigil = type_sigil t |> Option.value ~default:{||} in
    {%string|%{manipulated_elt_type t}%{type_sigil}|}
  ;;

  let get_is_zero_alloc = function
    | Float16 | Complex32 | Complex64 -> false
    | Float32
    | Float64
    | Int8_signed
    | Int8_unsigned
    | Int16_signed
    | Int16_unsigned
    | Int32
    | Int64
    | Int
    | Nativeint
    | Char -> true
  ;;

  let box_and_unbox =
    let via_module stdlib t =
      let type_ = manipulated_elt_type t in
      let module_ = {%string|%{String.capitalize type_}_u|} in
      ( {%string|%{stdlib}%{module_}.to_%{type_}|}
      , {%string|%{stdlib}%{module_}.of_%{type_}|} )
    in
    function
    | (Float64 | Int32 | Int64 | Nativeint) as t ->
      Some (via_module {|Stdlib_upstream_compatible.|} t)
    | Float32 as t -> Some (via_module "" t)
    | Float16
    | Int8_signed
    | Int8_unsigned
    | Int16_signed
    | Int16_unsigned
    | Int
    | Complex32
    | Complex64
    | Char -> None
  ;;

  let all_for_idx ~(index : Index.t) =
    match index with
    | Tagged_int -> List.filter all ~f:(fun t -> Option.is_some (type_sigil t))
    | Unboxed _ -> all
  ;;

  let for_all_dims ~f = List.iter [ 1; 2; 3 ] ~f

  let generate what =
    let zero_alloc ats t =
      if get_is_zero_alloc t then {%string|[%{String.make ats '@'}zero_alloc]|} else {||}
    in
    Index.generate_per_index Index.all what ~f:(fun index ->
      for_all_dims ~f:(fun dim ->
        print_endline {%string|module Array%{dim#Int} %{module_start what}|};
        let ~index_name, ~index_to_int_exn, ~index_to_int_trunc, .. =
          Index.infos ~for_reference:false index
        in
        let conv ~unsafe =
          match index with
          | Tagged_int -> {||}
          | Unboxed _ when unsafe -> index_to_int_trunc
          | Unboxed _ -> index_to_int_exn
        in
        List.iter (all_for_idx ~index) ~f:(fun t ->
          let indices_type =
            List.init dim ~f:(fun _ -> index_name) |> String.concat ~sep:{| -> |}
          in
          let indices_pats_and_exprs ~unsafe =
            List.init dim ~f:(fun i ->
              let var_name = {%string|i%{i + 1#Int}|} in
              var_name, {%string|(%{conv ~unsafe} %{var_name})|})
            |> List.unzip
            |> Tuple2.map ~f:(String.concat ~sep:"\n")
          in
          let getter_arrow =
            {%string|%{bigarray_type t dim} -> %{indices_type} -> %{returned_type t}|}
          in
          let apply_box, rev_apply_unbox =
            match box_and_unbox t with
            | Some (boxer, unboxer) -> boxer, "|> " ^ unboxer
            | None -> "", ""
          in
          let bigarray_type = bigarray_type t dim in
          let bigarray_module = bigarray_module t dim in
          let getter ~unsafe =
            let ~unsafe_, .. = unsafe_strings ~unsafe in
            match what with
            | Intf ->
              print_endline
                {%string_dedent|
                > val %{unsafe_}get_%{to_string t} : %{getter_arrow}
                > %{zero_alloc 2 t}
                |}
            | Impl ->
              let indices_pats, indices_exprs = indices_pats_and_exprs ~unsafe in
              print_endline
                {%string_dedent|
                > let%{zero_alloc 1 t} %{unsafe_}get_%{to_string t}
                >   (t : %{bigarray_type})
                >   %{indices_pats}
                >   =
                >   %{bigarray_module}.%{unsafe_}get
                >     t
                >     %{indices_exprs}
                >   %{rev_apply_unbox}
                |}
          in
          let setter ~unsafe =
            let ~unsafe_, .. = unsafe_strings ~unsafe in
            match what with
            | Intf ->
              print_endline
                {%string_dedent|
                > val %{unsafe_}set_%{to_string t} : %{getter_arrow} -> unit
                > [@@zero_alloc]
                |}
            | Impl ->
              let indices_pats, indices_exprs = indices_pats_and_exprs ~unsafe in
              print_endline
                {%string_dedent|
                > let[@zero_alloc] %{unsafe_}set_%{to_string t}
                >   (t : %{bigarray_type})
                >   %{indices_pats}
                >   v
                >   =
                >   %{bigarray_module}.%{unsafe_}set
                >     t
                >     %{indices_exprs}
                >     (%{apply_box} v)
                |}
          in
          getter ~unsafe:true;
          getter ~unsafe:false;
          setter ~unsafe:true;
          setter ~unsafe:false);
        print_endline {|end|}))
  ;;

  let test indices =
    {%string_dedent|
    > let run_tests ~flambda2 =
    >   let module Arg = struct
    >     let flambda2 = flambda2
    >   end
    >   in
    >   let open Unboxed_indexing.Bigarray in
    |}
    |> print_endline;
    List.iter indices ~f:(fun index ->
      let ~index_module, ~index_kind, ~index_name, .. =
        Index.infos ~for_reference:false index
      in
      let submodule =
        match index with
        | Tagged_int -> {||}
        | Unboxed { type_name; _ } -> {%string|Indexed_by_%{type_name}.|}
      in
      {%string_dedent|
      > let module Test = Make_bigarray_indexing_tests[@kind %{index_kind}]
      >   (struct
      >     include %{index_module}
      >
      >     let name = "%{index_name}"
      >    end)
      >   (Arg)
      > in
      |}
      |> print_endline;
      List.iter (all_for_idx ~index) ~f:(fun t ->
        for_all_dims ~f:(fun dim ->
          {%string_dedent|
          > Test.Test_%{to_string t}.Test%{dim#Int}.test
          >   ~zero_alloc:%{get_is_zero_alloc t#Bool}
          >   ~get:%{submodule}Array%{dim#Int}.get_%{to_string t}
          >   ~set:%{submodule}Array%{dim#Int}.set_%{to_string t}
          >   ~unsafe_get:%{submodule}Array%{dim#Int}.unsafe_get_%{to_string t}
          >   ~unsafe_set:%{submodule}Array%{dim#Int}.unsafe_set_%{to_string t}
          >   ();
          |}
          |> print_endline)));
    {%string_dedent|
    > let output = Expect_test_helpers_core.expect_test_output () in
    > try output |> Sexp.of_string_many |> Expectable.print with
    > | exn ->
    >   print_endline output;
    >   raise exn
    |}
    |> print_endline
  ;;
end

module Array = struct
  module T = struct
    type t =
      | Array
      | Iarray

    let to_string = function
      | Array -> {|array|}
      | Iarray -> {|iarray|}
    ;;
  end

  include T

  let infos = function
    | Array -> ~generate_setters:true, ~implicit_global_modality:true
    | Iarray -> ~generate_setters:false, ~implicit_global_modality:false
  ;;

  let generate what t =
    Index.generate_per_index Index.all what ~f:(fun index ->
      let ~index_name, ~index_sigil, .. = Index.infos ~for_reference:false index in
      let ~generate_setters, ~implicit_global_modality = infos t in
      let elt_local_opt = if implicit_global_modality then {||} else {|[@local_opt]|} in
      List.iter
        [ {||}, {|safe_|}; {|unsafe_|}, {|unsafe_|} ]
        ~f:(fun (ident_pre, external_pre) ->
          print_endline
            {%string_dedent|
            > external %{ident_pre}get
            >   : ('a : any mod separable).
            >   ('a %{t#T}[@local_opt]) -> %{index_name} -> ('a%{elt_local_opt})
            >   @@ portable
            >   = "%array_%{external_pre}get%{index_sigil}"
            > [@@layout_poly]
            |};
          if generate_setters
          then
            print_endline
              {%string_dedent|
              > external %{ident_pre}set
              >   : ('a : any mod separable).
              >   ('a %{t#T}[@local_opt])
              >   -> %{index_name}
              >   -> ('a%{elt_local_opt})
              >   -> unit
              >   @@ portable
              >   = "%array_%{external_pre}set%{index_sigil}"
              > [@@layout_poly]
              |}))
  ;;
end
