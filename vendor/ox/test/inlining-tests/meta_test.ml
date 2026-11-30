open! Base
open Stdio

let rec is_inlined_eta_expansion ~name (body : Ppxlib.expression) =
  match body with
  | [%expr exclave_ [%e? body]] -> is_inlined_eta_expansion ~name body
  | { pexp_desc =
        Pexp_apply
          ({ pexp_desc = Pexp_ident { txt = Ldot (_, fun_); _ }; pexp_attributes; _ }, _)
    ; _
    } ->
    String.equal name fun_
    && List.exists pexp_attributes ~f:(function
      | { attr_name = { txt = "inlined"; _ }; attr_payload = PStr []; _ } -> true
      | _ -> false)
  | _ -> false
;;

let test_one_file file =
  let file = In_channel.with_file file ~f:In_channel.input_all in
  let ast = Ocaml_parser.parse_structure file |> Or_error.ok_exn in
  let lines = String.split_lines file |> List.to_array in
  let good_structure_items = ref 0 in
  let checker =
    object
      inherit Ppxlib.Ast_traverse.iter as super

      (* extension/attribute payloads with expressions are technically structures, ignore
         them *)
      method! payload =
        function
        | PStr [%str [%e? _]] -> ()
        | payload -> super#payload payload

      method! structure_item stri =
        match stri.pstr_desc with
        | Pstr_modtype _ | Pstr_primitive _ | Pstr_type _ -> super#structure_item stri
        | Pstr_extension (({ txt = "template"; _ }, PStr str), _) -> super#structure str
        | Pstr_attribute { attr_name = { txt; _ }; _ }
          when String.is_prefix ~prefix:"mode" txt
               || String.is_prefix ~prefix:"kind" txt
               || String.is_prefix ~prefix:"alloc" txt -> ()
        | Pstr_module { pmb_expr = { pmod_desc = Pmod_structure str; _ }; _ } ->
          super#structure str
        | Pstr_value
            ( Nonrecursive
            , [ { pvb_pat = { ppat_desc = Ppat_var { txt = name; _ }; _ }
                ; pvb_expr = { pexp_desc = Pexp_function (_, _, Pfunction_body body); _ }
                ; _
                }
              ] )
          when is_inlined_eta_expansion ~name body -> Int.incr good_structure_items
        | _ ->
          let ln = stri.pstr_loc.loc_start.pos_lnum in
          print_endline {%string|%{ln#Int:3} %{lines.(ln - 1)}|};
          super#structure_item stri
    end
  in
  print_endline
    "############################################################\n### Exceptions:";
  checker#structure ast;
  Expect_test_helpers_base.require
    ~if_false_then_print_s:[%lazy_message "Could not find any good let bindings!"]
    (!good_structure_items > 0)
;;

let%expect_test "ptr" =
  test_one_file "ptr.ml";
  [%expect
    {|
    ############################################################
    ### Exceptions:
      1 open! Base
      2 open! Ox
    |}]
;;

let%expect_test "addr" =
  test_one_file "addr.ml";
  [%expect
    {|
    ############################################################
    ### Exceptions:
      1 open! Base
      2 open! Ox
    |}]
;;

let%expect_test "slice" =
  test_one_file "slice.ml";
  [%expect
    {|
    ############################################################
    ### Exceptions:
      1 open! Base
      2 open! Ox
     25 module Bigarray_kind = Slice.Bigarray_kind
    984   module Bigarray_kind = Slice.Isize.Bigarray_kind
    |}]
;;

let%expect_test "mem" =
  test_one_file "mem.ml";
  [%expect
    {|
    ############################################################
    ### Exceptions:
      1 open! Base
      2 open! Ox
     19 let null = Mem.null
    212   let data = Mem.As_bigstring.data
    213   let length = Mem.As_bigstring.length
    216 let memcmp = Mem.memcmp [@@alert "-renamed_cstring_functions"]
    217 let memcpy = Mem.memcpy [@@alert "-renamed_cstring_functions"]
    218 let memmove = Mem.memmove [@@alert "-renamed_cstring_functions"]
    219 let memset = Mem.memset [@@alert "-renamed_cstring_functions"]
    227   let null = Mem.Isize.null
    424     let data = Mem.Isize.As_bigstring.data
    425     let length = Mem.Isize.As_bigstring.length
    428   let memcmp = Mem.Isize.memcmp [@@alert "-renamed_cstring_functions"]
    429   let memcpy = Mem.Isize.memcpy [@@alert "-renamed_cstring_functions"]
    430   let memmove = Mem.Isize.memmove [@@alert "-renamed_cstring_functions"]
    431   let memset = Mem.Isize.memset [@@alert "-renamed_cstring_functions"]
    |}]
;;

let%expect_test "buf" =
  test_one_file "buf.ml";
  [%expect
    {|
    ############################################################
    ### Exceptions:
      1 open! Base
      2 open! Ox
    |}]
;;

let%expect_test "i8" =
  test_one_file "i8.ml";
  [%expect
    {|
    ############################################################
    ### Exceptions:
     13 let zero = Ox.I8.zero
     14 let one = Ox.I8.one
     15 let min_value = Ox.I8.min_value
     16 let max_value = Ox.I8.max_value
     17 let num_bits = Ox.I8.num_bits
     18 let minus_one = Ox.I8.minus_one
     25 let bswap x = (* No implementation for 8-bit integers *) x
     48   let bswap x = (* No implementation for 8-bit integers *) x
     61   let zero = Ox.I8.Wrapping.zero
     62   let one = Ox.I8.Wrapping.one
     63   let min_value = Ox.I8.Wrapping.min_value
     64   let max_value = Ox.I8.Wrapping.max_value
     65   let num_bits = Ox.I8.Wrapping.num_bits
     66   let minus_one = Ox.I8.Wrapping.minus_one
    109   let bswap x = (* No implementation for 8-bit integers *) x
    122   let zero = Ox.I8.Checked.zero
    123   let one = Ox.I8.Checked.one
    124   let min_value = Ox.I8.Checked.min_value
    125   let max_value = Ox.I8.Checked.max_value
    126   let num_bits = Ox.I8.Checked.num_bits
    127   let minus_one = Ox.I8.Checked.minus_one
    165 let quickcheck_generator = Ox.I8.quickcheck_generator
    166 let quickcheck_observer = Ox.I8.quickcheck_observer
    167 let quickcheck_shrinker = Ox.I8.quickcheck_shrinker
    |}]
;;

let%expect_test "u8" =
  test_one_file "u8.ml";
  [%expect
    {|
    ############################################################
    ### Exceptions:
     13 let zero = Ox.U8.zero
     14 let one = Ox.U8.one
     15 let min_value = Ox.U8.min_value
     16 let max_value = Ox.U8.max_value
     17 let num_bits = Ox.U8.num_bits
     23 let bswap x = (* No implementation for 8-bit integers *) x
     46   let bswap x = (* No implementation for 8-bit integers *) x
     58   let zero = Ox.U8.Wrapping.zero
     59   let one = Ox.U8.Wrapping.one
     60   let min_value = Ox.U8.Wrapping.min_value
     61   let max_value = Ox.U8.Wrapping.max_value
     62   let num_bits = Ox.U8.Wrapping.num_bits
    102   let bswap x = (* No implementation for 8-bit integers *) x
    114   let zero = Ox.U8.Checked.zero
    115   let one = Ox.U8.Checked.one
    116   let min_value = Ox.U8.Checked.min_value
    117   let max_value = Ox.U8.Checked.max_value
    118   let num_bits = Ox.U8.Checked.num_bits
    154 let quickcheck_generator = Ox.U8.quickcheck_generator
    155 let quickcheck_observer = Ox.U8.quickcheck_observer
    156 let quickcheck_shrinker = Ox.U8.quickcheck_shrinker
    |}]
;;

let%expect_test "i16" =
  test_one_file "i16.ml";
  [%expect
    {|
    ############################################################
    ### Exceptions:
     13 let zero = Ox.I16.zero
     14 let one = Ox.I16.one
     15 let min_value = Ox.I16.min_value
     16 let max_value = Ox.I16.max_value
     17 let num_bits = Ox.I16.num_bits
     18 let minus_one = Ox.I16.minus_one
     61   let zero = Ox.I16.Wrapping.zero
     62   let one = Ox.I16.Wrapping.one
     63   let min_value = Ox.I16.Wrapping.min_value
     64   let max_value = Ox.I16.Wrapping.max_value
     65   let num_bits = Ox.I16.Wrapping.num_bits
     66   let minus_one = Ox.I16.Wrapping.minus_one
    122   let zero = Ox.I16.Checked.zero
    123   let one = Ox.I16.Checked.one
    124   let min_value = Ox.I16.Checked.min_value
    125   let max_value = Ox.I16.Checked.max_value
    126   let num_bits = Ox.I16.Checked.num_bits
    127   let minus_one = Ox.I16.Checked.minus_one
    165 let quickcheck_generator = Ox.I16.quickcheck_generator
    166 let quickcheck_observer = Ox.I16.quickcheck_observer
    167 let quickcheck_shrinker = Ox.I16.quickcheck_shrinker
    |}]
;;

let%expect_test "u16" =
  test_one_file "u16.ml";
  [%expect
    {|
    ############################################################
    ### Exceptions:
     13 let zero = Ox.U16.zero
     14 let one = Ox.U16.one
     15 let min_value = Ox.U16.min_value
     16 let max_value = Ox.U16.max_value
     17 let num_bits = Ox.U16.num_bits
     58   let zero = Ox.U16.Wrapping.zero
     59   let one = Ox.U16.Wrapping.one
     60   let min_value = Ox.U16.Wrapping.min_value
     61   let max_value = Ox.U16.Wrapping.max_value
     62   let num_bits = Ox.U16.Wrapping.num_bits
    114   let zero = Ox.U16.Checked.zero
    115   let one = Ox.U16.Checked.one
    116   let min_value = Ox.U16.Checked.min_value
    117   let max_value = Ox.U16.Checked.max_value
    118   let num_bits = Ox.U16.Checked.num_bits
    154 let quickcheck_generator = Ox.U16.quickcheck_generator
    155 let quickcheck_observer = Ox.U16.quickcheck_observer
    156 let quickcheck_shrinker = Ox.U16.quickcheck_shrinker
    |}]
;;
