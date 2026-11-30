open! Base
open! Import

module Field = struct
  type 'type_ t =
    { type_ : 'type_
    ; name : string
    ; loc : location
    ; ocaml_name : string
    ; id : int
    ; sort_key : expression
    ; overrides : Overrides.t
    ; unwrap_option : bool
    }
end

module Constructor = struct
  type 'type_ t =
    { type_ : 'type_ option
    ; name : string
    ; ocaml_name : string
    ; id : int
    ; sort_key : expression
    ; loc : location
    ; overrides : Overrides.t
    ; argument_is_inline_record : bool
    }
end

type without_args' =
  | Stable of core_type
  | Record of
      { fields : without_args Field.t list
      ; inline : bool
      }
  | Variant of
      { constructors : without_args Constructor.t list
      ; polymorphic : bool
      }

and without_args = without_args' Located.t

type t =
  { without_args : without_args
  ; args : pattern list
  ; mode : Mode_attr.t
  ; portable : bool
  }

let efloat_of_int i = efloat (Float.to_string (Int.to_float i))

let rec of_core_type core_type ~(default_id_generation : Default_id_generation.t) ~mode =
  let loc = core_type.ptyp_loc in
  match core_type.ptyp_desc with
  | Ptyp_variant (constructors, closed_flag, labels) ->
    (match closed_flag with
     | Open -> Utils.unsupported ~loc "open polymorphic variants"
     | Closed -> ());
    if Option.is_some labels then Utils.unsupported ~loc "labeled polymorphic variants";
    let constructors =
      List.mapi constructors ~f:(fun default_sort_key constructor ->
        let module Attrs_for_type = Attrs.For_type in
        let module Attrs = Attrs.For_row_field in
        let overrides =
          Overrides.create (module Attrs) constructor ~loc:constructor.prf_loc ~mode
        in
        let sort_key =
          match Attribute.get Attrs.sort_key constructor with
          | Some x -> x
          | None -> efloat_of_int default_sort_key ~loc
        in
        let get_name label =
          Option.value (Attribute.get Attrs.name constructor) ~default:label.txt
        in
        let get_id name =
          match Attribute.get Attrs.id constructor with
          | Some id -> id
          | None ->
            (match default_id_generation with
             | Compact -> default_sort_key
             | Hash -> Trace_types_pearson_hash.hash name)
        in
        if Option.is_some (Attribute.get Attrs.option constructor)
        then Utils.unsupported ~loc "@option applied to a variant constructor";
        match constructor.prf_desc with
        | Rtag (label, _empty, []) ->
          let name = get_name label in
          let id = get_id name in
          { Constructor.type_ = None
          ; name
          ; loc = constructor.prf_loc
          ; id
          ; sort_key
          ; ocaml_name = label.txt
          ; overrides
          ; argument_is_inline_record = false
          }
        | Rtag (label, false, [ type_ ]) ->
          let name = get_name label in
          let id = get_id name in
          if Option.is_some (Attribute.get Attrs_for_type.option type_)
          then Utils.unsupported ~loc "@option applied to a variant constructor type";
          { Constructor.type_ = Some (of_core_type type_ ~default_id_generation ~mode)
          ; name
          ; ocaml_name = label.txt
          ; loc = constructor.prf_loc
          ; id
          ; sort_key
          ; overrides
          ; argument_is_inline_record = false
          }
        | Rtag (_, true, _) | Rtag (_, _, _ :: _ :: _) ->
          Utils.unsupported ~loc "& in polymorphic variants"
        | Rinherit _ -> Utils.unsupported ~loc "inheriting polymorphic variants")
    in
    { txt = Variant { constructors; polymorphic = true }; loc = core_type.ptyp_loc }
  | _ -> { txt = Stable core_type; loc = core_type.ptyp_loc }
;;

let fields label_declarations ~(default_id_generation : Default_id_generation.t) ~mode =
  let module Attrs = Attrs.For_label_declaration in
  List.mapi label_declarations ~f:(fun default_sort_key ld ->
    let sort_key =
      match Attribute.get Attrs.sort_key ld with
      | Some x -> x
      | None -> efloat_of_int default_sort_key ~loc:ld.pld_loc
    in
    let name = Option.value (Attribute.get Attrs.name ld) ~default:ld.pld_name.txt in
    let id =
      match Attribute.get Attrs.id ld with
      | Some id -> id
      | None ->
        (match default_id_generation with
         | Compact -> default_sort_key
         | Hash -> Trace_types_pearson_hash.hash name)
    in
    let overrides = Overrides.create (module Attrs) ld ~loc:ld.pld_loc ~mode in
    let unwrap_option = Option.is_some (Attribute.get Attrs.option ld) in
    { Field.type_ = of_core_type ld.pld_type ~default_id_generation ~mode
    ; name
    ; id
    ; sort_key
    ; ocaml_name = ld.pld_name.txt
    ; loc = ld.pld_loc
    ; overrides
    ; unwrap_option
    })
  |> (* Sort the fields in the order that they appear in the binary protocol. This speeds
        up deserialization since memory access pattern will be more predictable. This does
        not affect correctness since all fields are required to be serialized and
        deserialized. *)
  List.sort ~compare:(fun { id = id1; _ } { id = id2; _ } -> Int.compare id1 id2)
;;

let of_type_decl type_decl ~default_id_generation ~mode ~portable =
  let loc = type_decl.ptype_loc in
  let without_args =
    match type_decl.ptype_kind with
    | Ptype_abstract ->
      (match type_decl.ptype_manifest with
       | None -> Utils.unsupported ~loc "abstract types"
       | Some core_type ->
         if Option.is_some (Attribute.get Attrs.For_type.option core_type)
         then
           Utils.unsupported
             ~loc:core_type.ptyp_loc
             "@option applied to a non-nested abstract type";
         of_core_type core_type ~default_id_generation ~mode)
    | Ptype_record label_declarations ->
      let fields = fields label_declarations ~default_id_generation ~mode in
      { txt = Record { fields; inline = false }; loc }
    | Ptype_record_unboxed_product _ -> Utils.unsupported ~loc "unboxed record types"
    | Ptype_variant constructor_declarations ->
      let constructors =
        List.mapi constructor_declarations ~f:(fun default_sort_key cd ->
          let module Attrs_for_type = Attrs.For_type in
          let module Attrs = Attrs.For_constructor_declaration in
          let sort_key =
            match Attribute.get Attrs.sort_key cd with
            | Some x -> x
            | None -> efloat_of_int default_sort_key ~loc
          in
          let name =
            Option.value (Attribute.get Attrs.name cd) ~default:cd.pcd_name.txt
          in
          let id =
            match Attribute.get Attrs.id cd with
            | Some id -> id
            | None ->
              (match default_id_generation with
               | Compact -> default_sort_key
               | Hash -> Trace_types_pearson_hash.hash name)
          in
          let overrides = Overrides.create (module Attrs) cd ~loc:cd.pcd_loc ~mode in
          if Option.is_some cd.pcd_res then Utils.unsupported ~loc "GADTs";
          if Option.is_some (Attribute.get Attrs.option cd)
          then Utils.unsupported ~loc "@option applied to a variant constructor";
          { Constructor.name
          ; ocaml_name = cd.pcd_name.txt
          ; id
          ; sort_key
          ; overrides
          ; argument_is_inline_record =
              (match cd.pcd_args with
               | Pcstr_record _ -> true
               | _ -> false)
          ; type_ =
              (match cd.pcd_args with
               | Pcstr_tuple [] -> None
               | Pcstr_tuple [ arg ] ->
                 let type_ = Ppxlib_jane.Shim.Pcstr_tuple_arg.to_core_type arg in
                 if Option.is_some (Attribute.get Attrs_for_type.option type_)
                 then
                   Utils.unsupported ~loc "@option applied to a variant constructor type";
                 Some (of_core_type type_ ~default_id_generation ~mode)
               | Pcstr_tuple _ -> Utils.unsupported ~loc "constructors with >1 argument"
               | Pcstr_record label_declarations ->
                 let fields = fields label_declarations ~default_id_generation ~mode in
                 Some { txt = Record { fields; inline = true }; loc })
          ; loc = cd.pcd_loc
          })
      in
      { txt = Variant { constructors; polymorphic = false }; loc }
    | Ptype_open -> Utils.unsupported ~loc "open types"
  in
  let args =
    List.map type_decl.ptype_params ~f:(fun ((tp, _) as x) ->
      let name = "_" ^ (get_type_param_name x).txt in
      let loc = tp.ptyp_loc in
      pvar ~loc name)
  in
  { without_args : without_args; args; mode; portable }
;;

let disallow_option ~unwrap_option loc node_name =
  if unwrap_option
  then
    Assert_false.bug
      ~__LOC__:loc
      ("ppx_trace_types tried to produce a serializer/deserializer for "
       ^ node_name
       ^ " with the @option attribute, which should not have been allowed when \
          processing the type declaration")
;;

let rec serializer { txt = t; loc } ~unwrap_option ~mode ~portable ~preamble_queue =
  match t with
  | Stable type_ ->
    let expr, ~preamble =
      Stable_type.conversion
        type_
        ~unwrap_option
        ~which_conversion:Serializer
        ~mode
        ~portable
    in
    Queue.enqueue preamble_queue preamble;
    expr
  | Record { fields; inline } ->
    disallow_option ~unwrap_option Stdlib.__LOC__ "a record type declaration";
    let field_serializers =
      List.map
        fields
        ~f:
          (fun
            { name; id; sort_key; type_; ocaml_name = _; loc; overrides; unwrap_option }
          ->
          let stable_serializer =
            Overrides.Serializer.to_conversion
              overrides.serializer
              ~default_conversion:
                (serializer type_ ~unwrap_option ~mode ~portable ~preamble_queue)
              ~loc
              ~mode
          in
          [%expr
            [%e Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Serializer.move_down]]
              [%e stable_serializer]
              ~key:
                (Ppx_trace_types_runtime.Key.create_exn
                   ~id:[%e eint id ~loc]
                   ~name:[%e estring name ~loc]
                   ())
              ~key_kind:{ kind = Not_a_variant; sort_key = [%e sort_key] }])
    in
    let patterns =
      List.map fields ~f:(fun { ocaml_name; _ } ->
        let pats =
          List.map fields ~f:(fun { ocaml_name = ocaml_name'; loc; _ } ->
            let longident = Loc.make (Lident ocaml_name') ~loc in
            if String.( = ) ocaml_name ocaml_name'
            then longident, [%pat? x]
            else longident, [%pat? _])
        in
        if inline
        then ppat_tuple ~loc (List.map pats ~f:snd)
        else ppat_record ~loc pats Closed)
    in
    let serializers =
      List.map2_exn patterns field_serializers ~f:(fun pattern serializer ->
        [%expr
          [%e Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Serializer.lift]]
            [%e serializer]
            ~f:(fun [%p pattern] -> x)])
    in
    [%expr
      [%e Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Serializer.all]]
        [%e elist serializers ~loc]
        ~deserialization_requirement:All_must_be_deserialized
        ~deserialization_requirement_for_current_deserializers:
          (`Other All_must_be_deserialized)]
  | Variant { constructors; polymorphic } ->
    disallow_option ~unwrap_option Stdlib.__LOC__ "a variant type declaration";
    let constructor_serializers =
      List.map
        constructors
        ~f:
          (fun
            { name
            ; type_
            ; loc
            ; id
            ; sort_key
            ; ocaml_name = _
            ; overrides
            ; argument_is_inline_record
            }
          ->
          let stable_serializer =
            let default_serializer =
              match type_ with
              | Some type_ ->
                serializer type_ ~unwrap_option:false ~mode ~preamble_queue ~portable
              | None ->
                let loc = { loc with loc_ghost = true } in
                [%expr Ppx_trace_types_runtime.Unit.serializer]
            in
            Overrides.Serializer.to_conversion
              overrides.serializer
              ~default_conversion:default_serializer
              ~loc
              ~mode
          in
          let key_kind =
            [%expr
              { Ppx_trace_types_runtime.Key_kind.kind =
                  Variant
                    { argument_is_inline_record =
                        [%e ebool argument_is_inline_record ~loc]
                    }
              ; sort_key = [%e sort_key]
              }]
          in
          [%expr
            [%e Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Serializer.move_down]]
              [%e stable_serializer]
              ~key_kind:[%e key_kind]
              ~key:
                (Ppx_trace_types_runtime.Key.create_exn
                   ~id:[%e eint id ~loc]
                   ~name:[%e estring name ~loc]
                   ())])
    in
    (* Serialize the type as a tree of [Serializer.either]s. *)
    let either_layout_serializer =
      match
        Utils.reduce constructor_serializers ~f:(fun left right ->
          [%expr
            [%e Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Serializer.either]]
              [%e left]
              [%e right]])
      with
      | None -> Utils.unsupported ~loc "variant types with no constructors"
      | Some serializer -> serializer
    in
    (* In the eventual [Serializer.lift either_layout_serializer ~f],
       [cases_without_either] will provide the cases that make up [f], although the
       right-hand sides of these cases is not wrapped in the appropriate [Either.t]s yet. *)
    let cases_without_either =
      List.map
        constructors
        ~f:
          (fun
            { ocaml_name
            ; name = _
            ; type_
            ; loc
            ; overrides = _
            ; id = _
            ; sort_key = _
            ; argument_is_inline_record = _
            }
          ->
          let construct_from pat_opt =
            if polymorphic
            then ppat_variant ~loc ocaml_name pat_opt
            else ppat_construct ~loc (Loc.make (Lident ocaml_name) ~loc) pat_opt
          in
          match type_ with
          | None -> { pc_lhs = construct_from None; pc_guard = None; pc_rhs = [%expr ()] }
          | Some { txt = Record { fields; inline = true }; loc } ->
            let pat =
              ppat_record
                ~loc
                (List.map fields ~f:(fun { ocaml_name; _ } ->
                   { txt = Lident ocaml_name; loc }, pvar ocaml_name ~loc))
                Closed
            in
            let exp =
              pexp_tuple
                ~loc
                (List.map fields ~f:(fun { ocaml_name; _ } -> evar ocaml_name ~loc))
            in
            { pc_lhs = construct_from (Some pat); pc_guard = None; pc_rhs = exp }
          | Some _ ->
            { pc_lhs = construct_from (Some [%pat? x])
            ; pc_guard = None
            ; pc_rhs = [%expr x]
            })
    in
    (* This wraps the rhs's of the [cases_without_either] in the appropriate [Either.t]
       [patterns] *)
    let rhs's_with_either =
      List.map cases_without_either ~f:(fun case -> case.pc_rhs) |> Utils.to_either
    in
    let cases =
      List.map2_exn cases_without_either rhs's_with_either ~f:(fun case rhs ->
        { case with pc_rhs = rhs })
    in
    let f = pexp_function_cases cases ~loc in
    [%expr
      [%e Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Serializer.lift]]
        [%e either_layout_serializer]
        ~f:[%e f]]
;;

let rec deserializer { txt = t; loc } ~unwrap_option ~mode ~portable ~preamble_queue =
  match t with
  | Stable type_ ->
    let expr, ~preamble =
      Stable_type.conversion
        type_
        ~unwrap_option
        ~which_conversion:Deserializer
        ~mode
        ~portable
    in
    Queue.enqueue preamble_queue preamble;
    expr
  | Record { fields; inline } ->
    disallow_option ~unwrap_option Stdlib.__LOC__ "a record type declaration";
    let ocaml_names_and_field_deserializers_and_locs =
      List.map
        fields
        ~f:
          (fun
            { name; type_; id; sort_key; ocaml_name; loc; overrides; unwrap_option } ->
          let stable_deserializer =
            Overrides.Deserializer.to_conversion
              overrides.deserializer
              ~default_conversion:
                (deserializer type_ ~unwrap_option ~mode ~portable ~preamble_queue)
              ~loc
              ~mode
          in
          ( ocaml_name
          , [%expr
              [%e
                Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Deserializer.move_down]]
                [%e stable_deserializer]
                ~key:
                  (Ppx_trace_types_runtime.Key.create_exn
                     ~id:[%e eint id ~loc]
                     ~name:[%e estring name ~loc]
                     ())
                ~key_kind:{ kind = Not_a_variant; sort_key = [%e sort_key] }]
          , loc ))
    in
    let pair_pattern, pair_deserializer =
      match ocaml_names_and_field_deserializers_and_locs with
      | [] -> Utils.unsupported ~loc "record types with no fields"
      | (ocaml_name, field_deserializer, loc) :: tl ->
        let to_pat name = pvar name ~loc in
        List.fold
          tl
          ~init:(to_pat ocaml_name, field_deserializer)
          ~f:(fun (acc_pattern, acc_deserializer) (ocaml_name, field_deserializer, loc) ->
            let pattern = [%pat? [%p acc_pattern], [%p to_pat ocaml_name]] in
            let deserializer =
              [%expr
                [%e Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Deserializer.both]]
                  [%e acc_deserializer]
                  [%e field_deserializer]]
            in
            pattern, deserializer)
    in
    let expression =
      let exps =
        List.map fields ~f:(fun { ocaml_name; _ } ->
          Loc.make (Lident ocaml_name) ~loc, evar ocaml_name ~loc)
      in
      if inline
      then pexp_tuple ~loc (List.map exps ~f:snd)
      else pexp_record ~loc exps None
    in
    [%expr
      [%e Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Deserializer.map]]
        [%e pair_deserializer]
        ~f:(fun [%p pair_pattern] -> [%e expression])]
  | Variant { constructors; polymorphic } ->
    disallow_option ~unwrap_option Stdlib.__LOC__ "a variant type declaration";
    let constructor_deserializers =
      List.map
        (* Reversing the list of constructors to produce a deserializer isn't fundamental;
           it's just to make the common workflow of adding constructors to the end of a
           variant type a bit nicer.

           If you start with a type

           {[
             type t =
               | Foo
               | Bar
             [@@deriving trace_types]
           ]}

           and then add a constructor at the end, together with a custom serializer to be
           able to talk to existing executablees:

           {[
             type t =
               | Foo
               | Bar
               | Baz
               [@serializer
                 let open Trace_types.Serializer in
                 let open struct
                   type t = Bar [@@deriving trace_types]
                 end in
                 !^(lift serializer ~f:(fun () -> Bar))]
             [@@deriving trace_types]
           ]}

           Then it's better if the corresponding deserializer tries the constructors from
           bottom to top. In that way, [Baz] will roundtrip with the current executable
           (and the trace-types test ensuring that everything roundtrips will pass!).

           If the ppx didn't do this, we'd have to either add variants to the beginning of
           the type, or make a custom deserializer as well to be sure to try to
           deserialize [Baz] before [Bar], both of which are somewhat awkward/annoying. *)
        (List.rev constructors)
        ~f:
          (fun
            { type_
            ; name
            ; id
            ; sort_key
            ; overrides
            ; loc
            ; ocaml_name
            ; argument_is_inline_record
            }
          ->
          let stable_deserializer =
            let default_deserializer =
              match type_ with
              | Some type_ ->
                deserializer type_ ~unwrap_option:false ~mode ~portable ~preamble_queue
              | None ->
                let loc = { loc with loc_ghost = true } in
                [%expr Ppx_trace_types_runtime.Unit.deserializer]
            in
            Overrides.Deserializer.to_conversion
              overrides.deserializer
              ~default_conversion:default_deserializer
              ~loc
              ~mode
          in
          let key_kind =
            [%expr
              Ppx_trace_types_runtime.Key_kind.
                { kind =
                    Variant
                      { argument_is_inline_record =
                          [%e ebool argument_is_inline_record ~loc]
                      }
                ; sort_key = [%e sort_key]
                }]
          in
          let argument_deserializer =
            [%expr
              [%e
                Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Deserializer.move_down]]
                [%e stable_deserializer]
                ~key_kind:[%e key_kind]
                ~key:
                  (Ppx_trace_types_runtime.Key.create_exn
                     ~id:[%e eint id ~loc]
                     ~name:[%e estring name ~loc]
                     ())]
          in
          let f =
            let construct_from expr_opt =
              if polymorphic
              then pexp_variant ~loc ocaml_name expr_opt
              else pexp_construct ~loc (Loc.make (Lident ocaml_name) ~loc) expr_opt
            in
            match type_ with
            | None -> [%expr fun () -> [%e construct_from None]]
            | Some { txt = Record { fields; inline = true }; loc } ->
              let pat =
                ppat_tuple
                  ~loc
                  (List.map fields ~f:(fun { ocaml_name; _ } -> pvar ocaml_name ~loc))
              in
              let exp =
                pexp_record
                  ~loc
                  (List.map fields ~f:(fun { ocaml_name; _ } ->
                     { txt = Lident ocaml_name; loc }, evar ocaml_name ~loc))
                  None
              in
              [%expr fun [%p pat] -> [%e construct_from (Some exp)]]
            | Some _ -> [%expr fun x -> [%e construct_from (Some [%expr x])]]
          in
          [%expr
            [%e Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Deserializer.map]]
              [%e argument_deserializer]
              ~f:[%e f]])
    in
    [%expr
      [%e Mode_attr.wrap mode [%expr Ppx_trace_types_runtime.Deserializer.any]]
        [%e elist constructor_deserializers ~loc]]
;;

let conversion
  { without_args; args; mode; portable }
  ~(which_conversion : Which_conversion.t)
  =
  (* [serializer] and [deserializer] accumulate the result preamble in the queue. (The
     obvious alternative, threading the accumulated preamble through the recursive calls,
     is a bit invasive.)
  *)
  let preamble_queue = Queue.create () in
  let body =
    match which_conversion with
    | Serializer ->
      serializer without_args ~unwrap_option:false ~mode ~portable ~preamble_queue
    | Deserializer ->
      deserializer without_args ~unwrap_option:false ~mode ~portable ~preamble_queue
  in
  let preamble = Queue.to_list preamble_queue |> List.concat in
  eabstract ~loc:without_args.loc args body, ~preamble
;;
