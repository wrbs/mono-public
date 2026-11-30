open! Base
open! Import

let src_pos ~loc = [%expr [%src_pos]]

let rec conversion_inner
  core_type
  ~unwrap_option
  ~which_conversion
  ~mode
  ~portable
  (* We accumulate the result preamble in the queue provided by the caller instead of
     threading the returned value through the recursive calls.
  *)
  ~preamble_queue
  =
  (* Wrap recursive calls to [conversion_inner] to disallow [[@option]] with nested types. *)
  let conversion_inner core_type ~which_conversion =
    if Option.is_some (Attribute.get Attrs.For_type.option core_type)
    then
      Utils.unsupported
        ~loc:core_type.ptyp_loc
        "@option attribute applied to a nested type";
    conversion_inner
      core_type
      ~unwrap_option:false
      ~which_conversion
      ~mode
      ~portable
      ~preamble_queue
  in
  let loc = core_type.ptyp_loc in
  match core_type.ptyp_desc with
  | Ptyp_var (id, _) ->
    let name = "_" ^ id in
    pexp_ident ~loc { txt = Lident name; loc }
  | _ ->
    (match Attribute.get Attrs.For_type.stable core_type with
     | Some () ->
       if unwrap_option
       then
         Utils.unsupported
           "using both @stable and @option attributes for the same type"
           ~loc;
       [%expr
         let module M = struct
           type nonrec t = [%t core_type] [@@deriving bin_io, sexp]
         end
         in
         [%e Which_conversion.stable which_conversion ~loc ~mode] (module M)]
     | None ->
       (match Attribute.get Attrs.For_type.stable_constructor core_type with
        | None ->
          let of_type_name_and_params type_name params =
            let res =
              type_constr_conv
                ~loc
                type_name
                ~f:(fun type_name ->
                  Which_conversion.canonical_name which_conversion ~type_name)
                (List.map params ~f:(fun t -> conversion_inner t ~which_conversion))
            in
            match res.pexp_desc with
            | Pexp_apply (f, args) ->
              { res with pexp_desc = Pexp_apply (Mode_attr.wrap mode f, args) }
            | _ -> res
          in
          (match core_type.ptyp_desc, unwrap_option with
           | Ptyp_constr (type_name, [ param ]), true ->
             ((* Ensure that the [@option] attribute is applied only to valid types *)
              let type_matches str =
                Longident.compare type_name.txt (Longident.parse str) = 0
              in
              let allowed_option_types = [ "Option.t"; "Option.V1.t"; "option" ] in
              if not (List.exists allowed_option_types ~f:type_matches)
              then
                Utils.unsupported
                  ("@option attribute can only be applied to the following types: "
                   ^ String.concat allowed_option_types ~sep:", ")
                  ~loc);
             let inner_conversion = conversion_inner param ~which_conversion in
             [%expr
               [%e
                 Which_conversion.canonical_name_use
                   which_conversion
                   ~mode
                   ~type_name:
                     (Located.mk
                        ~loc:core_type.ptyp_loc
                        (Longident.parse "Trace_types.Drop_default.Option.t"))]
                 [%e inner_conversion]]
           | Ptyp_constr (type_name, params), false ->
             of_type_name_and_params type_name params
           | Ptyp_tuple [ (None, type1); (None, type2) ], false ->
             of_type_name_and_params
               (Located.mk ~loc (Longident.parse "Ppx_trace_types_runtime.Pair.t"))
               [ type1; type2 ]
           | Ptyp_constr (_, _), true ->
             Utils.unsupported "@option applied to a type with <>1 type parameters" ~loc
           | _, _ -> Utils.unsupported "this type" ~loc)
        | Some () ->
          if unwrap_option
          then
            Utils.unsupported
              "using both [@stable_constructor] and [@option] for the same type"
              ~loc;
          (match core_type.ptyp_desc with
           | Ptyp_constr (type_name, params) ->
             (match params with
              | [] ->
                Utils.unsupported "using [@stable_constructor] on an ordinary type" ~loc
              | [ type_ ] ->
                let expr = conversion_inner type_ ~which_conversion in
                let stable_with_one_parameter, ~preamble =
                  Which_conversion.stable_with_one_parameter
                    which_conversion
                    ~mode
                    ~portable
                    ~tick_a_type:
                      { core_type with
                        ptyp_desc =
                          Ptyp_constr
                            ( type_name
                            , [ { type_ with ptyp_desc = Ptyp_var ("a", None) } ] )
                      }
                    ~loc
                in
                Queue.enqueue preamble_queue preamble;
                [%expr
                  [%e stable_with_one_parameter]
                    ~here:[%e src_pos ~loc:type_name.loc]
                    [%e expr]]
              | [ type1; type2 ] ->
                let expr1 = conversion_inner type1 ~which_conversion in
                let expr2 = conversion_inner type2 ~which_conversion in
                let stable_with_two_parameters, ~preamble =
                  Which_conversion.stable_with_two_parameters
                    which_conversion
                    ~mode
                    ~portable
                    ~tick_a_tick_b_type:
                      { core_type with
                        ptyp_desc =
                          Ptyp_constr
                            ( type_name
                            , [ { type1 with ptyp_desc = Ptyp_var ("a", None) }
                              ; { type2 with ptyp_desc = Ptyp_var ("b", None) }
                              ] )
                      }
                    ~loc
                in
                Queue.enqueue preamble_queue preamble;
                [%expr
                  [%e stable_with_two_parameters]
                    ~here:[%e src_pos ~loc:type_name.loc]
                    [%e expr1]
                    [%e expr2]]
              | [ type1; type2; type3 ] ->
                let expr1 = conversion_inner type1 ~which_conversion in
                let expr2 = conversion_inner type2 ~which_conversion in
                let expr3 = conversion_inner type3 ~which_conversion in
                let stable_with_three_parameters, ~preamble =
                  Which_conversion.stable_with_three_parameters
                    which_conversion
                    ~mode
                    ~portable
                    ~tick_a_tick_b_tick_c_type:
                      { core_type with
                        ptyp_desc =
                          Ptyp_constr
                            ( type_name
                            , [ { type1 with ptyp_desc = Ptyp_var ("a", None) }
                              ; { type2 with ptyp_desc = Ptyp_var ("b", None) }
                              ; { type3 with ptyp_desc = Ptyp_var ("c", None) }
                              ] )
                      }
                    ~loc
                in
                Queue.enqueue preamble_queue preamble;
                [%expr
                  [%e stable_with_three_parameters]
                    ~here:[%e src_pos ~loc:type_name.loc]
                    [%e expr1]
                    [%e expr2]
                    [%e expr3]]
              | _ ->
                Utils.unsupported
                  ">3 type parameters (but this isn't fundamental; talk to trace types \
                   devs)"
                  ~loc)
           | _ -> Utils.unsupported "this type" ~loc)))
;;

let conversion core_type ~unwrap_option ~which_conversion ~mode ~portable =
  let unwrap_option =
    match
      unwrap_option, Option.is_some (Attribute.get Attrs.For_type.option core_type)
    with
    | false, false -> false
    | true, true ->
      Utils.unsupported
        ~loc:core_type.ptyp_loc
        "duplicate @option attribute applied to this type"
    | true, false | false, true -> true
  in
  let preamble_queue = Queue.create () in
  let expr =
    conversion_inner
      core_type
      ~unwrap_option
      ~which_conversion
      ~mode
      ~portable
      ~preamble_queue
  in
  expr, ~preamble:(Queue.to_list preamble_queue |> List.concat)
;;
