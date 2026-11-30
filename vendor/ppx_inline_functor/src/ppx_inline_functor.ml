open! Base
open Ppxlib
open Ppxlib.Ast_builder.Default
open Result.Let_syntax

let split_on_first_none : 'a list -> f:('a -> 'b option) -> 'b list * 'a list =
  fun t ~f ->
  let rec split_map_loop t acc =
    match t with
    | [] -> List.rev acc, []
    | hd :: tl ->
      (match f hd with
       | Some hd -> split_map_loop tl (hd :: acc)
       | None -> List.rev acc, t)
  in
  split_map_loop t []
;;

let apply_functor
  ({ params; output = ~output_str, ~output_ty; _ } :
    (ident_parts:string list * arity:int) list Functor_definition.t)
  ({ bound_name; loc; application = ~args, .. } : Functor_application.t)
  =
  (* We bind all of the arguments to generated names so that we don't run into issues
     where a name of some late argument has been shadowed by the binding of an earlier
     parameter. *)
  let tmp_arg_name =
    let tmp_arg_basename = gen_symbol ~prefix:("Inline_functor_apply_" ^ bound_name) () in
    fun param_name -> tmp_arg_basename ^ "_" ^ param_name
  in
  (* Pull some of the boilerpate-y parts of AST node creation up here *)
  let module_binding name expr constr =
    let expr =
      match constr with
      | None -> expr
      | Some mty -> pmod_constraint ~loc expr mty
    in
    pstr_module ~loc (module_binding ~loc ~name:(Located.mk ~loc name) ~expr)
  in
  let type_declaration ~name ~params ~manifest =
    type_declaration
      ~loc
      ~name:(Located.mk ~loc name)
      ~params
      ~cstrs:[]
      ~kind:Ptype_abstract
      ~private_:Public
      ~manifest:(Some manifest)
  in
  let ptyp_constr ~name ~params = ptyp_constr ~loc (Located.mk ~loc name) params in
  let%map args =
    match List.zip params args with
    | Ok combined -> Ok combined
    | Unequal_lengths -> Error (~loc, "number of arguments in functor does not match")
  in
  let arg_bindings =
    List.map args ~f:(fun ((~param_name, ..), arg) ->
      module_binding (Some (tmp_arg_name param_name)) arg None)
    @ List.map args ~f:(fun ((~param_name, ~param_type, ~aux:threaded_types), _) ->
      let param_type =
        match threaded_types with
        | [] -> param_type
        | _ :: _ ->
          let ptyp_var = Ppxlib_jane.Ast_builder.Default.Latest.ptyp_var in
          pmty_with
            ~loc
            param_type
            (List.map threaded_types ~f:(fun (~ident_parts, ~arity) ->
               let param_var =
                 let param_var_basename = gen_symbol ~prefix:param_name () in
                 fun i -> param_var_basename ^ "_" ^ Int.to_string i
               in
               let any =
                 { pjka_loc = loc
                 ; pjka_desc = Pjk_abbreviation (Located.mk ~loc (Lident "any"))
                 }
               in
               Pwith_type
                 ( Located.mk ~loc (Longident_util.concat_exn ident_parts)
                 , type_declaration
                     ~name:(List.last_exn ident_parts)
                     ~params:
                       (List.init arity ~f:(fun i ->
                          ( ptyp_var ~loc (param_var i) (Some any)
                          , (NoVariance, NoInjectivity) )))
                     ~manifest:
                       (ptyp_constr
                          ~name:
                            (Longident_util.concat_exn
                               (tmp_arg_name param_name :: ident_parts))
                          ~params:
                            (List.init arity ~f:(fun i ->
                               ptyp_var ~loc (param_var i) None))) )))
      in
      let arg = pmod_ident ~loc (Located.mk ~loc (Lident (tmp_arg_name param_name))) in
      module_binding (Some param_name) arg (Some param_type))
  in
  [%stri
    include struct
      open struct
        include [%m pmod_structure ~loc arg_bindings]
      end

      [%%i module_binding (Some bound_name) (pmod_structure ~loc output_str) output_ty]
    end]
;;

let go_or_err ~safety_checks ~functors_visible ~loc str =
  (* Apply [ppx_template] if not already applied --- we need to inspect individual module
     bindings and also identifier names of functors, modules, types, etc., and these might
     be duplicated or mangled via [ppx_template]. *)
  let str =
    Ppx_template_expander.Monomorphize.(t#structure (Context.top ()) str)
    |> List.concat_map ~f:(function
      | { pstr_desc = Pstr_extension (({ txt = "template"; loc = _ }, PStr str), []); _ }
        -> str
      | stri -> [ stri ])
  in
  (* Strip out doc comment attributes *)
  let doc_comments, str =
    List.partition_map str ~f:(function
      | { pstr_desc = Pstr_attribute attr; pstr_loc; _ } as stri ->
        (match Ppx_helpers.Docs.of_attribute attr with
         | Some doc -> First (~loc:pstr_loc, doc)
         | None -> Second stri)
      | stri -> Second stri)
  in
  (* Error on content-bearing user-written doc comments, as they will otherwise be dropped *)
  let%bind () =
    List.fold_result doc_comments ~init:() ~f:(fun () (~loc, doc) ->
      match (doc : Ppx_helpers.Docs.t) with
      | Toggle | Inline ->
        (* [ppx_template] produces these, do not error *)
        Ok ()
      | Doc _ -> Error (~loc, "doc comments are not supported inside"))
  in
  (* Prefix must be all functor definitions *)
  let functors, rest = split_on_first_none str ~f:Functor_definition.parse_one in
  (* Suffix must be all functor applications *)
  let%bind applications =
    rest |> List.map ~f:Functor_application.parse_one |> Result.all
  in
  let%bind () =
    match safety_checks with
    | false -> Ok ()
    | true ->
      let _, functors = List.unzip functors in
      Aliasing_checks.bound_application_shadows_free_variable functors applications
  in
  (* Build table of functors by name *)
  let%bind functor_table =
    match
      functors
      |> List.map ~f:(fun (functor_name, functor_) ->
        functor_name, Functor_definition.collect_threaded_types functor_)
      |> Hashtbl.of_alist (module String)
    with
    | `Ok table -> Ok table
    | `Duplicate_key dup -> Error (~loc, "duplicate functor definitions: " ^ dup)
  in
  (* "Apply" all the functors *)
  let%bind applied =
    let used_functors = Hash_set.create (module String) in
    let%bind applied =
      applications
      |> List.map ~f:(fun ({ loc; application = ~applied_name, ..; _ } as application) ->
        let%bind functor_ =
          match Hashtbl.find functor_table applied_name with
          | Some functor_ -> Ok functor_
          | None ->
            Error
              ( ~loc
              , Printf.sprintf
                  "attempted to apply functor not defined from inside \
                   [[%%inline_functor]]: [%s]"
                  applied_name )
        in
        Hash_set.add used_functors applied_name;
        apply_functor functor_ application)
      |> Result.all
    in
    (* Report the first unused functor, in source order *)
    match
      List.find functors ~f:(fun (functor_name, _) ->
        not (Hash_set.mem used_functors functor_name))
    with
    | None -> Ok applied
    | Some (unused, { stri; _ }) ->
      Error
        ( ~loc:stri.pstr_loc
        , Printf.sprintf
            "all defined functors must be used in the same [[%%inline_functor]], but \
             [%s] is unused"
            unused )
  in
  (* Still generate the functors so that they get type-checked, but suppress the unused
     module and value warnings and strip out [[@inlined]] attributes *)
  let functors =
    if functors_visible
    then
      List.concat_map functors ~f:(fun (_, { stri; _ }) ->
        let loc = stri.pstr_loc in
        let inlined_stripper =
          object
            inherit Ast_traverse.map

            method! attributes attrs =
              List.filter attrs ~f:(function
                | { attr_name = { txt = "inlined"; loc = _ }
                  ; attr_payload = PStr ([%str] | [%str always])
                  ; attr_loc = _
                  } as attr ->
                  Attribute.mark_as_handled_manually attr;
                  false
                | _ -> true)
          end
        in
        let loc = { loc with loc_ghost = true } in
        let stri = inlined_stripper#structure_item stri in
        [%str
          open struct
            [@@@ocaml.warning "-32-60"]

            [%%i stri]
          end])
    else []
  in
  Ok (functors @ Ppx_helpers.ghoster#structure applied)
;;

let go ~safety_checks ~functors_visible ~loc ~path:_ str =
  match go_or_err ~safety_checks ~functors_visible ~loc str with
  | Ok str -> str
  | Error (~loc, err) ->
    (* Mark all attributes as used to allow the error to come through *)
    let explicitly_mark =
      object
        inherit Ast_traverse.iter as super

        method! attribute attr =
          Attribute.mark_as_handled_manually attr;
          super#attribute attr
      end
    in
    explicitly_mark#structure str;
    [ pstr_extension
        ~loc
        ( Located.mk ~loc "ocaml.error"
        , PStr [%str [%e estring ~loc ("[ppx_inline_functor] error: " ^ err)]] )
        []
    ]
;;

let () =
  Ppxlib.Driver.register_transformation
    "inline_functor"
    ~extensions:
      [ Extension.declare_inline
          "inline_functor"
          Structure_item
          Ast_pattern.(pstr __)
          (go ~safety_checks:true ~functors_visible:false)
      ; Extension.declare_inline
          "inline_functor.unsafe_unchecked_for_testing_only"
          Structure_item
          Ast_pattern.(pstr __)
          (go ~safety_checks:false ~functors_visible:true)
      ]
;;
