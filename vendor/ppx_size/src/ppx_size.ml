open! Ppxlib
open! Stdppx
open Ast_builder.Default

let sized_of_type_name ~type_name =
  let type_name, mangling = Ppx_helpers.demangle_template type_name in
  let val_name =
    match type_name with
    | "t" -> "sized"
    | "t_u" -> "sized_u"
    | _ -> "sized_" ^ type_name
  in
  val_name ^ mangling
;;

let generate_signature_item ~loc ~sized_name ~type_constr ~params =
  let param_names_and_jkinds =
    List.map params ~f:Ppxlib_jane.get_type_param_name_and_jkind_of_core_type
  in
  let sized_t =
    Ppxlib_jane.Ast_builder.Default.ptyp_poly
      ~loc
      param_names_and_jkinds
      [%type: unit -> [%t type_constr] Ppx_size_lib.Sized.t]
  in
  psig_value
    ~loc
    (value_description ~loc ~name:(Loc.make ~loc sized_name) ~type_:sized_t ~prim:[])
;;

let generate_structure_item ~loc ~sized_name ~type_constr ~params:_ =
  [%stri
    let [%p pvar ~loc sized_name] =
      fun () -> Ppx_size_lib.Sized.create ([||] : [%t type_constr] Ppx_size_lib.array)
    ;;]
;;

let generate ~loc tds ~gen =
  List.concat_map tds ~f:(fun td ->
    let { ptype_name = { txt = type_name; _ }; ptype_params; _ } =
      name_type_params_in_td td
    in
    let params = List.map ptype_params ~f:(fun (ty, _) -> ty) in
    let sized_name = sized_of_type_name ~type_name in
    let type_constr = ptyp_constr ~loc (Loc.make ~loc (Lident type_name)) params in
    [ gen ~loc ~sized_name ~type_constr ~params ])
;;

let gen_type_decl ~gen =
  Deriving.Generator.make
    Deriving.Args.(empty +> flag "unboxed")
    (fun ~loc ~path:_ (_rf, tds) unboxed ->
      let tds = Ppx_helpers.with_implicit_unboxed_types ~loc ~unboxed tds in
      generate ~loc tds ~gen)
;;

let () =
  let str_type_decl = gen_type_decl ~gen:generate_structure_item in
  let sig_type_decl = gen_type_decl ~gen:generate_signature_item in
  Deriving.add "size" ~str_type_decl ~sig_type_decl |> Deriving.ignore
;;
