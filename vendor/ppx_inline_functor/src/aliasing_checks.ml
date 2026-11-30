open! Base
open Ppxlib

let root_collector table =
  object
    inherit Ast_traverse.iter

    method! longident lid =
      lid
      |> Longident_util.root
      |> Option.iter ~f:(fun (root, _) -> Hash_set.add table root)
  end
;;

let collect_free_roots_in_params ({ params; _ } : _ Functor_definition.t) =
  let bound = Hash_set.create (module String) in
  List.map params ~f:(fun (~param_name, ~param_type, ..) ->
    let table = Hash_set.create (module String) in
    (root_collector table)#module_type param_type;
    let res = Hash_set.diff table bound in
    Hash_set.add bound param_name;
    res)
;;

let collect_free_roots
  ({ output = ~output_str, ~output_ty; params; _ } as functor_ : _ Functor_definition.t)
  =
  let table = Hash_set.create (module String) in
  let root_collector = root_collector table in
  root_collector#structure output_str;
  Option.iter output_ty ~f:root_collector#module_type;
  let table =
    let param_names =
      List.map params ~f:(fun (~param_name, ..) -> param_name)
      |> Hash_set.of_list (module String)
    in
    Hash_set.diff table param_names
  in
  collect_free_roots_in_params functor_
  |> List.iter ~f:(fun roots -> Hash_set.union_in_place ~src:roots ~dst:table);
  table
;;

let bound_application_shadows_free_variable
  (functors : _ Functor_definition.t list)
  (applications : Functor_application.t list)
  =
  let free_roots =
    let dst = Hash_set.create (module String) in
    functors
    |> List.map ~f:collect_free_roots
    |> List.iter ~f:(fun src -> Hash_set.union_in_place ~src ~dst);
    dst
  in
  match
    List.find applications ~f:(fun { bound_name; _ } ->
      Hash_set.mem free_roots bound_name)
  with
  | Some { bound_name; loc; _ } ->
    Error
      ( ~loc
      , Printf.sprintf
          "identifier [%s] conflicts with one captured by functors"
          bound_name )
  | None -> Ok ()
;;
