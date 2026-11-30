open Stdppx
open Ppxlib

type parsed_args = Args of (arg_label * expression) list

let generator_name_of_id _loc id =
  try Some (Longident.flatten_exn id |> String.concat ~sep:".") with
  | _ -> None
;;

let parse_arguments l = Args l

let deriving_attr_pattern () =
  (* The following code is copied from external/ppxlib/src/deriving.ml: *)
  Ast_pattern.(
    let generator_name () =
      map' (pexp_ident __) ~f:(fun loc f id -> f (generator_name_of_id loc id))
    in
    let generator () =
      map (generator_name ()) ~f:(fun f x -> f (x, Args []))
      ||| pack2 (pexp_apply (generator_name ()) (map1 (many __) ~f:parse_arguments))
    in
    let generators =
      pexp_tuple (many (generator ())) ||| map (generator ()) ~f:(fun f x -> f [ x ])
    in
    pstr (pstr_eval generators nil ^:: nil))
;;

(* End copy *)

module Extracted_attribute_details = struct
  (** A convenient subset of the information in an attribute *)
  type t =
    { name : string
    ; loc : Location.t
    ; generators : (string * parsed_args) list
    }
end

let rec consume (attributes : attributes)
  : (attributes * Extracted_attribute_details.t) option
  =
  match attributes with
  | [] -> None
  | { attr_name =
        { txt =
            ("deriving" | "deriving_inline" | "ppxlib.deriving" | "ppxlib.deriving_inline")
            as name
        ; _
        }
    ; attr_payload = payload
    ; attr_loc = loc
    ; _
    }
    :: attributes ->
    let generators =
      match Ast_pattern.parse_res (deriving_attr_pattern ()) loc payload Fn.id with
      | Error _ -> None
      | Ok generators ->
        (* [Some] only if every generator has a name. *)
        List.fold_right generators ~init:(Some []) ~f:(fun (name, args) acc ->
          match name, acc with
          | Some name, Some acc -> Some ((name, args) :: acc)
          | _ -> None)
    in
    (match generators with
     | Some generators -> Some (attributes, { name; loc; generators })
     | None -> consume attributes)
  | _ :: attributes -> consume attributes
;;

let to_attribute ({ name; loc; generators } : Extracted_attribute_details.t)
  : attribute option
  =
  let open (val Ast_builder.make loc) in
  let make_attribute expr =
    attribute ~name:{ loc; txt = name } ~payload:(PStr [ pstr_eval expr [] ])
  in
  match
    List.map generators ~f:(fun (name, Args args) ->
      let name = evar name in
      if List.is_empty args then name else pexp_apply name args)
  with
  | [] -> None
  | [ entry ] -> Some (make_attribute entry)
  | _ :: _ :: _ as entries -> Some (make_attribute (pexp_tuple entries))
;;

let rec remove_from_deriving_attributes attributes ~exclude =
  match consume attributes with
  | None -> attributes
  | Some (type_decl, { name; loc; generators }) ->
    let attributes = remove_from_deriving_attributes type_decl ~exclude in
    let generators =
      List.filter generators ~f:(fun (name, _args) -> not (String.equal name exclude))
    in
    let attribute = to_attribute { name; loc; generators } in
    (match attribute with
     | None -> attributes
     | Some attr -> attr :: attributes)
;;
