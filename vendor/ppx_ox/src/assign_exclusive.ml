open! Import

type rhs =
  | Skip
  | Expr of expression
  | Record of record

and record =
  { closed : (closed_flag, location) Result.t
  ; fields : (longident_loc * rhs) list
  ; loc : location
  }

type parsed =
  { lhs : expression
  ; record : (record, location) Result.t
  }

let map_snd l ~f = List.map l ~f:(fun (fst, snd) -> fst, f snd)
let supported = Assign.supported

let exclusive =
  Attribute.declare
    "ppx_ox.exclusive"
    Attribute.Context.expression
    Ast_pattern.(pstr nil)
    ()
;;

let rec match_fields_exn ~loc ~base ~match_triggers fields =
  let closed =
    match base with
    | None -> Ok Closed
    | Some [%expr _] -> Ok Open
    | Some base -> Error base.pexp_loc
  in
  let fields =
    map_snd fields ~f:(function
      | [%expr _] -> Skip
      | { pexp_desc = Pexp_record_unboxed_product (fields, base); pexp_loc = loc; _ } ->
        Record (match_fields_exn ~loc ~base ~match_triggers fields)
      | expr -> Expr (match_triggers expr))
  in
  { closed; fields; loc }
;;

let match_ ~match_all ~match_triggers = function
  | [%expr [%e? lhs] := [%e? { pexp_loc = loc; pexp_desc; _ } as rhs]]
    when Attribute.has_flag exclusive rhs ->
    let lhs = match_all lhs in
    (match pexp_desc with
     | Pexp_record_unboxed_product (fields, base) ->
       Some { lhs; record = Ok (match_fields_exn ~loc ~base ~match_triggers fields) }
     | _ -> Some { lhs; record = Error loc })
  | _ -> None
;;

let rec pattern = function
  | { closed = Error loc; fields = _; loc = _ } ->
    ppat_extension
      ~loc
      (Location.error_extensionf
         ~loc
         "%s"
         "ppx_ox: [@exclusive] record updates require [_ with ...]")
  | { closed = Ok closed; fields; loc } ->
    ppat_record_unboxed_product
      ~loc
      (map_snd fields ~f:(function
        | Skip | Expr _ -> [%pat? _]
        | Record record -> pattern record))
      closed
;;

let rec writes path { fields; loc; closed = _ } =
  List.concat_map fields ~f:(fun (label, rhs) ->
    let path = Uaccess_unboxed_field label :: path in
    match rhs with
    | Skip -> []
    | Expr expr -> [ List.rev path, expr, loc ]
    | Record record -> writes path record)
;;

let transform ~loc ~path:_ instance = function
  | { record = Error loc; lhs = _ } ->
    pexp_extension
      ~loc
      (Location.error_extensionf
         ~loc
         "%s"
         "ppx_ox: [@exclusive] requires an unboxed record literal")
  | { record = Ok record; lhs } ->
    bind_in ~loc ~prefix:"ppx_ox_assign" lhs (fun lhs ->
      wrap_exhaustiveness_check
        ~loc
        ~matched_ty:(Instance.runtime_type instance)
        (* Unlike an ordinary record pattern, this stands for a record construction:
           missing fields must be errors even if the caller has disabled warning 9. *)
        [%pat? ([%p pattern record] [@ocaml.warning "+9"] [@ocaml.warnerror "+9"])]
        lhs
        (writes [] record
         |> List.map ~f:(fun (path, rhs, loc) ->
           let field_ptr = Deepen.deepen ~loc instance lhs path in
           Assign.set ~loc instance field_ptr rhs)
         |> esequence ~loc))
;;
