open! Import

let trigger_extensions : (module Extension) list =
  [ (module Assign_exclusive); (module Assign); (module Read) ]
;;

let all_extensions =
  trigger_extensions
  @ [ (module Of_box)
    ; (module Of_idx)
    ; (module Deepen)
    ; (module Destruct_product.Unboxed)
    ; (module Destruct_product.Boxed)
    ]
;;

let error_extension ~loc msg =
  Astlib.Location.Error.make ~sub:[] { txt = Printf.sprintf "ppx_ox: %s" msg; loc }
  |> Ppxlib_ast.Location_error.to_extension
  |> pexp_extension ~loc
;;

let unrecognized_payload_message =
  "unrecognized payload\n\n\
   Recognized payload shapes:\n\
   - [[%ptr (e : T.t)]] to get a [ptr] from [e] via [T.boxed ()]\n\
   - [[%ptr e.a.#b.#c]] to get a [ptr] into an [e] via the index [(.a.#b.#c)]; there can \
   be arbitrarily many (including 0) unboxed components, and the boxed component can \
   also have the form [.(i)] (representing an array block index)\n\
   - [[%ptr x.#a.#b]] to deepen the [ptr] [x] by the index [(.#a.#b)]\n\
   - [[%ptr x := y]] to set the memory at [x] to [y]\n\
   - [[%ptr x := y; z := w]] to perform a sequence of sets\n\
   - [[%ptr !x]] to read the memory at [x]\n\
   - [let%ptr #{ x } = y in z] to destruct a [ptr] [y] into ptr to its fields [x] etc. \
   Can be used recursively (i.e. [x] may contain yet more unboxed record patterns).\n\
   - [let%ptr { x } = y in z] to destruct a boxed record [y] into ptrs into its fields \
   [x] etc. Sub-patterns may contain unboxed record patterns, which deepen the \
   corresponding ptr."
;;

let match_
  (extensions : (module Extension) list)
  ~instance
  ~match_all
  ~match_triggers
  ~loc
  ~path
  expr
  =
  List.find_map extensions ~f:(fun (module Extension) ->
    match
      Extension.supported instance, Extension.match_ ~match_all ~match_triggers expr
    with
    | Yes, Some matched -> Some (Extension.transform instance ~loc ~path matched)
    | No_because reason, Some _ ->
      (* If the payload parses but we reject the instance, produce an error *)
      Some (error_extension ~loc:expr.pexp_loc reason)
    | (Yes | No_because _), None ->
      (* If the payload does not parse, try the next one, even if we rejected the
         instance. If the payload didn't match the expected shape, changing to a different
         instance won't help. *)
      None)
;;

let transform ~instance ~loc ~path expr =
  let match_all ~match_triggers =
    let rec impl expr =
      let match_all expr = expr |> impl |> Option.value ~default:expr in
      match_ ~instance all_extensions ~match_all ~match_triggers ~loc ~path expr
    in
    impl
  in
  let map =
    object (self)
      inherit Ast_traverse.map as super
      method! extension ext = ext

      method! expression expr =
        let match_triggers = self#expression in
        let match_all expr =
          match_all ~match_triggers expr |> Option.value ~default:expr
        in
        match
          match_ trigger_extensions ~instance ~match_all ~match_triggers ~loc ~path expr
        with
        | Some expr -> expr
        | None -> super#expression expr
    end
  in
  match_all ~match_triggers:map#expression expr
;;

let extensions =
  List.map Instance.all ~f:(fun instance ->
    Extension.declare
      (Instance.extension_name ~explicit:true instance)
      Extension.Context.expression
      Ast_pattern.(single_expr_payload (pexp_loc __ (esequence __)))
      (fun ~loc:_ ~path payload_loc exprs ->
        (* prefer the payload's location to the extension point's *)
        let loc = payload_loc in
        exprs
        |> List.map ~f:(fun expr ->
          match transform ~instance ~loc ~path expr with
          | Some expr -> expr
          | None -> error_extension ~loc:expr.pexp_loc unrecognized_payload_message)
        |> esequence ~loc
        |> Ppx_helpers.ghoster#expression))
;;

let () = Ppxlib.Driver.register_transformation "ox" ~extensions
