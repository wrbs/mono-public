open! Import

type parsed = expression * core_type

let supported : Instance.t -> Supported.t = function
  | { ext = Ext; _ } as instance -> Supported.no_ext_into_ocaml_values instance
  | { ox_type = Addr; safety = Safe; _ } ->
    No_because
      "[Addr.of_box] is unsupported because it would allow creating [addr]s of the wrong \
       mutability"
  | { ox_type = Addr; ext = Gen; mut = Mut | Imm; safety = Unsafe; modes = _ }
  | { ox_type = Ptr; ext = Gen; mut = Mut | Imm; safety = Safe | Unsafe; modes = _ } ->
    Yes
;;

let match_ ~match_all:_ ~match_triggers = function
  | [%expr ([%e? e] : [%t? t])] -> Some (match_triggers e, t)
  | _ -> None
;;

let transform ~loc ~path:_ ({ Instance.ox_type; _ } as instance) (e, t) =
  let ptr =
    [%expr
      [%e
        Instance.runtime_function
          ~loc
          ~is_external:false
          { instance with ox_type = Ptr }
          "of_box"]
        [%e Ppx_box_expander.boxed_witness t]
        [%e e]]
  in
  match ox_type with
  | Ptr -> ptr
  | Addr ->
    let instance = Instance.for_local_opt instance in
    [%expr
      [%e Instance.runtime_function ~loc ~is_external:true instance "unsafe_of_ptr"]
        [%e ptr]]
;;
