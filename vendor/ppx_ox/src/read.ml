open! Import

type parsed = expression

let supported : Instance.t -> Supported.t = function
  | { ox_type = Addr
    ; ext = Ext | Gen
    ; mut = Mut | Imm
    ; safety = Safe | Unsafe
    ; modes = _
    }
  | { ox_type = Ptr; ext = Ext | Gen; mut = Mut | Imm; safety = Unsafe; modes = _ } -> Yes
  | { ox_type = Ptr; safety = Safe; _ } as instance ->
    let did_you_mean = { instance with safety = Unsafe } in
    No_because
      (Printf.sprintf
         "can't safely [get] an [Ox.ptr]; did you mean [[%%%s]]?"
         (Instance.extension_name ~explicit:false did_you_mean))
;;

let match_ ~match_all ~match_triggers:_ = function
  | [%expr ![%e? e]] -> Some (match_all e)
  | _ -> None
;;

let transform ~loc ~path:_ ({ Instance.ox_type; _ } as instance) e =
  let runtime_fun =
    match ox_type with
    | Ptr -> "unsafe_get"
    | Addr -> "get"
  in
  let instance = Instance.for_local_opt instance in
  [%expr
    [%e Instance.runtime_function ~is_external:true ~loc instance runtime_fun] [%e e]]
;;
