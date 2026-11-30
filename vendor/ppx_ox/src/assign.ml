open! Import

type parsed =
  { lhs : expression
  ; rhs : expression
  }

let supported : Instance.t -> Supported.t = function
  | { ox_type = Addr; ext = Ext | Gen; mut = Mut; safety = Safe | Unsafe; modes = _ }
  | { ox_type = Ptr; ext = Ext | Gen; mut = Mut; safety = Unsafe; modes = _ } -> Yes
  | { ox_type = Ptr; safety = Safe; _ } as instance ->
    let did_you_mean = { instance with safety = Unsafe } in
    No_because
      (Printf.sprintf
         "can't safely [set] an [Ox.ptr]; did you mean [[%%%s]]?"
         (Instance.extension_name ~explicit:false did_you_mean))
  | { mut = Imm; _ } as instance ->
    let did_you_mean = { instance with mut = Mut } in
    No_because
      (Printf.sprintf
         "can't [set] immutable data; did you mean [[%%%s]]?"
         (Instance.extension_name ~explicit:false did_you_mean))
;;

let match_ ~match_all ~match_triggers = function
  | [%expr [%e? lhs] := [%e? rhs]] ->
    Some { lhs = match_all lhs; rhs = match_triggers rhs }
  | _ -> None
;;

let set ~loc ({ Instance.ox_type; _ } as instance) lhs rhs =
  let runtime_fun =
    match ox_type with
    | Ptr -> "unsafe_set"
    | Addr -> "set"
  in
  (* [Ox] does not template the [set] functions: they take pointers [@ local write], which
     covers all supported modes *)
  let instance = { instance with modes = [] } in
  [%expr
    [%e Instance.runtime_function ~is_external:true ~loc instance runtime_fun]
      [%e lhs]
      [%e rhs]]
;;

let transform ~loc ~path:_ instance { lhs; rhs } = set ~loc instance lhs rhs
