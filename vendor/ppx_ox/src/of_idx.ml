open! Import

type parsed =
  expression
  * [ `block_access of block_access | `array_idx of expression ]
  * unboxed_access list

let supported : Instance.t -> Supported.t = function
  | { ext = Ext; _ } as instance -> Supported.no_ext_into_ocaml_values instance
  | { ox_type = Ptr | Addr; ext = Gen; mut = Mut | Imm; _ } -> Yes
;;

let match_ ~match_all:_ ~match_triggers =
  let rec match_loop ~acc = function
    | [%expr [%e? arr].([%e? idx])] ->
      Some (match_triggers arr, `array_idx (match_triggers idx), acc)
    | { pexp_desc = Pexp_field (e, ba); _ } ->
      Some (match_triggers e, `block_access (Baccess_field ba), acc)
    | { pexp_desc = Pexp_unboxed_field (e, ua); _ } ->
      match_loop ~acc:(Uaccess_unboxed_field ua :: acc) e
    | _ -> None
  in
  fun exp -> match_loop ~acc:[] exp
;;

let of_idx ~loc instance e ba uas =
  [%expr
    [%e Instance.runtime_function ~loc ~is_external:false instance "of_idx"]
      [%e e]
      [%e pexp_idx ~loc ba uas]]
;;

let transform
  ~loc
  ~path:_
  ({ ox_type; mut; safety; _ } as instance : Instance.t)
  (e, ba, uas)
  =
  match ba with
  | `block_access ba -> of_idx ~loc instance e ba uas
  | `array_idx i ->
    let to_idx, array_len =
      match mut with
      | Mut -> "unsafe_of_array_index", [%expr Ppx_ox_runtime.array_length]
      | Imm -> "unsafe_of_iarray_index", [%expr Ppx_ox_runtime.iarray_length]
    in
    bind_in ~loc ~prefix:"ppx_ox_i" i (fun i ->
      bind_in ~loc ~prefix:"ppx_ox_array" e (fun e ->
        let arr_idx =
          [%expr
            [%e Instance.runtime_function ~loc ~is_external:false instance "of_idx"]
              [%e e]
              ([%e Instance.runtime_idx_external ~loc instance to_idx] [%e i])]
        in
        let unchecked =
          if List.is_empty uas then arr_idx else Deepen.deepen ~loc instance arr_idx uas
        in
        match ox_type, safety with
        | Ptr, (Safe | Unsafe)
        (* The [Ptr] API considers creating pointers to out-of-bounds memory safe, because
           reading pointers is in general unsafe *)
        | Addr, Unsafe -> unchecked
        | Addr, Safe ->
          [%expr
            Ppx_ox_runtime.check_bounds ~i:[%e i] ~len:([%e array_len] [%e e]);
            [%e unchecked]]))
;;
