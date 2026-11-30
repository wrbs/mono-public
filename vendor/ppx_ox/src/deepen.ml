open! Import

type parsed = expression * unboxed_access list

let supported : Instance.t -> Supported.t =
  fun { ox_type = Ptr | Addr; ext = Ext | Gen; mut = Mut | Imm; modes = _; safety = _ } ->
  Yes
;;

let match_ =
  let rec match_loop ~match_triggers ~acc = function
    | { pexp_desc = Pexp_unboxed_field (e, ua); _ } ->
      match_loop ~match_triggers ~acc:(Uaccess_unboxed_field ua :: acc) e
    | e when not (List.is_empty acc) -> Some (match_triggers e, acc)
    | _ -> None
  in
  fun ~match_all:_ ~match_triggers exp -> match_loop ~match_triggers ~acc:[] exp
;;

let deepen ~loc ({ mut; _ } as instance : Instance.t) e uas =
  let mut_flag =
    match mut with
    | Mut -> Mutable_access
    | Imm -> Immutable_access
  in
  let idx_pat, idx_exp = Ppx_helpers.gen_var_pat_and_exp ~loc ~prefix:"ppx_ox_idx" () in
  let deepen =
    [%expr
      [%e Instance.runtime_function ~loc ~is_external:false instance "deepen"]
      [@zero_alloc assume]]
  in
  [%expr
    [%e deepen] [%e e] ~f:(stack_ fun [@inline] [%p idx_pat] ->
      [%e pexp_idx ~loc (Baccess_block (mut_flag, idx_exp)) uas])
    [@nontail]]
;;

let transform ~loc ~path:_ instance (e, uas) = deepen ~loc instance e uas
