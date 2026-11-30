open! Ppx_helpers.Base_lite
open Ppxlib
open Ast_builder.Default
include Common_intf.Definitions

module Template_modes = struct
  include Template_modes

  let of_mutability t ~(mut : Mutability.t) =
    match t with
    | Locality -> [ "global"; "local" ]
    | Visibility ->
      let common = [ "read_write"; "read"; "write" ] in
      (match mut with
       | Mut -> common
       | Imm -> "immutable" :: common)
  ;;

  let default = function
    | Locality -> "global"
    | Visibility -> "read_write"
  ;;

  let of_mode mode =
    List.find_map all ~f:(fun t ->
      if List.exists (of_mutability t ~mut:Imm) ~f:(String.equal mode)
      then Some t
      else None)
  ;;
end

module Instance = struct
  include Instance

  let all =
    let rec cartesian_product = function
      | [] -> [ [] ]
      | [] :: _ -> []
      | (hd :: tl) :: rest ->
        List.map ~f:(fun x -> hd :: x) (cartesian_product rest)
        @ cartesian_product (tl :: rest)
    in
    let ( let* ) l f = List.concat_map l ~f in
    let ( let+ ) l f = List.map l ~f in
    let* ox_type = Ox_type.all in
    let* ext = Externality.all in
    let* mut = Mutability.all in
    let* safety = Safety.all in
    let+ modes =
      (let+ axis = Template_modes.all in
       let+ mode = Template_modes.of_mutability axis ~mut in
       axis, mode)
      |> cartesian_product
    in
    { ox_type; ext; mut; modes; safety }
  ;;

  let mangle_modes ~loc modes =
    let modes = List.map modes ~f:snd in
    match
      (Ppx_template_expander.Mangle.suffix_for_manual_mangling
      [@alert "-for_specific_ppx_uses"])
        ~modes:
          ( Drop_axis_if_all_defaults
          , List.map modes ~f:(fun mode -> { txt = Mode mode; loc }) )
        ()
    with
    | Ok suffix -> suffix
    | Error (_ : Ppx_template_expander.Syntax_error.t) ->
      failwith
        (Printf.sprintf
           "ppx_ox internal error: failed to mangle modes [%s]"
           (String.concat ~sep:"," modes))
  ;;

  let runtime_ident ~loc { ox_type; ext; mut; modes; safety = _ } ident =
    let module_ =
      match ox_type with
      | Ptr -> "Ptr"
      | Addr -> "Addr"
    in
    let ext_dot =
      match ext with
      | Ext -> "Ext."
      | Gen -> ""
    in
    let imm_dot =
      match mut with
      | Mut -> ""
      | Imm -> "Imm."
    in
    Longident.parse
      ("Ppx_ox_runtime."
       ^ module_
       ^ "."
       ^ ext_dot
       ^ imm_dot
       ^ ident
       ^ mangle_modes ~loc modes)
  ;;

  let runtime_function ~loc ~is_external instance fun_ =
    let lident = runtime_ident ~loc instance fun_ in
    let expr = pexp_ident ~loc { txt = lident; loc } in
    if is_external then expr else [%expr [%e expr] [@inlined]]
  ;;

  let runtime_idx_external ~loc ({ mut; _ } : t) fun_ =
    let imm_dot =
      match mut with
      | Mut -> ""
      | Imm -> "Imm."
    in
    let lident = Longident.parse ("Ppx_ox_runtime.Idx." ^ imm_dot ^ fun_) in
    pexp_ident ~loc { txt = lident; loc }
  ;;

  let runtime_type ~loc instance param =
    let lident = runtime_ident ~loc { instance with modes = [] } "t" in
    ptyp_constr ~loc { txt = lident; loc } [ param ]
  ;;

  let extension_name ~explicit { ox_type; ext; mut; modes; safety } =
    let root_dot = if explicit then "ox@." else "" in
    let ox_type =
      match ox_type with
      | Ptr -> "ptr"
      | Addr -> "addr"
    in
    let dot_ext =
      match ext with
      | Gen -> ""
      | Ext -> ".ext"
    in
    let dot_imm =
      match mut with
      | Mut -> ""
      | Imm -> ".imm"
    in
    let dot_unsafe =
      match safety with
      | Safe -> ""
      | Unsafe -> ".unsafe"
    in
    root_dot
    ^ ox_type
    ^ dot_ext
    ^ dot_imm
    ^ dot_unsafe
    ^ mangle_modes ~loc:Location.none modes
  ;;

  let for_local_opt ({ modes; _ } as t) =
    { t with
      modes =
        List.filter modes ~f:(function
          | Template_modes.Locality, _ -> false
          | Visibility, _ -> true)
    }
  ;;
end

module Supported = struct
  include Supported

  let no_ext_into_ocaml_values (instance : Instance.t) =
    let did_you_mean = { instance with ext = Gen } in
    No_because
      (Printf.sprintf
         "can't take external pointers into OCaml values; did you mean [[%%%s]]?"
         (Instance.extension_name ~explicit:false did_you_mean))
  ;;
end

(* We check exhaustiveness by matching a value of the record type inside an uncalled
   thunk, so there is no runtime cost (in particular, no read through the pointer).

   We don't know the record type [a] in the ppx, but may need it for correct
   disambiguation of record fields. The witness relates [a] to [matched_ty], the type of
   the actual value in the program: [a] for boxed records, or e.g. [a Ptr.t]. *)
let wrap_exhaustiveness_check ~loc ~matched_ty pat bound_expr rest =
  let check_pat, _ =
    Ppx_helpers.gen_var_pat_and_exp ~loc ~prefix:"_ppx_ox_destruct_exhaustive_check" ()
  in
  let witness_pat, witness_exp =
    Ppx_helpers.gen_var_pat_and_exp ~loc ~prefix:"ppx_ox_destruct_exhaustive_witness" ()
  in
  [%expr
    let () =
      let [%p check_pat] =
        fun () ->
        (* Witness the equality between the matched-on type and the record type. *)
        let [%p witness_pat] =
          fun (type a : any)
            (_ : unit -> [%t matched_ty ~loc [%type: a]] @ immutable local)
            (_ : a -> unit) ->
          ()
        in
        [%e witness_exp]
          (fun () -> [%e bound_expr])
          (fun [%p pat] -> ())
        (* Disable unused variable warnings *)
        [@ocaml.warning "-26-27"] [@nontail]
      in
      ()
    in
    [%e rest]]
;;

let bind_in ~loc ?prefix binding rhs =
  let pat, exp = Ppx_helpers.gen_var_pat_and_exp ~loc ?prefix () in
  [%expr
    let [%p pat] = [%e binding] in
    [%e rhs exp]]
;;
