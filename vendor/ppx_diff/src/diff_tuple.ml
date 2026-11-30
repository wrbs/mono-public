open Ppx_helpers.Base_lite
open Printf
open Ppxlib

(* For a (optionally labeled) tuple we use [Diffable.Tuples.TupleN.Diff] as the underlying
   diff type

   If the position is labeled, the diff parameter will be wrapped in [Labeled_element.t],
   carrying a phantom label type, so that positions with the same underlying type but
   different labels are distinguished by the type system. Unlabeled positions stay
   unwrapped.

   e.g.

   {[
     type t = x:int * string * z:int

     module Diff : sig
     type derived_on = t

       type t =
         ( ([ `x ], Diff_of_int.t) Labeled_element.t
           , Diff_of_string.t
           , ([ `z ], Diff_of_int.t) Labeled_element.t )
           Tuple3.Local.Diff.t
       [@@deriving sexp]
     end
   ]}
*)

module Which_function = struct
  type t =
    | Get
    | Apply_exn
    | Of_list_exn

  let expression t { Diff.Functions.get; apply_exn; of_list_exn } =
    match t with
    | Get -> get
    | Apply_exn -> apply_exn
    | Of_list_exn -> of_list_exn
  ;;

  let name = function
    | Get -> Function_name.get
    | Apply_exn -> Function_name.apply_exn
    | Of_list_exn -> Function_name.of_list_exn
  ;;

  let prefix t = name t |> Function_name.to_string |> Prefix.of_string
end

module Entry : sig
  (* Helper type representing one entry in a tuple *)
  type t =
    { i : int
    ; label : string option
    ; type_ : How_to_diff.t Type_kind.core
    ; diff : Core_diff.t
    }

  val create
    :  How_to_diff.t Type_kind.tuple_element
    -> pos:int
    -> create_core:Core_diff.Create.t
    -> t

  (* [Labeled_element.t] if the element is labeled, e.g.
     [([`x], Diff_of_int.t) Labeled_element.t], otherwise just [Diff_of_int.t] if not
     labeled. *)
  val diff_param : t -> unit Type_kind.core

  (* The name of a helper function for this entry, useful if we need to predefine the
     helper functions to avoid allocations later (we do this if the tuple is labeled) *)
  val predefined_fn_name : t -> Which_function.t -> string

  (* The implementation of the function for this entry *)
  val function_ : t -> Which_function.t -> builder:Builder.t -> expression

  (* e.g. ~x:prefix_t1, prefix_t2, ~y:prefix_t3 *)
  val labeled_tuple : ?prefix:Prefix.t -> t list -> Build_helper.t

  (* e.g. { global = prefix_t1 } , { global = prefix_t2 }, { global = prefix_t3 } *)
  val unlabeled_globals_tuple : ?prefix:Prefix.t -> t list -> Build_helper.t
end = struct
  type t =
    { i : int
    ; label : string option
    ; type_ : How_to_diff.t Type_kind.core
    ; diff : Core_diff.t
    }

  let create
    ({ label; type_ } : How_to_diff.t Type_kind.tuple_element)
    ~pos:i
    ~create_core
    =
    { i; label; type_; diff = create_core type_ }
  ;;

  let diff_param t =
    let type_ = t.diff.diff_type, () in
    match t.label with
    | None -> type_
    | Some label ->
      ( Type_kind.Constr
          { params =
              [ Polymorphic_variant [ Variant_row_name.of_string label, None ], ()
              ; type_
              ]
          ; module_ =
              [ Module_name.of_string "Labeled_element" ]
              |> Longident_helper.of_simple_list
          ; type_name = Type_name.t
          }
      , () )
  ;;

  let function_ t which ~builder =
    let open (val builder : Builder.S) in
    let unlabeled_fn = Which_function.expression which t.diff.functions in
    match t.label with
    | None -> unlabeled_fn
    | Some label ->
      let label_expr = pexp_variant label None in
      (match which with
       | Get ->
         (* {[
              let get = ... in
              fun ~from ~to_ -> exclave_
                [%map.Optional_diff
                  let d = get ~from ~to_ in
                  Labeled_element.create `x d]
            ]} *)
         [%expr
           let get = [%e unlabeled_fn] in
           fun ~from ~to_ -> exclave_
             let%map.Optional_diff d = get ~from ~to_ in
             Labeled_element.create [%e label_expr] d]
       | Apply_exn ->
         (* {[
              let apply_exn = ... in
              fun derived_on diff -> apply_exn derived_on (Labeled_element.value `x diff)
            ]} *)
         [%expr
           let apply_exn = [%e unlabeled_fn] in
           fun derived_on diff ->
             apply_exn derived_on (Labeled_element.value [%e label_expr] diff)]
       | Of_list_exn ->
         (* {[
              let of_list_exn = Diff_of_int.of_list_exn in
              fun list -> exclave_
                let inner = Labeled_element.values list in
                [%map.Optional_diff
                  let r = of_list_exn inner in
                  Labeled_element.create `x r]
            ]} *)
         [%expr
           let of_list_exn = [%e unlabeled_fn] in
           fun list -> exclave_
             let inner = Labeled_element.values [%e label_expr] list in
             let%map.Optional_diff r = of_list_exn inner in
             Labeled_element.create [%e label_expr] r])
  ;;

  let to_string { i; _ } ~prefix = sprintf "%st%d" (Prefix.to_prefix prefix) (i + 1)

  let predefined_fn_name t which =
    to_string t ~prefix:(Some (Which_function.prefix which))
  ;;

  let labeled_tuple ?prefix (ts : t list) : Build_helper.t =
    let open Build_helper in
    Tuple
      (List.map ts ~f:(fun t -> { label = t.label; value = Text (to_string t ~prefix) }))
  ;;

  let unlabeled_globals_tuple ?prefix (ts : t list) : Build_helper.t =
    let open Build_helper in
    let global value : Build_helper.t =
      Record
        { module_ = Some (Module_name.of_string "Global")
        ; fields =
            [ { field_name = Record_field_name.of_string "global"; field_value = value } ]
        }
    in
    Local_expr
      (Tuple
         (List.map ts ~f:(fun t ->
            { label = None; value = global (Text (to_string t ~prefix)) })))
  ;;
end

let create'
  ?(inlined = false)
  (tuple : How_to_diff.t Type_kind.tuple_element list)
  ~builder
  ~(create_core : Core_diff.Create.t)
  : Core_diff.t
  =
  let max = Diffable_tuple_size.max_supported in
  let open (val builder : Builder.S) in
  let n = List.length tuple in
  if n > max
  then
    raise_error
      (sprintf
         "tuples of size > %i are not supported; to increase this limit, edit \
          [Diffable_tuple_size.max_supported]"
         max);
  let open (val builder : Builder.S) in
  let entries = List.mapi tuple ~f:(fun i elt -> Entry.create elt ~pos:i ~create_core) in
  let labeled = List.exists entries ~f:(fun { Entry.label; _ } -> Option.is_some label) in
  let module_ =
    List.map
      ~f:Module_name.of_string
      ([ sprintf "Tuple%i" n ] @ if labeled || inlined then [ "Local" ] else [])
    @ [ Module_name.diff_module_name ~type_to_diff_name:Type_name.t ]
  in
  (* ((([`x], Diff_of_int.t) Labeled_element.t, Diff_of_string.t, ([`z], Diff_of_int.t)
     Labeled_element.t) TupleN.Local.Diff.t) *)
  let diff_type =
    Type_kind.Constr
      { params = List.map entries ~f:Entry.diff_param
      ; module_ = Longident_helper.of_simple_list module_
      ; type_name = Type_name.t
      }
  in
  (* [TupleN.Diff.{get,apply,of_exn}] *)
  let fn_name which =
    List.map module_ ~f:Module_name.to_string
    |> Longident_helper.of_simple_list
    |> Longident_helper.add_suffix
         ~suffix:[ Function_name.to_string (Which_function.name which) ]
    |> Longident_helper.to_expression ~builder
  in
  let base_functions : Diff.Functions.t =
    let fn which =
      (* [TupleN.Diff.get get_fst_param get_snd_param ...] *)
      pexp_apply
        (fn_name which)
        (List.map entries ~f:(fun entry ->
           ( Nolabel
           , if labeled
             then Text (Entry.predefined_fn_name entry which) |> e
             else Entry.function_ entry which ~builder )))
    in
    let get = fn Get in
    let apply_exn = fn Apply_exn in
    let of_list_exn = fn Of_list_exn in
    { get; apply_exn; of_list_exn }
  in
  let functions : Diff.Functions.t =
    if not labeled
    then base_functions
    else (
      let { Diff.Functions.get; apply_exn; of_list_exn } = base_functions in
      let open Build_helper in
      let with_predefined_functions which init =
        (* pre-define the per-entry functions to avoid allocation later *)
        List.fold_right entries ~init ~f:(fun entry acc ->
          let name = Entry.predefined_fn_name entry which in
          [%expr
            let [%p Text name |> p] = [%e Entry.function_ entry which ~builder] in
            [%e acc]])
      in
      let get =
        [%expr
          fun ~from ~to_ ->
            (* {[
                 let ~x:from_t1, from_t2, ~z:from_t3 = from in
                 let ~x:to_t1, to_t2, ~z:to_t3 = to_ in
               ]} *)
            let [%p Entry.labeled_tuple entries ~prefix:Prefix.from |> p] = from in
            let [%p Entry.labeled_tuple entries ~prefix:Prefix.to_ |> p] = to_ in
            exclave_
            (* {[
                 Tuple3.Local.Diff.get
                   get_t1
                   get_t2
                   get_t3
                   ~from:
                     (( { Global.global = from_t1 }
                      , { Global.global = from_t2 }
                      , { Global.global = from_t3 } )
                      :
                      @ local)
                   ~to_:
                     (({ Global.global = to_t1 }, { Global.global = to_t2 }, { Global.global = to_t3 })
                      :
                      @ local)
               ]}
            *)
            [%e
              pexp_apply
                get
                [ ( Labelled "from"
                  , Entry.unlabeled_globals_tuple entries ~prefix:Prefix.from |> e )
                ; ( Labelled "to_"
                  , Entry.unlabeled_globals_tuple entries ~prefix:Prefix.to_ |> e )
                ]]
            [@nontail]]
        |> with_predefined_functions Get
      in
      let apply_exn =
        [%expr
          fun derived_on diff ->
            (* {[let ~x:derived_on_t1, derived_on_t2, ~z:derived_on_t3 = derived_on in]} *)
            let [%p Entry.labeled_tuple entries ~prefix:Prefix.derived_on |> p] =
              derived_on
            in
            (* {[let { Global.global = t1 }, { Global.global = t2 }, { Global.global = t3 } = ... in ]} *)
            let [%p Entry.unlabeled_globals_tuple entries |> p] =
              (* {[
                   Tuple3.Local.Diff.apply_exn
                     apply_exn_t1
                     apply_exn_t2
                     apply_exn_t3
                     (( { Global.global = derived_on_t1 }
                      , { Global.global = derived_on_t2 }
                      , { Global.global = derived_on_t3 } )
                      :
                      @ local)
                     diff
                 ]} *)
              [%e
                pexp_apply
                  apply_exn
                  [ ( Nolabel
                    , Entry.unlabeled_globals_tuple entries ~prefix:Prefix.derived_on |> e
                    )
                  ; Nolabel, [%expr diff]
                  ]]
            in
            (* ~x:t1, t2, ~z:t3 *)
            [%e Entry.labeled_tuple entries |> e]]
        |> with_predefined_functions Apply_exn
      in
      let of_list_exn = with_predefined_functions Of_list_exn of_list_exn in
      { get; apply_exn; of_list_exn })
  in
  { Core_diff.diff_type; functions }
;;

let create = create' ~inlined:false

let create_inlined tuple =
  create'
    ~inlined:true
    (List.map tuple ~f:(fun type_ -> { Type_kind.label = None; type_ }))
;;
