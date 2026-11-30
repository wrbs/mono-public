module Stable = struct
  open Core.Core_stable

  (* We must be very careful with the versions here: menus are serialized/deserialized a
     lot. V1 is the only version supported by the legacy [Versioned_rpc.Menu] rpc. V2 is
     the only version supported in the protocol v3 handshake. *)

  module Or_null = Core.Or_null.Stable

  module V1 = struct
    let version = 1

    type query = unit [@@deriving bin_io]

    let%expect_test _ =
      print_endline [%bin_digest: query];
      [%expect {| 86ba5df747eec837f0b391dd49f33f9e |}]
    ;;

    type response = (string * int) list [@@deriving bin_io, equal ~localize, sexp_of]

    let%expect_test _ =
      print_endline [%bin_digest: response];
      [%expect {| 4c1e50c93b38c2ad0554cbd929bef3ac |}]
    ;;

    let response_of_model = Description.to_alist
  end

  module V2 = struct
    let version = 2

    type query = unit [@@deriving bin_io ~localize]

    let%expect_test _ =
      print_endline [%bin_digest: query];
      [%expect {| 86ba5df747eec837f0b391dd49f33f9e |}]
    ;;

    type response = (Description.Stable.V1.t * Rpc_shapes.Stable.Just_digests.V1.t) list
    [@@deriving bin_io ~localize, equal ~localize, globalize, sexp_of]

    let%expect_test _ =
      print_endline [%bin_digest: response];
      [%expect {| bfa1a67e3782922212d253c848e49da8 |}]
    ;;

    let bin_read_response__local buf ~pos_ref = exclave_
      let open Bin_prot.Read in
      let bin_read_el =
        bin_read_pair__local
          Description.Stable.V1.bin_read_t__local
          Rpc_shapes.Stable.Just_digests.V1.bin_read_t__local
      in
      bin_read_list__local bin_read_el buf ~pos_ref
    ;;
  end

  module V3 = struct
    let version = 3

    type query = unit [@@deriving bin_io ~localize]

    let%expect_test _ =
      print_endline [%bin_digest: query];
      [%expect {| 86ba5df747eec837f0b391dd49f33f9e |}]
    ;;

    type response =
      { descriptions : Description.Stable.V1.t array
      ; digests : Rpc_shapes.Stable.Just_digests.V1.t array Or_null.V1.t
      }
    [@@deriving bin_io ~localize, equal ~localize, globalize, sexp_of]

    let bin_read_response__local buf ~pos_ref = exclave_
      let open Bin_prot.Read in
      let descriptions =
        bin_read_array__local Description.Stable.V1.bin_read_t buf ~pos_ref
      in
      let digests =
        bin_read_or_null__local
          (bin_read_array__local Rpc_shapes.Stable.Just_digests.V1.bin_read_t)
          buf
          ~pos_ref
      in
      { descriptions; digests }
    ;;

    let%expect_test _ =
      print_endline [%bin_digest: response];
      [%expect {| b60375b546f0ed69982e86de633d697d |}]
    ;;

    let to_v2_response response =
      let open Core.Or_null.Let_syntax in
      let%bind digests = response.digests in
      Core.Array.zip response.descriptions digests
      |> Core.Or_null.of_option
      >>| Core.Array.to_list
    ;;
  end

  module V4 = struct
    let version = 4

    type query = unit [@@deriving bin_io ~localize]

    let%expect_test _ =
      print_endline [%bin_digest: query];
      [%expect {| 86ba5df747eec837f0b391dd49f33f9e |}]
    ;;

    type response =
      { descriptions : Description.Stable.V1.t array
      ; kinds : Rpc_kind.Stable.V1.t array Or_null.V1.t
      ; digests : Rpc_shapes.Stable.Just_digests.V1.t array Or_null.V1.t
      }
    [@@deriving bin_io ~localize, equal ~localize, globalize, sexp_of, stable_witness]

    let bin_read_response__local buf ~pos_ref = exclave_
      let open Bin_prot.Read in
      let descriptions =
        bin_read_array__local Description.Stable.V1.bin_read_t buf ~pos_ref
      in
      let kinds =
        bin_read_or_null__local
          (bin_read_array__local Rpc_kind.Stable.V1.bin_read_t)
          buf
          ~pos_ref
      in
      let digests =
        bin_read_or_null__local
          (bin_read_array__local Rpc_shapes.Stable.Just_digests.V1.bin_read_t)
          buf
          ~pos_ref
      in
      { descriptions; kinds; digests }
    ;;

    let%expect_test _ =
      print_endline [%bin_digest: response];
      [%expect {| be6c04c21e90f29b0231d81760d77291 |}]
    ;;

    let to_v3_response { descriptions; kinds = _; digests } : V3.response =
      { descriptions; digests }
    ;;
  end
end

open Core

let version_menu_rpc_name = "__Versioned_rpc.Menu"

(* The main thing we want to do with the menu is search for implementations when we
   [dispatch_multi]. This is the case we optimize for and, in particular, we optimize for
   the case where server and client both have the latest or nearly-latest version. We also
   want to avoid allocating when doing this search of the menu as some users expect that.

   To keep things simple, we just have and search a sorted array of descriptions (note
   that descriptions sort first by name so the different versions of an rpc are
   contiguous) instead of some multi-level scheme. This means a bit less pointer-chasing
   than with a Map.t but is otherwise straightforward. We keep digests separately because
   they are rarely used.

   Invariants (checked by [check_invariants]):
   - [descriptions] is strictly sorted
   - [kinds] when not [Null] has the same length as [descriptions]
   - [digests] when not [Null] has the same length as [descriptions]
   - when [kinds] and [digests] are both present [kinds.(i)] agrees with the constructor
     of [digests.(i)] unless the digest is unknown
*)
  type%template t = Stable.V4.response =
    { descriptions : Description.t array
        (* strictly sorted. One thing we don't do but might want is to make equal names
           phys_equal *)
    ; kinds : Rpc_kind.t array or_null
        (* [Null] means the kinds are unknown. Otherwise elements correspond to
           [descriptions]. *)
    ; digests :
        (Rpc_shapes.Just_digests.t
        [@equal.custom [%equal: Rpc_shapes.Stable.Just_digests.V1.t] [@mode local]])
          array
          or_null
    (* [Null] means [Unknown] everywhere. Otherwise elements correspond to [descriptions]. *)
    }
  [@@deriving globalize, equal ~localize]

(* we want a sexp that is useful for debugging. We produce a sexp where the entries look
   like: [((name <rpc-name>)(kind <e.g. One_way>)(versions (1 2 3)))] When one name has
   multiple kinds, it gets multiple entries (and the version lists don't overlap). *)
let sexp_of_t { descriptions; kinds; digests } =
  let kind i : Rpc_kind.t or_null =
    match kinds with
    | This kinds -> This kinds.(i)
    | Null ->
      (match digests with
       | This digests -> Rpc_kind.of_just_digests digests.(i)
       | Null -> Null)
  in
  let with_kind =
    Array.mapi descriptions ~f:(fun i description -> description, kind i) |> Array.to_list
  in
  let grouped =
    List.group with_kind ~break:(fun (d1, k1) (d2, k2) ->
      not ([%equal: string * Rpc_kind.t or_null] (d1.name, k1) (d2.name, k2)))
  in
  List.map grouped ~f:(function
    | [] -> assert false
    | ({ name; version = _ }, kind) :: _ as items ->
      let versions =
        List.map items ~f:(fun ({ name = _; version }, (_ : Rpc_kind.t or_null)) ->
          version)
      in
      let kind =
        match kind with
        | This kind -> Rpc_kind.Variants.to_name kind
        | Null -> Rpc_shapes.Just_digests.Variants.to_name Unknown
      in
      (match kinds with
       | This _ -> [%sexp { name : string; kind : string; versions : int list }]
       | Null ->
         [%sexp { name : string; kind_via_digest = (kind : string); versions : int list }]))
  |> Sexp.List
;;

let ensure_sorted_and_no_duplicates descriptions =
  (* Can't disambiguate between unsorted menus vs menus containing duplicate descriptions
     which is fine since we don't expect anything to actually fail this check *)
  if not (Array.is_sorted_strictly descriptions ~compare:[%compare: Description.t])
  then
    raise_s
      [%message
        "Invalid rpc menu: entries must be strictly sorted with no duplicates"
          (descriptions : Description.t array)]
;;

let ensure_kinds_consistent_with_digests ~descriptions ~kinds ~digests =
  match Or_null.both kinds digests with
  | Null -> ()
  | This (kinds, digests) ->
    Array.iteri digests ~f:(fun i digest ->
      match Rpc_kind.of_just_digests digest with
      | Null ->
        (* An [Unknown] digest doesn't contain kind information so there is nothing to
           check. This is reachable in production: implementations created using
           [Rpc.Expert.implement_for_tag_and_version] have [Unknown] shapes so a server
           with [?provide_rpc_shapes:true] sends a menu entry with a kind alongside an
           [Unknown] digest on a v12+ connection. It can also arise from any caller of
           [of_supported_rpcs_and_shapes] passing [Unknown] digests or from a peer's wire
           menu. *)
        ()
      | This kind_of_digest ->
        if not (Rpc_kind.equal kinds.(i) kind_of_digest)
        then
          raise_s
            [%message
              "Invalid rpc menu: kind disagrees with shape digest"
                ~description:(descriptions.(i) : Description.t)
                ~kind:(kinds.(i) : Rpc_kind.t)
                (digest : Rpc_shapes.Just_digests.t)])
;;

let ensure_length_matches_descriptions ~descriptions ~field_name field =
  if Array.length field <> Array.length descriptions
  then
    raise_s
      [%message
        "Invalid rpc menu: field length differs from [descriptions]"
          (field_name : string)
          ~descriptions:(Array.length descriptions : int)
          ~field_length:(Array.length field : int)]
;;

(* The invariants of [Menu.t] are not enforced on wire formats but the library always
   sends valid menu. A violation means a bug in the sender so we raise here. *)
let check_invariants (t : t) =
  let { descriptions; kinds; digests } = t in
  ensure_sorted_and_no_duplicates descriptions;
  Or_null.iter
    kinds
    ~f:(ensure_length_matches_descriptions ~descriptions ~field_name:"kinds");
  Or_null.iter
    digests
    ~f:(ensure_length_matches_descriptions ~descriptions ~field_name:"digests");
  ensure_kinds_consistent_with_digests ~descriptions ~kinds ~digests
;;

let create_exn ~descriptions ~kinds ~digests =
  let t = { descriptions; kinds; digests } in
  check_invariants t;
  t
;;

module With_kinds : sig
  type menu := t
  type nonrec t = private menu [@@deriving sexp_of]

  val of_menu : menu -> t or_null
  val of_supported_rpcs_and_kinds : (Description.t * Rpc_kind.t) list -> t

  val of_supported_rpcs_and_shapes
    :  (Description.t * Rpc_kind.t * Rpc_shapes.Just_digests.t) list
    -> t

  val supported_rpcs_and_kinds : t -> (Description.t * Rpc_kind.t) list
end = struct
  type nonrec t = t [@@deriving sexp_of]

  let of_menu t : t or_null =
    match t.kinds with
    | Null -> Null
    | This (_ : Rpc_kind.t array) -> This t
  ;;

  let kinds t =
    match t.kinds with
    | This kinds -> kinds
    | Null -> raise_s [%message "BUG: [Menu.With_kinds.t] should always carry kinds"]
  ;;

  let%template of_supported_rpcs_and_kinds descriptions_and_kinds =
    let items = Array.of_list descriptions_and_kinds in
    Array.sort items ~compare:([%compare: Description.t * _] [@mode local]);
    let descriptions, kinds = Array.unzip items in
    create_exn ~descriptions ~kinds:(This kinds) ~digests:Null
  ;;

  let%template of_supported_rpcs_and_shapes descriptions_kinds_and_shapes =
    let items = Array.of_list descriptions_kinds_and_shapes in
    Array.sort items ~compare:([%compare: Description.t * _ * _] [@mode local]);
    let descriptions = Array.map items ~f:Tuple3.get1 in
    let kinds = Array.map items ~f:Tuple3.get2 in
    let digests = Array.map items ~f:Tuple3.get3 in
    create_exn ~descriptions ~kinds:(This kinds) ~digests:(This digests)
  ;;

  let supported_rpcs_and_kinds t = Array.zip_exn t.descriptions (kinds t) |> Array.to_list
end

let supported_rpcs (t : t) = Array.to_list t.descriptions

(* Returns inclusive (lower, upper) bounds for the interval of indexes which corresponds
   to rpcs with this name less than or equal to this version. If no such rpcs exist: Error
   `No_versions if rpcs exist with this name but larger versions Error `No_rpcs if no rpcs
   exist with this name
*)
let%template[@zero_alloc] versions_range t ~rpc_name ~(max_version @ local) = exclave_
  let max_version = (Option.value [@mode local]) max_version ~default:Int.max_value in
  let compare (d : Description.t) x = ([%compare: string] [@mode local]) d.name x in
  match
    (Array.binary_search [@zero_alloc assume])
      t.descriptions
      ~compare
      `First_equal_to
      rpc_name
  with
  | None -> Error `No_rpcs
  | Some lb ->
    (match
       (Array.binary_search_segmented [@zero_alloc assume])
         t.descriptions
         ~segment_of:(fun d ->
           if ([%compare: Description.t] [@mode local])
                d
                { name = rpc_name; version = max_version }
              <= 0
           then `Left
           else `Right)
         `Last_on_left
     with
     | None -> Error `No_versions
     | Some ub -> if ub >= lb then Ok (lb, ub) else Error `No_versions)
;;

let supported_versions t ~rpc_name =
  match versions_range t ~rpc_name ~max_version:None with
  | Error (`No_rpcs | `No_versions) -> Int.Set.empty
  | Ok (lb, ub) ->
    Int.Set.of_increasing_iterator_unchecked
      ~len:(ub - lb + 1)
      ~f:(fun i -> t.descriptions.(lb + i).version)
;;

let get t index = exclave_
  if index >= Array.length t.descriptions
  then Null
  else This (Modes.Global.wrap t.descriptions.(index))
;;

let%template index_of_parts t ~(tag @ local) ~(version @ local) = exclave_
  let reference_tag = tag in
  let reference_version = version in
  match
    (Array.binary_search_segmented [@zero_alloc assume])
      (* We can assume that binary_search_segmented does not alloc because the
         [segment_of] parameter to it is zero_alloc. Additionally, microbenchmarks show
         that the change that provoked this (invoking RPCs by menu rank) did not introduce
         an alloc in the dispatch path. *)
      t.descriptions
      ~segment_of:(fun [@zero_alloc] d ->
        let { Description.name; version } = d in
        let cmp =
          ([%compare: string * int] [@mode local])
            (name, version)
            (reference_tag, reference_version)
        in
        if cmp <= 0 then `Left else `Right)
      `Last_on_left
  with
  | None -> Null
  | Some i ->
    let { Description.name; version } = t.descriptions.(i) in
    if ([%compare.equal: string] [@mode local]) name reference_tag
       && ([%compare.equal: int] [@mode local]) version reference_version
    then This i
    else Null
;;

(* Even though [description] is annotated local_, the [name] field on [Description.t] is
   forced to be [global_], thus requiring a separate local version of [index]. *)
let index t (description @ local) = exclave_
  let { Description.name = tag; version } = description in
  index_of_parts t ~tag ~version
;;

let mem t description =
  match index t description with
  | This (_ : int) -> true
  | Null -> false
;;

let includes_shape_digests t = Or_null.is_this t.digests
let includes_kinds t = Or_null.is_this t.kinds

let shape_digests t description =
  match index t description with
  | Null -> Null
  | This i ->
    (match t.digests with
     | This digests -> This digests.(i)
     | Null -> This Unknown)
;;

(* This function is a bit ugly. We want to (a) avoid allocating, (b) be fast in the case
   where max of the set is the same as or near to max of the versions in the menu. *)
let%template[@zero_alloc] highest_available_version t ~rpc_name ~from_sorted_array
  = exclave_
  (* If nothing exists in [from_sorted_array] we still need to know whether there exist
     rpcs with the given [rpc_name] *)
  let max_version @ local =
    if Array.is_empty from_sorted_array
    then None
    else Some ((Array.last_exn [@zero_alloc assume]) from_sorted_array)
  in
  match versions_range t ~rpc_name ~max_version with
  | Error `No_rpcs -> Error `No_rpcs_with_this_name
  | Error `No_versions -> Error `Some_versions_but_none_match
  | Ok (lb_in_descriptions, ub_in_descriptions) ->
    (* We search for versions before this test so that we can produce the
       no_rpcs/some_versions error *)
    if Array.is_empty from_sorted_array
    then Error `Some_versions_but_none_match
    else (
      let descriptions = t.descriptions in
      let[@zero_alloc] rec (search @ local) description_index arr_index arr_value
        = exclave_
        match compare descriptions.(description_index).version arr_value with
        | 0 -> Ok arr_value
        | c when c < 0 ->
          let arr_index = arr_index - 1 in
          if arr_index < 0
          then Error `Some_versions_but_none_match
          else search description_index arr_index (Array.get from_sorted_array arr_index)
        | _ (*=> 0 *) ->
          let description_index = description_index - 1 in
          if description_index < lb_in_descriptions
          then Error `Some_versions_but_none_match
          else search description_index arr_index arr_value
      in
      let arr_index = Array.length from_sorted_array in
      (* We know there exists at least one element in the set since [from_set] is not
         empty in this branch *)
      search
        ub_in_descriptions
        arr_index
        ((Option.value_exn [@mode local]) max_version) [@nontail])
;;

let has_some_versions t ~rpc_name =
  match highest_available_version t ~rpc_name ~from_sorted_array:[||] with
  | Ok _ | Error `Some_versions_but_none_match -> true
  | Error `No_rpcs_with_this_name -> false
;;

let%template of_supported_rpcs descriptions ~rpc_shapes:`Unknown ~kinds:`Unknown =
  let descriptions = Array.of_list descriptions in
  Array.sort descriptions ~compare:([%compare: Description.t] [@mode local]);
  create_exn ~descriptions ~kinds:Null ~digests:Null
;;

let%template of_v1_response (v1_response : Stable.V1.response) : t =
  let descriptions =
    Array.of_list_map v1_response ~f:(fun (name, version) ->
      { Description.name; version })
  in
  Array.sort descriptions ~compare:([%compare: Description.t] [@mode local]);
  create_exn ~descriptions ~kinds:Null ~digests:Null
;;

let%template of_v2_response (v2_response : Stable.V2.response) : t =
  if List.is_sorted v2_response ~compare:([%compare: Description.t * _] [@mode local])
  then (
    let descriptions = Array.of_list_map v2_response ~f:fst in
    let digests = Array.of_list_map v2_response ~f:snd in
    create_exn ~descriptions ~kinds:Null ~digests:(This digests))
  else (
    let items = Array.of_list v2_response in
    Array.sort items ~compare:([%compare: Description.t * _] [@mode local]);
    let descriptions, digests = Array.unzip items in
    create_exn ~descriptions ~kinds:Null ~digests:(This digests))
;;

let of_v3_response ({ descriptions; digests } : Stable.V3.response) : t =
  create_exn ~descriptions ~kinds:Null ~digests
;;

let of_v4_response (v4_response : Stable.V4.response) : t =
  check_invariants v4_response;
  v4_response
;;

module For_testing = struct
  let create_response_unchecked ~descriptions ~kinds ~digests : Stable.V4.response =
    { descriptions; kinds; digests }
  ;;
end

module With_kinds_and_digests_in_sexp = struct
  type nonrec t = t

  let sexp_of_t t =
    let rpc_names =
      t
      |> supported_rpcs
      |> List.map ~f:(fun { name; version = _ } -> name)
      |> List.dedup_and_sort ~compare:String.compare
    in
    List.map rpc_names ~f:(fun name ->
      match versions_range t ~rpc_name:name ~max_version:None with
      | Error (`No_versions | `No_rpcs) ->
        raise_s
          [%message
            "Bug in Async_rpc_kernel.With_kinds_and_digests_in_sexp.sexp_of_t. Expected \
             to find at least one such description"]
      | Ok (lb, ub) ->
        let versions =
          List.init
            (ub - lb + 1)
            ~f:(fun i ->
              let i = lb + i in
              let digest =
                match t.digests with
                | This d -> d.(i)
                | Null -> Unknown
              in
              let version = t.descriptions.(i).version in
              match t.kinds with
              | This kinds ->
                let kind = kinds.(i) in
                [%sexp
                  { version : int; kind : Rpc_kind.t; digest : Rpc_shapes.Just_digests.t }]
              | Null -> [%sexp { version : int; digest : Rpc_shapes.Just_digests.t }])
        in
        [%sexp { name : string; versions : Sexp.t list }])
    |> Sexp.List
  ;;
end

(* This depends on the sexp printer, hence it lives down here *)
let highest_shared_version ~rpc_name ~callee_menu ~caller_versions =
  let from_sorted_array = Set.to_array caller_versions in
  match highest_available_version callee_menu ~rpc_name ~from_sorted_array with
  | Ok version -> Ok version
  | Error `Some_versions_but_none_match ->
    error_s
      [%message
        "Caller and callee share no common versions for rpc"
          rpc_name
          (caller_versions : Int.Set.t)
          ~callee_versions:(supported_versions callee_menu ~rpc_name : Int.Set.t)]
  | Error `No_rpcs_with_this_name ->
    error_s
      [%message
        "Callee does not know this rpc"
          (rpc_name : string)
          (caller_versions : Int.Set.t)
          (callee_menu : t)]
;;

let%template check_digests_consistent (t1 : t) (t2 : t) =
  match Or_null.both t1.digests t2.digests with
  | Null ->
    Or_error.error_s
      [%message
        "Menu missing digests"
          (t1.digests : Rpc_shapes.Just_digests.t array or_null)
          (t2.digests : Rpc_shapes.Just_digests.t array or_null)]
  | This (t1_digests, t2_digests) ->
    (* We know that both arrays are sorted which is not verified by the types but is done
       in the constructors. *)
    let rec aux_check_digests_consistent t1_index t2_index =
      if ([%equal: int] [@mode local]) t1_index (Array.length t1_digests)
         || ([%equal: int] [@mode local]) t2_index (Array.length t2_digests)
      then Ok ()
      else (
        match
          Ordering.of_int
            (([%compare: Description.t] [@mode local])
               t1.descriptions.(t1_index)
               t2.descriptions.(t2_index))
        with
        | Less -> aux_check_digests_consistent (t1_index + 1) t2_index
        | Greater -> aux_check_digests_consistent t1_index (t2_index + 1)
        | Equal ->
          let description = t1.descriptions.(t1_index) in
          let t1_digest = t1_digests.(t1_index) in
          let t2_digest = t2_digests.(t2_index) in
          (* If either digest is [Unknown] then we cannot check consistency properly so we
             return an error. *)
          (match t1_digest, t2_digest with
           | Unknown, (_ : Rpc_shapes.Just_digests.t)
           | (_ : Rpc_shapes.Just_digests.t), Unknown ->
             Or_error.error_s
               [%message
                 "Menu contains [Unknown] digest"
                   (description : Description.t)
                   (t1_digest : Rpc_shapes.Just_digests.t)
                   (t2_digest : Rpc_shapes.Just_digests.t)]
           | t1_digest, t2_digest ->
             if ([%compare.equal: Rpc_shapes.Just_digests.Strict_comparison.t]
                [@mode local])
                  t1_digest
                  t2_digest
             then aux_check_digests_consistent (t1_index + 1) (t2_index + 1)
             else
               Or_error.error_s
                 [%message
                   "Found digest mismatch"
                     (description : Description.t)
                     (t1_digest : Rpc_shapes.Just_digests.t)
                     (t2_digest : Rpc_shapes.Just_digests.t)]))
    in
    aux_check_digests_consistent 0 0
;;
