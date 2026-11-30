open! Core
open Async_rpc_kernel
module Description = Rpc.Description

let generate_rpc_name =
  Quickcheck.Generator.(
    union [ String.gen_nonempty; of_list [ "foo"; "bar"; "baz"; "FOO"; "Foo" ] ])
;;

module Response = struct
  type t = (int, [ `Some_versions_but_none_match | `No_rpcs_with_this_name ]) Result.t
  [@@deriving compare, globalize, sexp]
end

(* The union of every wire format's fields so tests can construct and inspect wire menus
   of any version. *)
module Parts = struct
  type t =
    { descriptions : Description.t array
    ; kinds : Rpc_kind.t array or_null
    ; digests : Rpc_shapes.Just_digests.t array or_null
    }
  [@@deriving sexp_of]

  let digests_or_unknown digests ~len =
    Or_null.value_or_thunk digests ~default:(fun () ->
      Array.create ~len Rpc_shapes.Just_digests.Unknown)
  ;;

  let to_v4_response { descriptions; kinds; digests } =
    Menu.For_testing.create_response_unchecked ~descriptions ~kinds ~digests
  ;;

  let to_v3_response t : Menu.Stable.V3.response =
    Menu.Stable.V4.to_v3_response (to_v4_response t)
  ;;

  let to_v2_response { descriptions; kinds = _; digests } : Menu.Stable.V2.response =
    let digests = digests_or_unknown digests ~len:(Array.length descriptions) in
    Array.zip_exn descriptions digests |> Array.to_list
  ;;

  let to_v1_response { descriptions; kinds = _; digests = _ } : Menu.Stable.V1.response =
    Menu.Stable.V1.response_of_model (Array.to_list descriptions)
  ;;

  (* Convenience for tests that build v1 menus from name/version pairs. *)
  let of_alist alist =
    { descriptions =
        Array.of_list_map alist ~f:(fun (name, version) -> { Description.name; version })
    ; kinds = Null
    ; digests = Null
    }
  ;;
end

module Any_version = struct
  type t =
    [ `V1 of Parts.t
    | `V2 of Parts.t
    | `V3 of Parts.t
    | `V4 of Parts.t
    ]
  [@@deriving sexp_of]

  let digest_generator =
    [ [%bin_shape: unit]
    ; [%bin_shape: int]
    ; [%bin_shape: string]
    ; [%bin_shape: int * int]
    ; [%bin_shape: string * int]
    ; [%bin_shape: string * string]
    ; [%bin_shape: int * int * int]
    ; [%bin_shape: int * int * int * int]
    ]
    |> List.map ~f:Bin_shape.eval_to_digest
    |> Quickcheck.Generator.of_list
  ;;

  let just_digests_generator =
    let open Quickcheck.Let_syntax in
    let open Rpc_shapes.Just_digests in
    Quickcheck.Generator.union
      [ return Unknown
      ; (let%map query = digest_generator
         and response = digest_generator in
         Rpc { query; response })
      ; (let%map msg = digest_generator in
         One_way { msg })
      ; (let%map query = digest_generator
         and initial_response = digest_generator
         and update_response = digest_generator
         and error = digest_generator in
         Streaming_rpc { query; initial_response; update_response; error })
      ]
  ;;

  let rpc_kind_generator =
    Quickcheck.Generator.of_list
      [ Rpc_kind.Rpc; Rpc_kind.One_way; Rpc_kind.Streaming_rpc ]
  ;;

  (* Known digest constructors determine the kind; [Unknown] permits any kind. *)
  let entries_generator =
    let open Quickcheck.Let_syntax in
    let%map_open list =
      Quickcheck.Generator.list
        (let%map name = generate_rpc_name
         and version_delta = Int.gen_incl 1 10
         and just_digests = just_digests_generator
         and fallback_kind = rpc_kind_generator in
         name, version_delta, just_digests, fallback_kind)
    and sort = bool in
    let entries =
      let versions = String.Table.create () in
      List.map list ~f:(fun (name, delta, digest, fallback_kind) ->
        let version = Hashtbl.find versions name |> Option.value ~default:(-2) in
        let version = version + delta in
        Hashtbl.set versions ~key:name ~data:version;
        let kind =
          Or_null.value (Rpc_kind.of_just_digests digest) ~default:fallback_kind
        in
        { Description.name; version }, kind, digest)
    in
    if sort then List.sort entries ~compare:[%compare: Description.t * _ * _] else entries
  ;;

  (* v1/v2 menus may arrive unsorted ([of_v1_response] and [of_v2_response] sort), and
     neither format can express kinds. v1 cannot express digests either; v2 always carries
     them. *)
  let v2_parts_generator =
    Quickcheck.Generator.map entries_generator ~f:(fun entries ->
      let descriptions, _kinds, digests = List.unzip3 entries in
      { Parts.descriptions = Array.of_list descriptions
      ; kinds = Null
      ; digests = This (Array.of_list digests)
      })
  ;;

  let v1_parts_generator =
    Quickcheck.Generator.map v2_parts_generator ~f:(fun parts ->
      { parts with Parts.digests = Null })
  ;;

  (* Unlike v1/v2, the v3/v4 wire formats must arrive sorted ([of_v3_response] and
     [of_v4_response] raise on unsorted menus rather than sorting them). *)
  let v4_parts_generator =
    let open Quickcheck.Let_syntax in
    let%map_open entries = entries_generator
    and include_kinds = bool
    and include_digests = bool in
    let entries = List.sort entries ~compare:[%compare: Description.t * _ * _] in
    let descriptions, kinds, digests = List.unzip3 entries in
    { Parts.descriptions = Array.of_list descriptions
    ; kinds = (if include_kinds then This (Array.of_list kinds) else Null)
    ; digests = (if include_digests then This (Array.of_list digests) else Null)
    }
  ;;

  let v3_parts_generator =
    Quickcheck.Generator.map v4_parts_generator ~f:(fun parts ->
      { parts with Parts.kinds = Null })
  ;;

  let generator : t Quickcheck.Generator.t =
    Quickcheck.Generator.union
      [ Quickcheck.Generator.map v1_parts_generator ~f:(fun r -> `V1 r)
      ; Quickcheck.Generator.map v2_parts_generator ~f:(fun r -> `V2 r)
      ; Quickcheck.Generator.map v3_parts_generator ~f:(fun r -> `V3 r)
      ; Quickcheck.Generator.map v4_parts_generator ~f:(fun r -> `V4 r)
      ]
  ;;
end

module type Menu_intf = sig
  type t [@@deriving sexp_of]

  val of_response : Any_version.t -> t
  val supported_rpcs : t -> Description.t list
  val supported_versions : t -> rpc_name:string -> Int.Set.t
  val mem : t -> Description.t @ local -> bool
  val shape_digests : t -> Description.t @ local -> Rpc_shapes.Just_digests.t or_null
  val includes_kinds : t -> bool
  val supported_rpcs_and_kinds : t -> (Description.t * Rpc_kind.t) list or_null

  val highest_available_version
    :  t
    -> rpc_name:string
    -> from_sorted_array:int array
    -> (int, [ `Some_versions_but_none_match | `No_rpcs_with_this_name ]) Result.t @ local
end

module Menu : Menu_intf = struct
  include Menu

  let of_response = function
    | `V1 parts -> of_v1_response (Parts.to_v1_response parts)
    | `V2 parts -> of_v2_response (Parts.to_v2_response parts)
    | `V3 parts -> of_v3_response (Parts.to_v3_response parts)
    | `V4 parts -> of_v4_response (Parts.to_v4_response parts)
  ;;

  let supported_rpcs_and_kinds t =
    Or_null.map (With_kinds.of_menu t) ~f:With_kinds.supported_rpcs_and_kinds
  ;;
end

module Reference_menu : Menu_intf = struct
  type t =
    | Without_kinds of (Description.t * Rpc_shapes.Just_digests.t) list
    | With_kinds of (Description.t * Rpc_kind.t * Rpc_shapes.Just_digests.t) list
  [@@deriving sexp_of]

  (* Since generators restrict each version's parts to what that wire format can express,
     the reference can read the parts uniformly: absent digests mean [Unknown] and absent
     kinds mean a kind-less menu, regardless of version. *)
  let of_response : Any_version.t -> t =
    fun (`V1 parts | `V2 parts | `V3 parts | `V4 parts) ->
    let { Parts.descriptions; kinds; digests } = parts in
    let digests = Parts.digests_or_unknown digests ~len:(Array.length descriptions) in
    match kinds with
    | Null -> Without_kinds (Array.zip_exn descriptions digests |> Array.to_list)
    | This kinds ->
      With_kinds
        (Array.init (Array.length descriptions) ~f:(fun i ->
           descriptions.(i), kinds.(i), digests.(i))
         |> Array.to_list)
  ;;

  let descriptions_and_digests = function
    | Without_kinds entries -> entries
    | With_kinds entries ->
      List.map entries ~f:(fun (description, _, digest) -> description, digest)
  ;;

  let supported_rpcs t = List.map (descriptions_and_digests t) ~f:fst

  let supported_versions t ~rpc_name =
    List.filter_map (descriptions_and_digests t) ~f:(fun ((desc : Description.t), _) ->
      Option.some_if (String.equal rpc_name desc.name) desc.version)
    |> Int.Set.of_list
  ;;

  let find t desc =
    let desc = [%globalize: Description.t] desc in
    List.Assoc.find (descriptions_and_digests t) desc ~equal:Description.equal
  ;;

  let mem t desc = Option.is_some (find t desc)

  let shape_digests t desc =
    match find t desc with
    | Some digest -> This digest
    | None -> Null
  ;;

  let includes_kinds = function
    | Without_kinds _ -> false
    | With_kinds _ -> true
  ;;

  let supported_rpcs_and_kinds = function
    | Without_kinds _ -> Null
    | With_kinds entries ->
      This (List.map entries ~f:(fun (description, kind, _) -> description, kind))
  ;;

  let highest_available_version (t : t) ~rpc_name ~from_sorted_array = exclave_
    let available = supported_versions t ~rpc_name in
    let from_set = Int.Set.of_array from_sorted_array in
    if Set.is_empty available
    then Error `No_rpcs_with_this_name
    else (
      match Set.max_elt (Set.inter available from_set) with
      | None -> Error `Some_versions_but_none_match
      | Some x -> Ok x)
  ;;
end

let do_test' (type t) sexp_of_t (compare : t -> t -> int) ~gen ~seed ~f =
  let n = ref 500 in
  Quickcheck.test
    ~sizes:(Sequence.cycle_list_exn [ 20; 5; 10; 1; 20 ])
    ~seed:(`Deterministic (Int.to_string seed))
    ~sexp_of:[%sexp_of: _ * Any_version.t * _]
    (let%map.Core.Quickcheck.Generator input = Any_version.generator
     and state = Int.gen_uniform_incl 0 Int.max_value
     and extra = gen in
     extra, input, state)
    ~f:(fun (gen, input, state) ->
      let menu : t =
        f gen (module Menu : Menu_intf) input (Random.State.make [| state |])
      in
      let expect =
        f gen (module Reference_menu : Menu_intf) input (Random.State.make [| state |])
      in
      [%test_result: t] menu ~expect;
      n := !n - 1;
      if !n = 0
      then
        print_s
          [%message
            "500th example" ~menu:(Menu.of_response input : Menu.t) ~result:(menu : t)])
;;

let do_test sexp_of compare ~seed ~f =
  do_test' ~gen:Unit.quickcheck_generator sexp_of compare ~seed ~f:(fun () -> f)
;;

let%expect_test "supported_rpcs" =
  do_test
    [%sexp_of: Description.Set.t]
    [%compare: Description.Set.t]
    ~seed:14
    ~f:(fun (module M) x _state ->
      x |> M.of_response |> M.supported_rpcs |> Description.Set.of_list);
  [%expect
    {|
    ("500th example"
     (menu (((name baz) (kind_via_digest Unknown) (versions (5)))))
     (result (((name baz) (version 5)))))
    |}]
;;

let%expect_test "sexp_of doesn't raise" =
  do_test [%sexp_of: _] [%compare: _] ~seed:15531 ~f:(fun (module M) x _state ->
    x |> M.of_response |> M.sexp_of_t);
  [%expect
    {|
    ("500th example"
     (menu
      (((name C) (kind_via_digest Rpc) (versions (-1)))
       ((name FOO) (kind_via_digest Unknown) (versions (4)))
       ((name FOO) (kind_via_digest Streaming_rpc) (versions (12)))
       ((name H) (kind_via_digest Unknown) (versions (8)))
       ((name bar) (kind_via_digest Streaming_rpc) (versions (4)))
       ((name bar) (kind_via_digest One_way) (versions (5 14)))
       ((name baz) (kind_via_digest Unknown) (versions (3)))
       ((name dS) (kind_via_digest Rpc) (versions (5)))
       ((name foo) (kind_via_digest Rpc) (versions (0)))))
     (result _))
    |}]
;;

let%expect_test "sexp distinguishes explicit and digest-derived kinds" =
  let module Menu = Async_rpc_kernel.Menu in
  let description name = { Description.name; version = 1 } in
  let print menu = print_s ([%sexp_of: Menu.t] menu) in
  let digest = Bin_shape.eval_to_digest [%bin_shape: unit] in
  let rpc_digest = Rpc_shapes.Just_digests.Rpc { query = digest; response = digest } in
  print
    (Menu.With_kinds.of_supported_rpcs_and_kinds [ description "explicit", Rpc_kind.Rpc ]
      :> Menu.t);
  print (Menu.of_v2_response [ description "inferred", rpc_digest ]);
  print (Menu.of_v2_response [ description "unknown", Rpc_shapes.Just_digests.Unknown ]);
  [%expect
    {|
    (((name explicit) (kind Rpc) (versions (1))))
    (((name inferred) (kind_via_digest Rpc) (versions (1))))
    (((name unknown) (kind_via_digest Unknown) (versions (1))))
    |}]
;;

let choose_rpc_name (input : Any_version.t) state =
  let (`V1 parts | `V2 parts | `V3 parts | `V4 parts) = input in
  let descriptions = parts.Parts.descriptions in
  let n = Random.State.int state (Array.length descriptions + 1) in
  if n = Array.length descriptions then "not-in-menu" else descriptions.(n).name
;;

let choose_description (type t) (module M : Menu_intf with type t = t) (t : t) input state
  : Description.t
  =
  let name = choose_rpc_name input state in
  let versions = M.supported_versions t ~rpc_name:name in
  let version =
    if Random.State.bool state || Set.is_empty versions
    then
      (* This fixed version is independent of the menu and may be present or absent. *)
      8
    else
      Set.nth versions (Random.State.int state (Set.length versions)) |> Option.value_exn
  in
  { name; version }
;;

let%expect_test "supported_versions" =
  do_test
    [%sexp_of: Int.Set.t]
    [%compare: Int.Set.t]
    ~seed:17
    ~f:(fun (module M) x state ->
      x |> M.of_response |> M.supported_versions ~rpc_name:(choose_rpc_name x state));
  [%expect
    {|
    ("500th example"
     (menu
      (((name 53u) (kind One_way) (versions (6)))
       ((name FOO) (kind One_way) (versions (-1)))
       ((name Foo) (kind One_way) (versions (-1 0)))
       ((name am) (kind Streaming_rpc) (versions (0)))
       ((name bar) (kind Streaming_rpc) (versions (5 10)))
       ((name k) (kind Streaming_rpc) (versions (8 10)))
       ((name "v\255") (kind Rpc) (versions (0)))))
     (result (8 10)))
    |}]
;;

let%expect_test "mem" =
  do_test
    [%sexp_of: bool * (string * int)]
    [%compare: bool * _]
    ~seed:1
    ~f:(fun (module M) x state ->
      let t = M.of_response x in
      let ({ name; version } : Description.t) = choose_description (module M) t x state in
      M.mem t { name; version }, (name, version));
  [%expect
    {|
    ("500th example"
     (menu
      (((name F) (kind_via_digest Unknown) (versions (5)))
       ((name FOO) (kind_via_digest Unknown) (versions (8)))
       ((name Foo) (kind_via_digest Unknown) (versions (-1 3)))
       ((name b) (kind_via_digest Unknown) (versions (2)))
       ((name bar) (kind_via_digest Unknown) (versions (5 10)))
       ((name baz) (kind_via_digest Unknown) (versions (-1 6 14 20)))
       ((name foo) (kind_via_digest Unknown) (versions (8 13 14)))
       ((name i) (kind_via_digest Unknown) (versions (5)))
       ((name oq) (kind_via_digest Unknown) (versions (-1)))
       ((name q) (kind_via_digest Unknown) (versions (-1)))))
     (result (false (baz 8))))
    |}]
;;

let%expect_test "shape_digests" =
  do_test
    [%sexp_of: Rpc_shapes.Just_digests.t or_null * (string * int)]
    [%compare: Rpc_shapes.Just_digests.Strict_comparison.t or_null * _]
    ~seed:20
    ~f:(fun (module M) x state ->
      let t = M.of_response x in
      let ({ name; version } : Description.t) = choose_description (module M) t x state in
      M.shape_digests t { name; version }, (name, version));
  [%expect
    {|
    ("500th example"
     (menu
      (((name baz) (kind_via_digest Streaming_rpc) (versions (-1)))
       ((name foo) (kind_via_digest Unknown) (versions (3)))
       ((name "\255UCH9") (kind_via_digest One_way) (versions (4)))))
     (result
      (((Streaming_rpc (query 4db426e81b45476f8a94957d71deee5c)
         (initial_response 86ba5df747eec837f0b391dd49f33f9e)
         (update_response 957990f0fc4161fb874e66872550fb40)
         (error 957990f0fc4161fb874e66872550fb40)))
       (baz -1))))
    |}]
;;

let%expect_test "supported_rpcs_and_kinds" =
  do_test
    [%sexp_of: (Description.t * Rpc_kind.t) list or_null * bool]
    [%compare: (Description.t * Rpc_kind.Stable.V1.t) list or_null * bool]
    ~seed:39
    ~f:(fun (module M) x _state ->
      let t = M.of_response x in
      let rpcs_and_kinds =
        Or_null.map (M.supported_rpcs_and_kinds t) ~f:(fun rpcs_and_kinds ->
          (* [Menu.t] sorts entries; [Reference_menu.t] preserves input order. *)
          List.sort rpcs_and_kinds ~compare:[%compare: Description.t * _])
      in
      rpcs_and_kinds, M.includes_kinds t);
  [%expect
    {|
    ("500th example"
     (menu
      (((name Foo) (kind One_way) (versions (4 13)))
       ((name Foo) (kind Streaming_rpc) (versions (17)))
       ((name K) (kind One_way) (versions (1)))
       ((name LEaX) (kind One_way) (versions (0)))
       ((name Y) (kind Streaming_rpc) (versions (6)))
       ((name bar) (kind Streaming_rpc) (versions (-1)))
       ((name baz) (kind Rpc) (versions (3 12)))
       ((name foo) (kind Streaming_rpc) (versions (8 15 16)))
       ((name o) (kind Streaming_rpc) (versions (3)))))
     (result
      ((((((name Foo) (version 4)) One_way) (((name Foo) (version 13)) One_way)
         (((name Foo) (version 17)) Streaming_rpc)
         (((name K) (version 1)) One_way) (((name LEaX) (version 0)) One_way)
         (((name Y) (version 6)) Streaming_rpc)
         (((name bar) (version -1)) Streaming_rpc) (((name baz) (version 3)) Rpc)
         (((name baz) (version 12)) Rpc) (((name foo) (version 8)) Streaming_rpc)
         (((name foo) (version 15)) Streaming_rpc)
         (((name foo) (version 16)) Streaming_rpc)
         (((name o) (version 3)) Streaming_rpc)))
       true)))
    |}]
;;

let%expect_test "highest_available_version" =
  do_test'
    [%sexp_of: Response.t * (string * int array)]
    [%compare: Response.t * _]
    ~seed:3
    ~gen:(Int.Set.quickcheck_generator (Int.gen_incl (-2) 20))
    ~f:(fun query (module M) x state ->
      let from_sorted_array = Set.to_array query in
      let from_sorted_array_orig = Array.copy from_sorted_array in
      let t = M.of_response x in
      let rpc_name = choose_rpc_name x state in
      let version =
        M.highest_available_version t ~rpc_name ~from_sorted_array |> Response.globalize
      in
      Array.iter2_exn from_sorted_array from_sorted_array_orig ~f:(fun a b ->
        if a <> b
        then
          raise_s
            [%message
              "Contents of array were modified"
                ~before:(from_sorted_array_orig : int array)
                ~after:(from_sorted_array : int array)]);
      version, (rpc_name, from_sorted_array));
  [%expect
    {|
    ("500th example"
     (menu
      (((name "(") (kind Rpc) (versions (6)))
       ((name 8) (kind Rpc) (versions (2)))
       ((name FOO) (kind One_way) (versions (8)))
       ((name Foo) (kind Rpc) (versions (1)))
       ((name "f\030c0\011E") (kind Rpc) (versions (1)))
       ((name foo) (kind One_way) (versions (-1)))
       ((name s) (kind Streaming_rpc) (versions (8)))))
     (result ((Error Some_versions_but_none_match) (8 (8 9 11 15 18)))))
    |}]
;;

let%expect_test "highest_available_version 2, no alloc" =
  Core.Quickcheck.test
    ~sizes:(Sequence.cycle_list_exn [ 1; 10; 50; 75; 100; 200; 300; 400; 500; 750; 1000 ])
    ~seed:(`Deterministic "fjdsakgfjdil")
    ~sexp_of:[%sexp_of: (string * int) list * (string * Int.Set.t)]
    (let open Core.Quickcheck.Let_syntax in
     let ver_set = Int.Set.quickcheck_generator Int.quickcheck_generator in
     let%map_open foo_versions = ver_set >>| Set.to_list
     and bar_versions = ver_set >>| Set.to_list
     and challenge = ver_set
     and challenge_name = of_list [ "foo"; "bar" ] in
     ( List.map foo_versions ~f:(fun v -> "foo", v)
       @ List.map bar_versions ~f:(fun v -> "bar", v)
     , (challenge_name, challenge) ))
    ~f:(fun (v1, (rpc_name, from_set)) ->
      let from_sorted_array = Set.to_array from_set in
      let t = Menu.of_response (`V1 (Parts.of_alist v1)) in
      let t_ref = Reference_menu.of_response (`V1 (Parts.of_alist v1)) in
      let res =
        Expect_test_helpers_core.require_no_allocation_local (fun () -> exclave_
          Menu.highest_available_version t ~rpc_name ~from_sorted_array)
        |> Response.globalize
      in
      let expect =
        Reference_menu.highest_available_version t_ref ~rpc_name ~from_sorted_array
        |> Response.globalize
      in
      [%test_result: Response.t] res ~expect)
;;

let%expect_test "highest_available_version disjoint, no alloc" =
  let one_run () =
    let rpc, query =
      let i = ref 0 in
      List.init 10_000 ~f:(fun _ ->
        i := !i + 1 + Random.int 5;
        !i)
      |> List.partition_tf ~f:(fun _ -> Random.bool ())
    in
    let query = Array.of_list query in
    Array.sort ~compare:Int.compare query;
    let t =
      Menu.of_response (`V1 (Parts.of_alist (List.map rpc ~f:(fun v -> "foo", v))))
    in
    let version =
      Expect_test_helpers_core.require_no_allocation_local (fun () -> exclave_
        Menu.highest_available_version t ~rpc_name:"foo" ~from_sorted_array:query)
      |> Response.globalize
    in
    [%test_result: Response.t] version ~expect:(Error `Some_versions_but_none_match)
  in
  List.init 5 ~f:Fn.id |> List.iter ~f:(fun (_ : int) -> one_run ())
;;

(* There's no good reason to ever pass in an array that has duplicates in it, but we
   should make sure things don't blow up *)
let%expect_test "highest_available_version works with dupes" =
  do_test'
    [%sexp_of: Response.t * (string * int array)]
    [%compare: Response.t * _]
    ~seed:13
    ~gen:(Int.Set.quickcheck_generator (Int.gen_incl (-2) 20))
    ~f:(fun query (module M) x state ->
      let query = Set.to_list query in
      let from_sorted_array =
        let arr = query @ query |> Array.of_list in
        Array.sort arr ~compare:Int.compare;
        arr
      in
      let t = M.of_response x in
      let rpc_name = choose_rpc_name x state in
      let version =
        M.highest_available_version t ~rpc_name ~from_sorted_array |> Response.globalize
      in
      version, (rpc_name, from_sorted_array));
  [%expect
    {|
    ("500th example"
     (menu (((name FOO) (kind_via_digest Unknown) (versions (2)))))
     (result ((Error Some_versions_but_none_match) (FOO (-1 -1 20 20)))))
    |}]
;;

let%expect_test "of_v4_response round-trip" =
  let module Menu = Async_rpc_kernel.Menu in
  Quickcheck.test
    ~seed:(`Deterministic "menu-v4-round-trip")
    ~sexp_of:[%sexp_of: Parts.t]
    Any_version.v4_parts_generator
    ~f:(fun parts ->
      let v4 = Parts.to_v4_response parts in
      let menu = Menu.of_v4_response v4 in
      assert (phys_equal menu v4);
      (* Serializing and deserializing a menu must also be the identity. *)
      let round_tripped =
        let bigstring =
          Bin_prot.Writer.to_bigstring Menu.Stable.V4.bin_writer_response v4
        in
        Menu.of_v4_response (Menu.Stable.V4.bin_read_response bigstring ~pos_ref:(ref 0))
      in
      Expect_test_helpers_core.require_equal (module Menu) round_tripped v4;
      (* Converting down to V2 must drop exactly the kinds, preserving the descriptions
         and digests (and their associations). *)
      Expect_test_helpers_core.require_equal
        (module struct
          type t = Menu.Stable.V2.response or_null [@@deriving equal, sexp_of]
        end)
        (Menu.Stable.V3.to_v2_response (Menu.Stable.V4.to_v3_response menu))
        (Or_null.map parts.digests ~f:(fun digests ->
           Array.zip_exn parts.descriptions digests |> Array.to_list)))
;;

let%expect_test "of_v3_response/of_v4_response validate their input" =
  let module Menu = Async_rpc_kernel.Menu in
  let descriptions : Description.t array =
    [| { name = "foo"; version = 1 }; { name = "foo"; version = 2 } |]
  in
  let rpc_digest : Rpc_shapes.Just_digests.t =
    let digest = Bin_shape.eval_to_digest [%bin_shape: int] in
    Rpc { query = digest; response = digest }
  in
  Expect_test_helpers_core.require_does_raise (fun () ->
    Menu.of_v3_response
      (Parts.to_v3_response
         { descriptions; kinds = Null; digests = This [| rpc_digest |] }));
  [%expect
    {|
    ("Invalid rpc menu: field length differs from [descriptions]"
     (field_name   digests)
     (descriptions 2)
     (field_length 1))
    |}];
  Expect_test_helpers_core.require_does_raise (fun () ->
    Menu.of_v4_response
      (Parts.to_v4_response
         { descriptions; kinds = This [| Rpc_kind.Rpc |]; digests = Null }));
  [%expect
    {|
    ("Invalid rpc menu: field length differs from [descriptions]"
     (field_name   kinds)
     (descriptions 2)
     (field_length 1))
    |}];
  Expect_test_helpers_core.require_does_raise (fun () ->
    Menu.of_v4_response
      (Parts.to_v4_response
         { descriptions
         ; kinds = This [| Rpc_kind.Rpc; Rpc_kind.Rpc |]
         ; digests = This [| rpc_digest |]
         }));
  [%expect
    {|
    ("Invalid rpc menu: field length differs from [descriptions]"
     (field_name   digests)
     (descriptions 2)
     (field_length 1))
    |}];
  Expect_test_helpers_core.require_does_raise (fun () ->
    Menu.of_v4_response
      (Parts.to_v4_response
         { descriptions
         ; kinds = This [| Rpc_kind.One_way; Rpc_kind.Rpc |]
         ; digests = This [| rpc_digest; rpc_digest |]
         }));
  [%expect
    {|
    ("Invalid rpc menu: kind disagrees with shape digest"
     (description (
       (name    foo)
       (version 1)))
     (kind One_way)
     (digest (
       Rpc
       (query    698cfa4093fe5e51523842d37b92aeac)
       (response 698cfa4093fe5e51523842d37b92aeac))))
    |}];
  let duplicate_descriptions =
    [| { Description.name = "foo"; version = 1 }
     ; { Description.name = "foo"; version = 1 }
    |]
  in
  Expect_test_helpers_core.require_does_raise (fun () ->
    Menu.of_v3_response
      (Parts.to_v3_response
         { descriptions = duplicate_descriptions; kinds = Null; digests = Null }));
  [%expect
    {|
    ("Invalid rpc menu: entries must be strictly sorted with no duplicates"
     (descriptions (
       ((name foo) (version 1))
       ((name foo) (version 1)))))
    |}];
  Expect_test_helpers_core.require_does_raise (fun () ->
    Menu.of_v4_response
      (Parts.to_v4_response
         { descriptions = duplicate_descriptions
         ; kinds = This [| Rpc_kind.Rpc; Rpc_kind.Rpc |]
         ; digests = Null
         }));
  [%expect
    {|
    ("Invalid rpc menu: entries must be strictly sorted with no duplicates"
     (descriptions (
       ((name foo) (version 1))
       ((name foo) (version 1)))))
    |}];
  (* Unlike v1/v2 responses, unsorted v3/v4 responses are rejected rather than sorted:
     every well-behaved sender constructs menus through this module, which sorts them. *)
  let unsorted_descriptions : Description.t array =
    [| { name = "foo"; version = 2 }; { name = "foo"; version = 1 } |]
  in
  Expect_test_helpers_core.require_does_raise (fun () ->
    Menu.of_v3_response
      (Parts.to_v3_response
         { descriptions = unsorted_descriptions; kinds = Null; digests = Null }));
  [%expect
    {|
    ("Invalid rpc menu: entries must be strictly sorted with no duplicates"
     (descriptions (
       ((name foo) (version 2))
       ((name foo) (version 1)))))
    |}];
  Expect_test_helpers_core.require_does_raise (fun () ->
    Menu.of_v4_response
      (Parts.to_v4_response
         { descriptions = unsorted_descriptions
         ; kinds = This [| Rpc_kind.Rpc; Rpc_kind.Rpc |]
         ; digests = Null
         }));
  [%expect
    {|
    ("Invalid rpc menu: entries must be strictly sorted with no duplicates"
     (descriptions (
       ((name foo) (version 2))
       ((name foo) (version 1)))))
    |}]
;;

module%test [@name "are_digests_consistent"] _ = struct
  module Menu = Async_rpc_kernel.Menu

  let test_digest_of_description description : Rpc_shapes.Just_digests.t =
    let digest =
      description
      |> [%sexp_of: Rpc.Description.t]
      |> Sexp.to_string
      |> Md5.digest_string
      |> Bin_shape.Digest.of_md5
    in
    (* We don't particularly care what [Just_digests] variant, we rely on
       [Strict_comparison]. *)
    Rpc { query = digest; response = digest }
  ;;

  let test_rpcs : Rpc.Description.t list =
    [ { name = "A"; version = 1 }
    ; { name = "A"; version = 2 }
    ; { name = "B"; version = 1 }
    ]
  ;;

  let print_digest_consistency menu1 menu2 =
    Menu.check_digests_consistent menu1 menu2 |> [%sexp_of: unit Or_error.t] |> print_s
  ;;

  let%expect_test "when there are missing digests" =
    let menu_no_digest =
      Menu.of_supported_rpcs test_rpcs ~rpc_shapes:`Unknown ~kinds:`Unknown
    in
    let menu_with_unknowns =
      (test_rpcs
       |> List.map ~f:(fun description ->
         description, Rpc_kind.Rpc, Rpc_shapes.Just_digests.Unknown)
       |> Menu.With_kinds.of_supported_rpcs_and_shapes
        :> Menu.t)
    in
    let menu_with_digests =
      (test_rpcs
       |> List.map ~f:(fun description ->
         description, Rpc_kind.Rpc, test_digest_of_description description)
       |> Menu.With_kinds.of_supported_rpcs_and_shapes
        :> Menu.t)
    in
    print_digest_consistency menu_with_digests menu_no_digest;
    [%expect
      {|
      (Error
       ("Menu missing digests"
        (t1.digests
         (((Rpc (query 01d4a9ebf695a5d65cfa71979dfd4175)
            (response 01d4a9ebf695a5d65cfa71979dfd4175))
           (Rpc (query f3515ad265bb51d29e1b42c6ae6d95a1)
            (response f3515ad265bb51d29e1b42c6ae6d95a1))
           (Rpc (query b0d6675d789df22552889e2cf9734133)
            (response b0d6675d789df22552889e2cf9734133)))))
        (t2.digests ())))
      |}];
    print_digest_consistency menu_with_digests menu_with_unknowns;
    [%expect
      {|
      (Error
       ("Menu contains [Unknown] digest" (description ((name A) (version 1)))
        (t1_digest
         (Rpc (query 01d4a9ebf695a5d65cfa71979dfd4175)
          (response 01d4a9ebf695a5d65cfa71979dfd4175)))
        (t2_digest Unknown)))
      |}]
  ;;

  let%expect_test "when both menus contain digests" =
    let assert_consistent menu1_list menu2_list =
      Menu.check_digests_consistent
        (Menu.With_kinds.of_supported_rpcs_and_shapes menu1_list :> Menu.t)
        (Menu.With_kinds.of_supported_rpcs_and_shapes menu2_list :> Menu.t)
      |> ok_exn
    in
    let menu_list =
      test_rpcs
      |> List.map ~f:(fun description ->
        description, Rpc_kind.Rpc, test_digest_of_description description)
    in
    (* Exact equality *)
    assert_consistent menu_list menu_list;
    (* Missing RPCs but consistent *)
    assert_consistent menu_list (List.tl_exn menu_list);
    assert_consistent (List.tl_exn menu_list) menu_list;
    assert_consistent menu_list [];
    (* Inconsistent digests *)
    let menu_list_with_reversed_digests =
      let descriptions = List.map menu_list ~f:Tuple3.get1 in
      let reversed_digests = List.rev_map menu_list ~f:Tuple3.get3 in
      List.map2_exn descriptions reversed_digests ~f:(fun description digest ->
        description, Rpc_kind.Rpc, digest)
    in
    print_digest_consistency
      (Menu.With_kinds.of_supported_rpcs_and_shapes menu_list :> Menu.t)
      (Menu.With_kinds.of_supported_rpcs_and_shapes menu_list_with_reversed_digests
        :> Menu.t);
    [%expect
      {|
      (Error
       ("Found digest mismatch" (description ((name A) (version 1)))
        (t1_digest
         (Rpc (query 01d4a9ebf695a5d65cfa71979dfd4175)
          (response 01d4a9ebf695a5d65cfa71979dfd4175)))
        (t2_digest
         (Rpc (query b0d6675d789df22552889e2cf9734133)
          (response b0d6675d789df22552889e2cf9734133)))))
      |}]
  ;;
end
