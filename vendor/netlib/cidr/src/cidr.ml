open Core.Core_stable

module Stable = struct
  module Cidr = struct
    module V1 = struct
      module T0 = struct
        (** {v
 CIDRs are represented as 63-bit ints.

            <--- most significant               ...              least significant --->
            [     25 bits     |         6 bits         |           32 bits            ]
            [ zeroes (unused) | number of bits in CIDR | lowest IPv4 address in range ]
            v} *)
        include struct
          type t = Int63.V1.t
          [@@deriving compare ~localize, bin_io ~localize, stable_witness]
        end

        type t : immediate64 = Core.Int63.t [@@deriving hash]

        let ipv4_mask = Core.Int63.of_int64_trunc 0xffff_ffffL

        let lowest_in_range ipv4 ~bits =
          let shift = 32 - bits in
          Core.Int63.O.((ipv4 lsr shift) lsl shift)
        ;;

        let create_ipv4 ipv4 ~bits =
          assert (bits >= 0);
          assert (bits <= 32);
          assert (Core.Int63.O.(ipv4 land ipv4_mask = ipv4));
          Core.Int63.O.((Core.Int63.of_int bits lsl 32) lxor lowest_in_range ipv4 ~bits)
        ;;

        let base_ipv4 t = Core.Int63.O.(t land ipv4_mask)
        let bits t = Core.Int63.O.(t lsr 32) |> Core.Int63.to_int_exn
        let check t = assert (Core.Int63.O.(t = create_ipv4 (base_ipv4 t) ~bits:(bits t)))
        let to_int63 t = t

        let mask_off t ~bits:new_bits =
          assert (new_bits <= bits t);
          create_ipv4 (base_ipv4 t) ~bits:new_bits
        ;;

        let of_int63_exn t =
          check t;
          t
        ;;

        let addr_of_ipv4 = Sockaddr.Addr.Stable.V1.of_int63_exn
        let ipv4_of_addr = Sockaddr.Addr.Stable.V1.to_int63
        let create ~base_address ~bits = create_ipv4 (ipv4_of_addr base_address) ~bits
        let singleton address = create ~base_address:address ~bits:32
        let base_address t = addr_of_ipv4 (base_ipv4 t)
        let size t = 1 lsl (32 - bits t)

        let broadcast_address t =
          let offset = size t - 1 |> Core.Int63.of_int in
          addr_of_ipv4 Core.Int63.O.(base_ipv4 t + offset)
        ;;

        let netmask t =
          let shift = 32 - bits t in
          addr_of_ipv4 Core.Int63.O.((ipv4_mask lsl shift) land ipv4_mask)
        ;;

        let does_match_ipv4 t ipv4 = base_ipv4 t = lowest_in_range ipv4 ~bits:(bits t)

        let are_disjoint t1 t2 =
          (* If two cidrs intersect, say at address [x], then both CIDRs represent two
             prefixes of [x] potentially of different lengths, so one of the CIDRs must be
             a prefix of the other (or both), and this function returns false.

             In other words, the only way for two CIDRs to intersect is for one to contain
             the other. Otherwise, they are disjoint. *)
          not (does_match_ipv4 t1 (base_ipv4 t2) || does_match_ipv4 t2 (base_ipv4 t1))
        ;;

        let compare_by_base_ipv4_first t1 t2 =
          let c = Core.Int63.compare (base_ipv4 t1) (base_ipv4 t2) in
          if Core.Int.equal c 0 then Core.Int.compare (bits t1) (bits t2) else c
        ;;

        let%template[@alloc a = (heap, stack)] to_string =
          Net_stringable.To_string.cidr_to_string
        ;;

        let of_string s = Net_stringable.Of_string.cidr_of_string s
        let module_name = "Cidr"
      end

      module T1 = struct
        include T0
        include Sexpable.Of_stringable.V1 [@modality portable] [@alloc stack] (T0)
      end

      include T1
      include Comparator.V1.Make [@modality portable] (T1)

      module%test V1 = Unit_test (struct
          type nonrec t = t [@@deriving bin_io, sexp]

          let equal x y = compare x y = 0

          let tests =
            [ 0L, "0.0.0.0/0", "\000"
            ; ( 0x20_ffff_ffffL
              , "255.255.255.255/32"
              , "\252\255\255\255\255\032\000\000\000" )
            ; 0x04_e000_0000L, "224.0.0.0/4", "\252\000\000\000\224\004\000\000\000"
            ; 0x18_c0a8_0100L, "192.168.1.0/24", "\252\000\001\168\192\024\000\000\000"
            ]
            |> Core.List.map ~f:(Core.Tuple3.map_fst ~f:Core.Int63.of_int64_trunc)
          ;;
        end)
    end
  end

  module Addr_collection = struct
    module V1 = struct
      open struct
        module Cidr = Cidr.V1
        include Core.Iarray.O
      end

      let raise_not_disjoint cidr1 cidr2 =
        Core.raise_s [%message "CIDRs are not disjoint" (cidr1 : Cidr.t) (cidr2 : Cidr.t)]
      ;;

      let raise_not_sorted cidrs ~get_cidr =
        let sexp_of_key_only elt = Cidr.sexp_of_t (get_cidr elt) in
        Core.raise_s
          [%message
            "CIDRs are not sorted by base address" (cidrs : key_only Core.Iarray.t)]
      ;;

      let[@inline] invariant iarray ~get_cidr =
        if not
             (Core.Iarray.is_sorted iarray ~compare:(fun a b ->
                Cidr.compare_by_base_ipv4_first (get_cidr a) (get_cidr b)))
        then raise_not_sorted iarray ~get_cidr;
        let len = Core.Iarray.length iarray in
        (* We want to check that no two CIDRs in [t] intersect, but what we actually check
           is that no two adjacent CIDRs intersect. We want to show that this is an
           equivalent test.

           The "base address" of a CIDR is the lowest IP it contains. Let's call the
           "highest address" the highest IP it contains (inclusive).

           Suppose two rules [a] and [b] intersect. We want to demonstrate that this test
           would fail.

           Define [i] by [array.(i) = a]. Wlog [a] appears in [array] before [b], and so
           [base_addr a <= base_addr b] and [i <= length array - 2].

           Since they intersect [base_addr b <= highest_addr a], so
           [base_addr a <= base_addr b <= highest_addr a].

           Whence [base_addr a <= base_addr array.(i + 1) <= base_addr b]. So [a] and
           [array.(i + 1)] intersect.

           So this test would fail. *)
        for i = 1 to len - 1 do
          let cidr1 = get_cidr iarray.:(i - 1) in
          let cidr2 = get_cidr iarray.:(i) in
          if not (Cidr.are_disjoint cidr1 cidr2) then raise_not_disjoint cidr1 cidr2
        done
      ;;
    end
  end

  module Addr_map = struct
    module V1 = struct
      open struct
        module Cidr = Cidr.V1
        include Core.Iarray.O
      end

      (* Represents an association list (as an array) of CIDRs paired with values
         associated with all addresses in the CIDR. All CIDRs must be mutually disjoint,
         and sorted in order of base address for efficient searching. *)
      type 'a t = (Cidr.t * 'a) Core.Iarray.Stable.V1.t
      [@@deriving compare ~localize, stable_witness]

      let invariant elt_invariant array =
        Addr_collection.V1.invariant array ~get_cidr:fst;
        Core.Iarray.iter array ~f:(fun (_, elt) -> elt_invariant elt)
      ;;

      let compare_pair_by_base_ipv4_first (cidr1, _) (cidr2, _) =
        Cidr.compare_by_base_ipv4_first cidr1 cidr2
      ;;

      let of_unique_array array =
        Core.Array.sort array ~compare:compare_pair_by_base_ipv4_first;
        let iarray = Core.Iarray.unsafe_of_array__promise_no_mutation array in
        invariant ignore iarray;
        iarray
      ;;

      let to_array_no_mutation = Core.Iarray.unsafe_to_array__promise_no_mutation
      let mapi t ~f = Core.Iarray.map t ~f:(fun (cidr, value) -> cidr, f cidr value)
      let map t ~f = mapi t ~f:(fun _ pair -> f pair)

      module Unchecked = struct
        type 'a t = (Cidr.t * 'a) array [@@deriving bin_io, compare ~localize, sexp]
      end

      include
        Binable.Of_binable1.V1 [@alert "-legacy"] [@modality portable]
          (Unchecked)
          (struct
            type nonrec 'a t = 'a t

            let to_binable = to_array_no_mutation
            let of_binable = of_unique_array
          end)

      include
        Sexpable.Of_sexpable1.V1 [@modality portable]
          (Unchecked)
          (struct
            type nonrec 'a t = 'a t

            let to_sexpable = to_array_no_mutation
            let of_sexpable = of_unique_array
          end)

      let%expect_test "stability" =
        print_endline [%bin_digest: unit t];
        [%expect {| 23257f20e0a2ce2864abf1da33ad85bc |}]
      ;;
    end
  end

  module Addr_set = struct
    module V1 = struct
      (* Represents a set of CIDRs as an [Addr_map.t] with no associated data. *)
      type t = Cidr.V1.t Core.Iarray.Stable.V1.t
      [@@deriving compare ~localize, stable_witness]

      let invariant t = Addr_collection.V1.invariant t ~get_cidr:Core.Fn.id
      let to_array_no_mutation = Core.Iarray.unsafe_to_array__promise_no_mutation

      let of_unique_array array =
        Core.Array.sort array ~compare:Cidr.V1.compare_by_base_ipv4_first;
        let iarray = Core.Iarray.unsafe_of_array__promise_no_mutation array in
        invariant iarray;
        iarray
      ;;

      module Unchecked = struct
        type t = Cidr.V1.t array [@@deriving bin_io, sexp]
      end

      include
        Binable.Of_binable.V1 [@alert "-legacy"] [@modality portable]
          (Unchecked)
          (struct
            type nonrec t = t

            let to_binable = to_array_no_mutation
            let of_binable = of_unique_array
          end)

      include
        Sexpable.Of_sexpable.V1 [@modality portable]
          (Unchecked)
          (struct
            type nonrec t = t

            let to_sexpable = to_array_no_mutation
            let of_sexpable = of_unique_array
          end)

      let%expect_test "stability" =
        print_endline [%bin_digest: t];
        [%expect {| 0436c507cb2ed0d376f052b4a7532739 |}]
      ;;
    end
  end

  include Cidr
end

open Core
include Identifiable.Make_using_comparator [@mode local] [@modality portable] (Stable.V1)
include Stable.V1

include
  Quickcheckable.Of_quickcheckable [@modality portable]
    (struct
      module Bits = struct
        type t = int

        let quickcheck_generator = Int.gen_incl 0 32
        let quickcheck_observer = Int.quickcheck_observer
        let quickcheck_shrinker = Base_quickcheck.Shrinker.atomic
      end

      type t = Sockaddr.Addr.t * Bits.t [@@deriving quickcheck ~portable]
    end)
    (struct
      type nonrec t = t

      let to_quickcheckable t = base_address t, bits t
      let of_quickcheckable (base_address, bits) = create ~base_address ~bits
    end)

type cidr = t [@@deriving hash, sexp_of, quickcheck ~portable]

let loopback = of_string "127.0.0.0/8"
let multicast = of_string "224.0.0.0/4"
let all_ips = Int63.zero

let%expect_test _ =
  print_s [%sexp (all_ips : t)];
  [%expect {| 0.0.0.0/0 |}]
;;

let does_match t addr = does_match_ipv4 t (ipv4_of_addr addr)

let all_matching_addresses t =
  Sequence.unfold ~init:(base_ipv4 t) ~f:(fun ipv4 ->
    if does_match_ipv4 t ipv4 then Some (addr_of_ipv4 ipv4, Int63.succ ipv4) else None)
;;

let of_unix_cidr = `Use_cidr_unix
let to_unix_cidr = `Use_cidr_unix
let is_subset t ~of_ = Int.O.(bits of_ <= bits t) && does_match_ipv4 of_ (base_ipv4 t)
let is_single_ip t = Int.O.(bits t = 32)

let complement_is_not_all_zeros cidr =
  let bits = bits cidr in
  let base = 32 - bits in
  Int63.O.(cidr lxor (1J lsl base))
;;

let complement cidr =
  if equal cidr all_ips (* 0.0.0.0/0 *)
  then Null
  else This (complement_is_not_all_zeros cidr)
;;

let split t =
  if is_single_ip t
  then None
  else (
    let first_half = create ~base_address:(base_address t) ~bits:Int.O.(bits t + 1) in
    match complement first_half with
    | Null -> failwith "[Cidr.split] bug: no complement for first half of cidr split"
    | This second_half -> Some (first_half, second_half))
;;

let last_address t =
  let base_address = base_address t in
  Int63.O.(
    Sockaddr.Addr.to_int63 base_address lor (Int63.of_int64_trunc 0xFFFF_FFFFL lsr bits t))
  |> addr_of_ipv4
;;

let rec supernets cidr =
  let bits = bits cidr in
  let base_address = base_address cidr in
  cidr
  ::
  (match bits with
   | 0 -> []
   | _ -> supernets (create ~base_address ~bits:(bits - 1)))
;;

let arg_type = (Command.Arg_type.create [@modality portable]) of_string

let cidrs_of_netmask ~base ~(mask : Sockaddr.Addr.t) =
  (* A netmask specifies which bits must match (1) vs are free (0). Trailing free bits
     become the CIDR prefix length. Interior free bits aren't CIDR-expressible, so we
     enumerate all combinations. *)
  let mask_bits = Sockaddr.Addr.to_int63 mask in
  if Int63.equal mask_bits 0J
  then Sequence.return all_ips (* ctz is undefined for 0 *)
  else (
    let suffix_length = Int63.ctz mask_bits |> Int63.to_int_exn in
    let prefix_bits = 32 - suffix_length in
    (* For each bit position (high-to-low), either keep variants as-is (bit is fixed) or
       fork into 0 and 1 variants (bit is free). Processing 0 before 1 produces ascending
       order. *)
    Sequence.range 31 suffix_length ~stop:`exclusive ~stride:(-1)
    |> Sequence.fold
         ~init:(Sequence.return (Sockaddr.Addr.to_int63 base))
         ~f:(fun variants bit ->
           let bit_mask = Int63.O.(1J lsl bit) in
           if Int63.O.(mask_bits land bit_mask > 0J)
           then variants (* bit is fixed by mask *)
           else (
             let%bind.Sequence v = variants in
             Sequence.of_list Int63.O.[ v land lnot bit_mask; v lor bit_mask ]))
    |> Sequence.map ~f:(fun base_bits -> create_ipv4 base_bits ~bits:prefix_bits))
;;

module Coalesce = struct
  (* This algorithm generates a canonical minimally-sized CIDR list.

     Algorithm overview: We first sort the CIDRs by base address and then by number of
     bits, such that if two CIDRs share the same base address then the larger CIDR comes
     first. Then starting with an empty accumulator of CIDRs that will hold the result,
     for each CIDR in our sorted list we:
     1. Add the CIDR to the end of the accumulator.
     2. Reduce the end of the accumulator by continuously coalescing the last two CIDRs
        until they're no longer coalesceable.

     Why it works: Now consider the following tree diagram to represent the space of all
     CIDRs:
     {v
                                0.0.0.0/0
                                   /\
                                  /  \
                                 /    \
                                /      \
                           0.0.0.0/1  0.0.0.1/1
                             /\          /\
                            /  \        /  \
                           /    \      /    \
                          /      \    /      \
                        ...     ...  ...     ...
     v}

     In this diagram, each CIDR is a node in the tree, with the root being the 0.0.0.0/0
     CIDR, the leaf nodes are all the /32s, and each non-leaf node is the union of its
     children (i.e. the result of [split]).

     Two CIDRs are coalesceable if one is a subset of the other (which corresponds to a
     descendant relation in the tree, with the result being the ancestor), or if they're
     complements (which corresponds to sibling nodes in the tree, with the result being
     their parent node). One thing to note is that coalescing two nodes preserves their
     ordering according to our sort, as our sort corresponds to a pre-order traversal of
     the tree.

     A fully coalesced CIDR list will thus correspond to nodes on the tree where no two
     node are adjacent or descendants of each other. Now suppose that we start with a
     fully coalesced non-empty list as the result of an iteration of our algorithm, and we
     add the next CIDR and attempt the reduction step. Because of our sorting, the new
     CIDR will either be a descendant of the previous last CIDR, a sibling, or further
     down the pre-order traversal of the tree such that it is not coalesceable with any
     other CIDR. In the first two cases, we can take out the last two CIDRs (with the
     accumulator remaining fully coalesced), coalesce them into a single CIDR (which
     preserves the ordering), and re-attempt the reduction with the newly coalesced list.
     In the last case, we new CIDR cannot be merged with any other CIDR, and thus the
     accumulator is fully coalesced.

     Thus by induction, the final result is fully coalesced.
  *)

  let compare cidr1 cidr2 =
    match Sockaddr.Addr.compare (base_address cidr1) (base_address cidr2) with
    | 0 -> Int.compare (bits cidr1) (bits cidr2)
    | comparison -> comparison
  ;;

  (** If the union of two CIDRs can be represented as one CIDR, return that CIDR.
      Otherwise, return None. *)
  let coalesce_two_cidrs cidr1 cidr2 =
    if is_subset cidr1 ~of_:cidr2
    then This cidr2
    else if is_subset cidr2 ~of_:cidr1
    then This cidr1
    else if (* Cannot be 0.0.0.0/0 because the first condition above would have matched *)
            equal cidr1 (complement_is_not_all_zeros cidr2)
    then This (create ~base_address:(base_address cidr1) ~bits:(bits cidr1 - 1))
    else Null
  ;;

  let rec reduce_back = function
    | cidr1 :: cidr2 :: rest as all ->
      (match coalesce_two_cidrs cidr1 cidr2 with
       | This cidr -> exclave_ reduce_back (cidr :: rest)
       | Null -> all)
    | all -> exclave_ all
  ;;

  let copy_list_to_local_array (list : t list @ local) =
    let length = List.length list in
    exclave_
    let array = (Array.create [@alloc stack]) ~len:length loopback in
    (List.iteri [@mode local]) list ~f:(fun i cidr -> array.(i) <- cidr);
    array
  ;;

  let copy_iarray_to_local_array (iarray : t iarray @ local) = exclave_
    (Array.init [@alloc stack]) (Iarray.length iarray) ~f:(fun i ->
      Iarray.unsafe_get iarray i [@nontail])
  ;;

  let create_iarray = Iarray.create
  let%template[@alloc stack] create_iarray = Iarray.Local.create

  [%%template
  [@@@alloc a @ m = (heap @ global, stack @ local)]

  let coalesce_generic ~copy_to_local_array ~cidrs ~of_local_list_rev =
    (let cidrs = copy_to_local_array cidrs in
     Array.sort ~compare cidrs;
     (* Array.fold doesn't support local accumulator, but also we're no longer mutating
        cidrs (in fact we're dropping it). *)
     let cidrs = Iarray.unsafe_of_array__promise_no_mutation cidrs in
     let coalesced_rev =
       Iarray.Local.fold cidrs ~init:[] ~f:(fun coalesced_rev cidr -> exclave_
         reduce_back (cidr :: coalesced_rev))
     in
     of_local_list_rev coalesced_rev [@nontail])
    [@exclave_if_stack a]
  ;;

  let rec rev_list (list : t list @ local) ~(acc @ m) =
    match[@exclave_if_stack a] list with
    | [] -> acc
    | x :: xs -> rev_list xs ~acc:(x :: acc)
  ;;

  let rev_list t = rev_list t ~acc:[] [@exclave_if_stack a]

  let iarray_of_list_rev (list : t list @ local) =
    let len = List.length list in
    (let result =
       (create_iarray [@alloc a]) loopback ~len ~mutate:(fun array ->
         (List.iteri [@mode local]) list ~f:(fun i cidr -> array.(len - i - 1) <- cidr)
         [@nontail])
     in
     result)
    [@exclave_if_stack a]
  ;;

  module%template [@alloc a] Exposed = struct
    let%template[@alloc a] coalesce_list cidrs =
      coalesce_generic
        ~copy_to_local_array:copy_list_to_local_array
        ~cidrs
        ~of_local_list_rev:rev_list [@exclave_if_stack a]
    ;;

    let%template[@alloc a] coalesce_iarray cidrs =
      coalesce_generic
        ~copy_to_local_array:copy_iarray_to_local_array
        ~cidrs
        ~of_local_list_rev:iarray_of_list_rev [@exclave_if_stack a]
    ;;
  end]
end

include%template Coalesce.Exposed [@alloc a] [@@alloc a = (heap, stack)]

let%expect_test "basic complement tests" =
  let test cidr =
    match of_string cidr |> complement with
    | This cidr -> to_string cidr |> print_endline
    | Null -> print_endline "no complement"
  in
  test "127.0.0.1/32";
  test "127.0.0.0/32";
  test "127.0.1.0/32";
  test "127.0.0.0/26";
  test "84.207.206.0/28";
  test "192.168.1.0/25";
  test "0.0.0.0/0";
  [%expect
    {|
    127.0.0.0/32
    127.0.0.1/32
    127.0.1.1/32
    127.0.0.64/26
    84.207.206.16/28
    192.168.1.128/25
    no complement
    |}]
;;

module Addr_map = struct
  module Stable = Stable.Addr_map
  include Stable.V1

  [%%rederive type 'a t = (cidr * 'a) Iarray.t [@@deriving hash ~portable]]

  let of_alist_exn alist = of_unique_array (Array.of_list alist)
  let of_alist alist = Or_error.try_with (fun () -> of_alist_exn alist)
  let to_alist t = Iarray.to_list t
  let empty = Iarray.empty
  let is_empty t = Iarray.is_empty t
  let singleton cidr a = Iarray.singleton (cidr, a)
  let to_addr_set t = Iarray.map t ~f:fst
  let of_addr_set t = Iarray.map t ~f:(fun cidr -> cidr, ())
  let to_sequence t = Iarray.to_sequence t

  include
    Quickcheckable.Of_quickcheckable_filtered1 [@alert "-legacy"] [@modality portable]
      (struct
        type 'a t = (cidr * 'a) list [@@deriving quickcheck ~portable]
      end)
      (struct
        type nonrec 'a t = 'a t

        let of_quickcheckable t = Option.try_with (fun () -> of_alist_exn t)
        let to_quickcheckable t = Iarray.to_list t
      end)

  (* [t] is sorted by base address increasing.

     If an address [addr] is to match cidr [cidr], then

     [base_addr cidr <= addr <= highest_addr cidr]

     Because our cidrs are non-intersecting, for any other cidr [cidr2] either

     [highest_addr cidr2 < base_addr cidr] and so [base_addr cidr2 < base_addr cidr]

     or

     [highest_addr cidr < base_addr cidr2] and so [addr < base_addr cidr2]

     Therefore, [cidr] is the cidr with the largest [base cidr] yet still having
     [base cidr <= addr]. *)
  let find_and_call_with_arg t addr ~if_found ~if_not_found ~found_arg ~not_found_arg =
    match
      Iarray.binary_search
        t
        `Last_less_than_or_equal_to
        addr
        ~compare:(fun (cidr, _) addr -> Sockaddr.Addr.compare (base_address cidr) addr)
    with
    | None -> if_not_found not_found_arg addr
    | Some index ->
      let ((cidr, _) as pair) = Core.Iarray.unsafe_get t index in
      if does_match cidr addr
      then if_found found_arg pair
      else if_not_found not_found_arg addr
  ;;

  let mem =
    let if_found () _ = true in
    let if_not_found () _ = false in
    let found_arg = () in
    let not_found_arg = () in
    fun t addr ->
      find_and_call_with_arg t addr ~if_found ~if_not_found ~found_arg ~not_found_arg
  ;;

  let find_exn =
    let if_found () (_, value) = value in
    let if_not_found () addr =
      raise_s [%message "address not found" (addr : Sockaddr.Addr.t)]
    in
    let found_arg = () in
    let not_found_arg = () in
    fun t addr ->
      find_and_call_with_arg t addr ~if_found ~if_not_found ~found_arg ~not_found_arg
  ;;

  let find_or_null =
    let if_found () (_, value) = This value in
    let if_not_found () _ = Null in
    let found_arg = () in
    let not_found_arg = () in
    fun t addr ->
      find_and_call_with_arg t addr ~if_found ~if_not_found ~found_arg ~not_found_arg
  ;;

  let findi_exn =
    let if_found () pair = pair in
    let if_not_found () addr =
      raise_s [%message "address not found" (addr : Sockaddr.Addr.t)]
    in
    let found_arg = () in
    let not_found_arg = () in
    fun t addr ->
      find_and_call_with_arg t addr ~if_found ~if_not_found ~found_arg ~not_found_arg
  ;;

  let find =
    let if_found () (_, value) = Some value in
    let if_not_found () _ = None in
    let found_arg = () in
    let not_found_arg = () in
    fun t addr ->
      find_and_call_with_arg t addr ~if_found ~if_not_found ~found_arg ~not_found_arg
  ;;

  let findi =
    let if_found () pair = Some pair in
    let if_not_found () _ = None in
    let found_arg = () in
    let not_found_arg = () in
    fun t addr ->
      find_and_call_with_arg t addr ~if_found ~if_not_found ~found_arg ~not_found_arg
  ;;

  let find_with_default =
    let if_found () (_, value) = value in
    let if_not_found default _ = default in
    let found_arg = () in
    fun t addr ~default ->
      find_and_call_with_arg
        t
        addr
        ~if_found
        ~if_not_found
        ~found_arg
        ~not_found_arg:default
  ;;

  let find_and_call =
    let if_found f (cidr, value) = f cidr value in
    let if_not_found f addr = f addr in
    fun t addr ~if_found:found_arg ~if_not_found:not_found_arg ->
      find_and_call_with_arg t addr ~if_found ~if_not_found ~found_arg ~not_found_arg
  ;;
end

module Addr_set = struct
  module Stable = Stable.Addr_set
  include Stable.V1

  [%%rederive type t = cidr Iarray.t [@@deriving hash ~portable]]

  let empty = Iarray.empty
  let is_empty = Iarray.is_empty
  let singleton cidr = Iarray.singleton cidr
  let of_list_exn list = of_unique_array (Array.of_list list)
  let of_list list = Or_error.try_with (fun () -> of_list_exn list)
  let to_list = Iarray.to_list
  let to_sequence = Iarray.to_sequence

  include
    Quickcheckable.Of_quickcheckable_filtered [@alert "-legacy"] [@modality portable]
      (struct
        type t = cidr list [@@deriving quickcheck ~portable]
      end)
      (struct
        type nonrec t = t

        let of_quickcheckable t = Option.try_with (fun () -> of_list_exn t)
        let to_quickcheckable t = Iarray.to_list t
      end)

  let find_and_call t addr ~if_found ~if_not_found =
    match
      Iarray.binary_search t `Last_less_than_or_equal_to addr ~compare:(fun cidr addr ->
        Sockaddr.Addr.compare (base_address cidr) addr)
    with
    | None -> if_not_found addr
    | Some index ->
      let cidr = Core.Iarray.unsafe_get t index in
      if does_match cidr addr then if_found cidr else if_not_found addr
  ;;

  let rfc1918_private_address_space () =
    of_list_exn
      [ create ~base_address:(Sockaddr.Addr.of_string "10.0.0.0") ~bits:8
      ; create ~base_address:(Sockaddr.Addr.of_string "172.16.0.0") ~bits:12
      ; create ~base_address:(Sockaddr.Addr.of_string "192.168.0.0") ~bits:16
      ]
  ;;

  let mem t addr =
    find_and_call t addr ~if_found:(fun _ -> true) ~if_not_found:(fun _ -> false)
  ;;

  let find_exn t addr =
    find_and_call
      t
      addr
      ~if_found:(fun cidr -> cidr)
      ~if_not_found:(fun addr ->
        raise_s [%message "address not found" (addr : Sockaddr.Addr.t)])
  ;;

  let find t addr =
    find_and_call t addr ~if_found:(fun cidr -> Some cidr) ~if_not_found:(fun _ -> None)
  ;;

  module Sort = struct
    let octets (addr : Sockaddr.Addr.t) =
      Sockaddr.Addr.to_string addr |> String.split ~on:'.' |> List.map ~f:Int.of_string
    ;;

    let by_increasing_address_then_size (cidrs : cidr list) =
      let compare =
        Comparable.lift
          ~f:(fun cidr -> base_address cidr |> octets, bits cidr)
          (Tuple2.compare ~cmp1:(List.compare Int.compare) ~cmp2:Int.compare)
      in
      List.sort cidrs ~compare:(fun c1 c2 -> compare c1 c2)
    ;;
  end

  let deduplicate (cidrs : cidr list) =
    Sort.by_increasing_address_then_size cidrs
    |> List.fold ~init:(None, []) ~f:(fun (last_cidr, acc) next_cidr ->
      match last_cidr with
      | None -> Some next_cidr, next_cidr :: acc
      | Some last_cidr ->
        if is_subset next_cidr ~of_:last_cidr
        then Some last_cidr, acc
        else Some next_cidr, next_cidr :: acc)
    |> snd
    |> of_list_exn
  ;;

  let coalesce (cidrs : t) = coalesce_iarray cidrs

  let split (cidr : cidr) =
    match split cidr with
    | None -> failwith "cannot split a CIDR with only one address"
    | Some (cidr1, cidr2) -> cidr1, cidr2
  ;;

  let diff_cidr (cidr1 : cidr) (cidr2 : cidr) =
    let rec remove_and_join (cidr1 : cidr) (cidr2 : cidr) (others : cidr list) =
      if equal cidr1 cidr2
      then of_list others
      else (
        let child1, child2 = split cidr1 in
        if is_subset cidr2 ~of_:child1
        then remove_and_join child1 cidr2 (child2 :: others)
        else remove_and_join child2 cidr2 (child1 :: others))
    in
    if is_subset cidr2 ~of_:cidr1
    then remove_and_join cidr1 cidr2 []
    else
      Or_error.error_string
        [%string "%{to_string cidr2} is not a child of %{to_string cidr1}"]
  ;;

  let diff_exn (t : t) (cidr : cidr) =
    to_list t
    |> List.filter_map ~f:(fun cidr' ->
      if is_subset cidr' ~of_:cidr
      then None
      else if is_subset cidr ~of_:cidr'
      then Some (diff_cidr cidr' cidr)
      else Some (of_list [ cidr' ]))
    |> Or_error.all
    |> Or_error.bind ~f:(fun addr_sets -> List.concat_map addr_sets ~f:to_list |> of_list)
    |> Or_error.ok_exn
  ;;

  let%expect_test "remove_child_exn" =
    let test t1 t2 =
      diff_cidr (of_string t1) (of_string t2)
      |> Or_error.ok_exn
      |> to_list
      |> List.map ~f:to_string
      |> String.concat ~sep:"\n"
      |> print_endline
    in
    test "128.0.0.0/8" "128.0.0.0/32";
    [%expect
      {|
      128.0.0.1/32
      128.0.0.2/31
      128.0.0.4/30
      128.0.0.8/29
      128.0.0.16/28
      128.0.0.32/27
      128.0.0.64/26
      128.0.0.128/25
      128.0.1.0/24
      128.0.2.0/23
      128.0.4.0/22
      128.0.8.0/21
      128.0.16.0/20
      128.0.32.0/19
      128.0.64.0/18
      128.0.128.0/17
      128.1.0.0/16
      128.2.0.0/15
      128.4.0.0/14
      128.8.0.0/13
      128.16.0.0/12
      128.32.0.0/11
      128.64.0.0/10
      128.128.0.0/9
      |}]
  ;;
end

module%test [@name "is_subset"] _ = struct
  let is_subset_strings t ~of_ = is_subset (of_string t) ~of_:(of_string of_)
  let%test _ = is_subset_strings "10.0.0.0/8" ~of_:"0.0.0.0/0"
  let%test _ = is_subset_strings "10.0.0.0/8" ~of_:"10.0.0.0/8"
  let%test _ = is_subset_strings "10.1.2.0/24" ~of_:"10.0.0.0/8"
  let%test _ = is_subset_strings "10.1.2.0/24" ~of_:"10.1.0.0/16"
  let%test _ = is_subset_strings "10.1.2.123/32" ~of_:"10.1.2.0/1"
  let%test _ = is_subset_strings "10.1.2.123/32" ~of_:"10.1.2.0/7"
  let%test _ = is_subset_strings "10.1.2.123/32" ~of_:"10.1.2.0/14"
  let%test _ = is_subset_strings "10.1.2.123/32" ~of_:"10.1.2.0/24"
  let%test _ = not (is_subset_strings "10.0.0.0/8" ~of_:"5.0.0.0/8")
  let%test _ = not (is_subset_strings "10.1.2.0/24" ~of_:"11.0.0.0/8")
  let%test _ = not (is_subset_strings "10.1.2.0/24" ~of_:"10.0.0.0/16")
  let%test _ = not (is_subset_strings "10.1.2.123/32" ~of_:"10.1.2.124/32")
  let%test _ = not (is_subset_strings "10.0.0.0/8" ~of_:"10.0.0.0/9")
end

(* [base_address] should be the lowest address in the cidr, even if the cidr is created
   using a different sockaddr. *)
let%test_unit "base_address" =
  [%test_result: Sockaddr.Addr.t]
    (base_address (of_string "10.1.1.1/8"))
    ~expect:(Sockaddr.Addr.of_string "10.0.0.0")
;;
