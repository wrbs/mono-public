module Int63_as_option = struct
  open! Core

  let none = Int63.min_value
  let is_none t = Int63.equal t none
  let is_some t = not (is_none t)
  let unchecked_value x = x
  let value t ~default = Bool.select (is_none t) default t
  let value_exn ~message t = if is_none t then raise_s (Atom message) else t

  module Optional_syntax = struct
    module Optional_syntax = struct
      let is_none = is_none
      let unsafe_value = unchecked_value
    end
  end
end

module Stable = struct
  open Core.Core_stable

  let decimal_of_string str =
    let module String = Core.String in
    for i = 0 to String.length str - 1 do
      match str.[i] with
      | '0' .. '9' -> ()
      | _ -> assert false
    done;
    int_of_string str
  ;;

  module Addr = struct
    module V1 = struct
      include struct
        type t = Int63.V1.t
        [@@deriving
          compare ~localize ~portable
          , bin_io ~localize ~portable
          , stable_witness
          , equal ~localize]
      end

      type t : immediate64 = Core.Int63.t [@@deriving typerep, hash]

      let ipv4_mask = Core.Int63.of_int64_trunc 0xffff_ffffL
      let is_valid_repr addr = Core.Int63.O.(addr land lnot ipv4_mask = zero)
      let to_int63 t = t

      let of_int63_exn addr =
        (* check the lower 32bits *)
        if not (is_valid_repr addr) then failwith "Address should only use 32bits.";
        addr
      ;;

      let of_int_exn addr =
        let addr = Core.Int63.of_int addr in
        of_int63_exn addr
      ;;

      let[@inline] [@zero_alloc] to_int_exn t = Core.Int63.to_int_exn t

      (* IPv4 multicast addresses are defined by the msb pattern of 1110 (0xe). *)
      let is_multicast t =
        Core.Int63.O.(
          t land Core.Int63.of_int64_trunc 0xf000_0000L
          = Core.Int63.of_int64_trunc 0xe000_0000L)
      ;;

      let any = Core.Int63.zero (* 0.0.0.0 *)
      let broadcast = Core.Int63.of_int64_trunc 0xff_ff_ff_ffL (* 255.255.255.255 *)
      let localhost = Core.Int63.of_int64_trunc 0x7f_00_00_01L (* 127.0.0.1 *)

      let%template[@alloc a = (heap, stack)] to_string =
        (Net_stringable.To_string.ip_to_string [@alloc a])
      ;;

      let poke_a_dot buf ~pos =
        Iobuf.Unsafe.Poke.char buf ~pos '.';
        1
      ;;

      let unsafe_as_string_to_iobuf_poke t ~pos:pos0 buf =
        let open Core.Int63.O in
        let a = (t lsr 24) land Core.Int63.of_int 0xff |> Core.Int63.to_int_exn in
        let b = (t lsr 16) land Core.Int63.of_int 0xff |> Core.Int63.to_int_exn in
        let c = (t lsr 8) land Core.Int63.of_int 0xff |> Core.Int63.to_int_exn in
        let d = t land Core.Int63.of_int 0xff |> Core.Int63.to_int_exn in
        let open Core.Int.O in
        let pos = pos0 in
        let pos = pos + Iobuf.Unsafe.Poke.decimal ~pos buf a in
        let pos = pos + poke_a_dot ~pos buf in
        let pos = pos + Iobuf.Unsafe.Poke.decimal ~pos buf b in
        let pos = pos + poke_a_dot ~pos buf in
        let pos = pos + Iobuf.Unsafe.Poke.decimal ~pos buf c in
        let pos = pos + poke_a_dot ~pos buf in
        let pos = pos + Iobuf.Unsafe.Poke.decimal ~pos buf d in
        pos - pos0
      ;;

      let of_string s = Net_stringable.Of_string.ip_of_string s

      include%template
        Sexpable.Of_stringable.V1 [@alloc stack] [@modality portable] (struct
          type nonrec t = t

          let%template[@alloc a = (heap, stack)] to_string = (to_string [@alloc a])
          let of_string = of_string
        end)

      include%template Comparator.V1.Make [@modality portable] (struct
          type nonrec t = t [@@deriving compare ~localize, sexp_of]
        end)

      include%template Comparable.V1.With_stable_witness.Make [@modality portable] (struct
          type nonrec t = t
          [@@deriving compare ~localize, sexp, bin_io ~localize ~portable, stable_witness]

          type nonrec comparator_witness = comparator_witness

          let comparator = comparator
        end)
    end

    module Option = struct
      module V1 = struct
        type t = Int63.V1.t
        [@@deriving bin_io ~localize ~portable, compare ~localize, stable_witness]

        [%%rederive
          type t : immediate64 = Core.Int63.t [@@deriving hash ~portable, typerep]]

        include Int63_as_option

        let%test "none value is invalid as Addr.t" =
          (* As long as [none] is an invalid [Addr.t], [is_none] will be false for all
             [Addr.t] values and we can default to an [unchecked_some]. *)
          not (V1.is_valid_repr none)
        ;;

        let some_is_representable (_ : V1.t) = true
        let some (value : V1.t) = value

        let%template[@alloc a = (heap, stack)] to_option t =
          if is_none t then None else Some t [@exclave_if_stack a]
        ;;

        let of_option = function
          | Some (t : V1.t) -> t
          | None -> none
        ;;

        (* Never raises in 64 bit systems. *)
        let[@inline] [@zero_alloc] to_int_exn i = Core.Int63.to_int_exn i
        let[@inline] [@zero_alloc] to_int63 i = Core.Fn.id i

        let of_int63_exn x =
          if is_none x || V1.is_valid_repr x
          then x
          else
            Core.failwithf
              "Sockaddr.Addr.Option.of_int_exn: invalid argument %#Lx"
              (Core.Int63.to_int64 x)
              ()
        ;;

        let of_int_exn i =
          let i = Core.Int63.of_int i in
          of_int63_exn i
        ;;

        let%template[@alloc a = (heap, stack)] sexp_of_t t =
          (let o = (to_option [@alloc a]) t in
           [%sexp (o : V1.t option)] [@alloc a])
          [@exclave_if_stack a]
        ;;

        let t_of_sexp sexp = [%of_sexp: V1.t option] sexp |> of_option

        include%template Comparator.V1.Make [@modality portable] (struct
            type nonrec t = t [@@deriving compare ~localize, sexp_of]
          end)

        include%template
          Comparable.V1.With_stable_witness.Make [@modality portable] (struct
            type nonrec t = t
            [@@deriving
              compare ~localize, sexp, bin_io ~localize ~portable, stable_witness]

            type nonrec comparator_witness = comparator_witness

            let comparator = comparator
          end)
      end
    end

    module Mcast = struct
      module V1 = struct
        module Addr = V1

        module Without_comparable = struct
          type t = Addr.t
          [@@deriving bin_io ~localize ~portable, compare ~localize, hash, stable_witness]

          let[@cold] raise_invariant addr =
            Base.raise_s
              [%message "Sockaddr.Addr.Mcast: not a multicast address" ~_:(addr : Addr.t)]
          ;;

          let%template[@mode m = (global, local)] to_addr t = t

          let of_addr addr =
            match Addr.is_multicast addr with
            | true -> Option.V1.some addr
            | false -> Option.V1.none
          ;;

          let of_addr_exn addr =
            match Addr.is_multicast addr with
            | true -> addr
            | false -> raise_invariant addr
          ;;

          let of_int_exn int = of_addr_exn (Addr.of_int_exn int)
          let of_int63_exn int = of_addr_exn (Addr.of_int63_exn int)
          let of_string string = of_addr_exn (Addr.of_string string)
          let t_of_sexp sexp = of_addr_exn (Addr.t_of_sexp sexp)
          let to_int_exn t = Addr.to_int_exn (to_addr t)
          let to_int63 t = Addr.to_int63 (to_addr t)
          let to_string t = Addr.to_string (to_addr t)

          let%template[@alloc a @ m = (heap_global, stack_local)] sexp_of_t (t @ m) =
            (Addr.sexp_of_t [@alloc a]) ((to_addr [@mode m]) t) [@exclave_if_stack a]
          ;;

          let mac_address_prefix_for_multicast = 0x01_00_5E

          let[@inline] to_mac_address (t : t) =
            let bottom_23_bits = Core.Int63.(of_int 0x7F_FF_FF land t) in
            Mac_address.of_int63_exn
              Core.Int63.(
                of_int Core.Int.(mac_address_prefix_for_multicast lsl 24)
                lor bottom_23_bits)
          ;;

          include%template Comparator.V1.Make [@modality portable] (struct
              type nonrec t = t [@@deriving compare ~localize, sexp_of]
            end)
        end

        include%template
          Comparable.V1.With_stable_witness.Make [@modality portable] (Without_comparable)

        include Without_comparable
      end

      module Option = struct
        module V1 = struct
          module Mcast = V1
          module Addr_option = Option.V1

          module Without_comparable = struct
            type t = Addr_option.t
            [@@deriving
              bin_io ~localize ~portable, compare ~localize, hash, typerep, stable_witness]

            let none = Addr_option.none
            let some t = Addr_option.some t
            let some_is_representable t = Addr_option.some_is_representable t
            let of_option option = Addr_option.of_option option

            let%template[@alloc a = (heap, stack)] to_option t =
              (Addr_option.to_option [@alloc a]) t [@exclave_if_stack a]
            ;;

            let t_of_sexp sexp = [%of_sexp: Mcast.t option] sexp |> of_option

            let%template[@alloc a = (heap, stack)] sexp_of_t t =
              (let o = (to_option [@alloc a]) t in
               [%sexp (o : Mcast.t option)] [@alloc a])
              [@exclave_if_stack a]
            ;;

            let to_addr_option t = t

            let of_addr_option t =
              match%optional.Addr_option t with
              | Some addr -> some (Mcast.of_addr_exn addr)
              | None -> none
            ;;

            let of_int_exn int = of_addr_option (Addr_option.of_int_exn int)
            let of_int63_exn int = of_addr_option (Addr_option.of_int63_exn int)
            let to_int_exn t = Addr_option.to_int_exn (to_addr_option t)
            let to_int63 t = Addr_option.to_int63 (to_addr_option t)

            include%template Comparator.V1.Make [@modality portable] (struct
                type nonrec t = t [@@deriving compare ~localize, sexp_of]
              end)
          end

          include%template
            Comparable.V1.With_stable_witness.Make [@modality portable]
              (Without_comparable)

          include Without_comparable
        end
      end
    end
  end

  module V1 = struct
    include struct
      type t = Int63.V1.t
      [@@deriving
        bin_io ~localize ~portable, compare ~localize, stable_witness, equal ~localize]
    end

    type t : immediate64 = Core.Int63.t [@@deriving hash, typerep]

    let[@inline] [@zero_alloc] to_int_exn i = Core.Int63.to_int_exn i
    let[@inline] [@zero_alloc] to_int63 i = Core.Fn.id i

    let[@inline always] is_valid_repr x =
      let open Core.Int63.O in
      (* host host port *)
      x land Core.Int63.of_int64_trunc 0x7fff_0000_0000_0000L = zero
    ;;

    let[@cold] sockaddr_of_int_failure () =
      failwith "Invalid integer representation of sockaddr."
    ;;

    let of_int63_exn x =
      if not (is_valid_repr x) then sockaddr_of_int_failure ();
      x
    ;;

    let of_int_exn x =
      let x = Core.Int63.of_int_exn x in
      of_int63_exn x
    ;;

    let[@cold] sockaddr_create_failure () = failwith "Port should only use 16bits."

    let[@inline always] create ~addr ~port =
      (* check the lower 16bits *)
      if not (port land lnot 0xffff = 0) then sockaddr_create_failure ();
      Core.Int63.O.((addr lsl 16) lor Core.Int63.of_int_exn port)
    ;;

    let[@inline always] create_unchecked ~addr ~port =
      (* Utilize only the lower 16bits *)
      let port = Core.Int63.of_int_exn (port land 0xffff) in
      Core.Int63.O.((addr lsl 16) lor port)
    ;;

    module type Peek =
      Iobuf.Peek_common with type ('r, 's, 'l) iobuf := ('r, 's, 'l) Iobuf.t

    let[@inline] of_iobuf_positions' (module Peek : Peek) (local_ buf) ~addr_pos ~port_pos
      =
      let addr = Peek.uint32_be buf ~pos:addr_pos in
      let port = Peek.uint16_be buf ~pos:port_pos in
      Core.Int63.O.((Core.Int63.of_int_exn addr lsl 16) lor Core.Int63.of_int_exn port)
    ;;

    let[@inline] of_iobuf_positions (local_ buf) ~addr_pos ~port_pos =
      of_iobuf_positions' (module Iobuf.Peek) buf ~addr_pos ~port_pos
    ;;

    let[@inline] unsafe_of_iobuf_positions (local_ buf) ~addr_pos ~port_pos =
      of_iobuf_positions' (module Iobuf.Unsafe.Peek) buf ~addr_pos ~port_pos
    ;;

    let[@inline] [@zero_alloc] addr t = Core.Int63.O.(t lsr 16)

    let[@inline] [@zero_alloc] port t =
      Core.Int63.O.(t land Core.Int63.of_int 0xffff) |> Core.Int63.to_int_exn
    ;;

    module Z = struct
      include Int

      let%template[@alloc a = (heap, stack)] to_string = Core.Int.to_string
    end

    let%template[@alloc a = (heap, stack)] to_string t =
      [%string.alloc "%{addr t#Addr.V1}:%{port t#Z}"] [@alloc a] [@exclave_if_stack a]
    ;;

    let max_length_as_string =
      Core.String.length (to_string (create ~addr:Addr.V1.broadcast ~port:0xffff))
    ;;

    let unsafe_as_string_to_iobuf_poke ~pos:pos0 t buf =
      let pos = pos0 in
      let pos = pos + Addr.V1.unsafe_as_string_to_iobuf_poke ~pos (addr t) buf in
      let pos =
        pos
        +
        (Iobuf.Unsafe.Poke.char ~pos buf ':';
         1)
      in
      let pos = pos + Iobuf.Unsafe.Poke.decimal ~pos buf (port t) in
      pos - pos0
    ;;

    let of_string str =
      try
        match Core.String.split str ~on:':' with
        | [ addr_str; port_str ] ->
          let addr = Addr.V1.of_string addr_str in
          let port = decimal_of_string port_str in
          create ~addr ~port
        | _ -> assert false
      with
      | _ -> failwith (Printf.sprintf "Sockaddr.of_string: invalid argument %S" str)
    ;;

    let%template[@alloc a = (heap, stack)] sexp_of_t t =
      Sexp.V1.List
        [ ([%sexp (addr t : Addr.V1.t)] [@alloc a]); ([%sexp (port t : int)] [@alloc a]) ]
      [@exclave_if_stack a]
    ;;

    let t_of_sexp = function
      | Sexp.V1.Atom str -> of_string str
      | Sexp.V1.List [ addr_sexp; port_sexp ] ->
        let addr = [%of_sexp: Addr.V1.t] addr_sexp in
        let port = [%of_sexp: int] port_sexp in
        create ~addr ~port
      | Sexp.V1.List _ -> failwith "Sockaddr.t_of_sexp: expected two-element list"
    ;;

    let t_sexp_grammar : t Sexplib0.Sexp_grammar.t =
      { untyped =
          Union
            [ [%sexp_grammar: string].untyped; [%sexp_grammar: Addr.V1.t * int].untyped ]
      }
    ;;

    include%template Comparator.V1.Make [@modality portable] (struct
        type nonrec t = t [@@deriving compare ~localize, sexp_of]
      end)

    include%template Comparable.V1.With_stable_witness.Make [@modality portable] (struct
        type nonrec t = t
        [@@deriving compare ~localize, sexp, bin_io ~localize ~portable, stable_witness]

        type nonrec comparator_witness = comparator_witness

        let comparator = comparator
      end)
  end

  module V2 = struct
    include V1

    let%template[@alloc a = (stack, heap)] sexp_of_t t =
      Sexp.V1.Atom ((to_string [@alloc a]) t) [@exclave_if_stack a]
    ;;

    include%template Comparator.V1.Make [@modality portable] (struct
        type nonrec t = t [@@deriving compare ~localize, sexp_of]
      end)

    include%template Comparable.V1.With_stable_witness.Make [@modality portable] (struct
        type nonrec t = t
        [@@deriving compare ~localize, sexp, bin_io ~localize ~portable, stable_witness]

        type nonrec comparator_witness = comparator_witness

        let comparator = comparator
      end)
  end

  module Option = struct
    module V1 = struct
      include struct
        type t = Int63.V1.t
        [@@deriving bin_io ~localize ~portable, compare ~localize, stable_witness]
      end

      type t : immediate64 = Core.Int63.t [@@deriving hash, typerep, equal ~localize]

      include Int63_as_option

      let%test "none value is invalid as Sockaddr.t" =
        (* As long as [none] is an invalid [Addr.t], [is_none] will be false for all
           [Addr.t] values and we can default to an [unchecked_some]. *)
        not (V2.is_valid_repr none)
      ;;

      let some (x : V2.t) = x
      let some_is_representable (_ : V2.t) = true

      let%template[@alloc a = (heap, stack)] to_option t =
        if is_none t then None else Some t [@exclave_if_stack a]
      ;;

      let of_option = function
        | Some (t : V1.t) -> t
        | None -> none
      ;;

      (* Never raises in 64 bit systems. *)
      let[@inline] [@zero_alloc] to_int_exn i = Core.Int63.to_int_exn i
      let[@inline] [@zero_alloc] to_int63 i = Core.Fn.id i

      let of_int63_exn x =
        if is_none x || V2.is_valid_repr x
        then x
        else
          Core.failwithf
            "Sockaddr.Option.of_int_exn: invalid argument %#Lx"
            (Core.Int63.to_int64 x)
            ()
      ;;

      let of_int_exn i =
        let i = Core.Int63.of_int i in
        of_int63_exn i
      ;;

      let%template[@alloc a = (heap, stack)] sexp_of_t t =
        (let o = (to_option [@alloc a]) t in
         [%sexp (o : V2.t option)] [@alloc a])
        [@exclave_if_stack a]
      ;;

      let t_of_sexp sexp = [%of_sexp: V2.t option] sexp |> of_option
      let t_sexp_grammar = Sexplib0.Sexp_grammar.coerce [%sexp_grammar: V2.t option]

      include%template Comparator.V1.Make [@modality portable] (struct
          type nonrec t = t [@@deriving compare ~localize, sexp_of]
        end)

      include%template Comparable.V1.With_stable_witness.Make [@modality portable] (struct
          type nonrec t = t
          [@@deriving compare ~localize, sexp, bin_io ~localize ~portable, stable_witness]

          type nonrec comparator_witness = comparator_witness

          let comparator = comparator
        end)
    end
  end

  module Mcast = struct
    module V1 = struct
      module Sockaddr = V2

      module Without_comparable = struct
        type sockaddr = Sockaddr.t [@@deriving compare ~localize, sexp_of]

        type t = Sockaddr.t
        [@@deriving
          bin_io ~localize ~portable
          , compare ~localize
          , sexp_of ~stackify
          , hash
          , stable_witness
          , typerep
          , sexp_grammar]

        let has_mcast_addr sockaddr = Addr.V1.is_multicast (Sockaddr.addr sockaddr)

        let[@cold] raise_invariant sockaddr =
          Base.raise_s
            [%message "Sockaddr.Mcast: not a multicast address" ~_:(sockaddr : sockaddr)]
        ;;

        let to_sockaddr t = t

        let of_sockaddr sockaddr =
          match has_mcast_addr sockaddr with
          | false -> Option.V1.none
          | true -> Option.V1.some sockaddr
        ;;

        let of_sockaddr_exn sockaddr =
          match has_mcast_addr sockaddr with
          | true -> sockaddr
          | false -> raise_invariant sockaddr
        ;;

        let t_of_sexp sexp = [%of_sexp: Sockaddr.t] sexp |> of_sockaddr_exn
        let of_string s = Sockaddr.of_string s |> of_sockaddr_exn
        let to_string s = Sockaddr.to_string s
        let port = Sockaddr.port
        let addr = Sockaddr.addr
        let to_int63 = Sockaddr.to_int63
        let[@inline] [@zero_alloc] to_int_exn s = Sockaddr.to_int_exn s
        let of_int63_exn int = Sockaddr.of_int63_exn int |> of_sockaddr_exn
        let of_int_exn int = Sockaddr.of_int_exn int |> of_sockaddr_exn

        include%template Comparator.V1.Make [@modality portable] (struct
            type nonrec t = t [@@deriving compare ~localize, sexp_of]
          end)
      end

      include%template
        Comparable.V1.With_stable_witness.Make [@modality portable] (Without_comparable)

      include Without_comparable
    end

    module Option = struct
      module V1 = struct
        module Mcast = V1
        module Sockaddr_option = Option.V1

        module Without_comparable = struct
          type t = Sockaddr_option.t
          [@@deriving
            bin_io ~localize ~portable, compare ~localize, hash, typerep, stable_witness]

          let none = Sockaddr_option.none
          let some t = Sockaddr_option.some t
          let some_is_representable t = Sockaddr_option.some_is_representable t
          let of_option option = Sockaddr_option.of_option option

          let%template[@alloc a = (heap, stack)] to_option t =
            (Sockaddr_option.to_option [@alloc a]) t [@exclave_if_stack a]
          ;;

          let t_of_sexp sexp = [%of_sexp: Mcast.t option] sexp |> of_option

          let%template[@alloc a = (heap, stack)] sexp_of_t t =
            (let o = (to_option [@alloc a]) t in
             [%sexp (o : Mcast.t option)] [@alloc a])
            [@exclave_if_stack a]
          ;;

          let to_sockaddr_option t = t

          let of_sockaddr_option_exn t =
            match%optional.Sockaddr_option t with
            | Some sockaddr -> some (Mcast.of_sockaddr_exn sockaddr)
            | None -> none
          ;;

          let of_int_exn int = of_sockaddr_option_exn (Sockaddr_option.of_int_exn int)
          let of_int63_exn int = of_sockaddr_option_exn (Sockaddr_option.of_int63_exn int)
          let to_int_exn t = Sockaddr_option.to_int_exn (to_sockaddr_option t)
          let to_int63 t = Sockaddr_option.to_int63 (to_sockaddr_option t)

          include%template Comparator.V1.Make [@modality portable] (struct
              type nonrec t = t [@@deriving compare ~localize, sexp_of]
            end)
        end

        include%template
          Comparable.V1.With_stable_witness.Make [@modality portable] (Without_comparable)

        include Without_comparable
      end
    end
  end

  module Bind_to = struct
    module Addr = struct
      module V1 = struct
        type t =
          | Any
          | Address of Addr.V1.t
        [@@deriving
          compare ~localize
          , bin_io ~localize ~portable
          , sexp
          , sexp_grammar
          , stable_witness]

        let%expect_test "digest" =
          print_endline [%bin_digest: t];
          [%expect {| 6ce5cd6c8c68c2fc39d5229852b17a07 |}]
        ;;

        include%template Comparator.V1.Make [@modality portable] (struct
            type nonrec t = t [@@deriving compare ~localize, sexp_of]
          end)
      end
    end

    module Port = struct
      module V1 = struct
        type t =
          | Ephemeral
          | Static of int
        [@@deriving
          compare ~localize
          , bin_io ~localize ~portable
          , sexp
          , sexp_grammar
          , stable_witness]

        let%expect_test "digest" =
          print_endline [%bin_digest: t];
          [%expect {| 3035edf3941cb0221c9022bc7161d1b0 |}]
        ;;

        include%template Comparator.V1.Make [@modality portable] (struct
            type nonrec t = t [@@deriving compare ~localize, sexp_of]
          end)
      end
    end
  end
end

open Core

module type%template
  [@mode m = (global, local)]
  Stable_intable_comparable = sig
  @@ portable
  type t [@@deriving sexp ~stackify]

  include Comparator.S [@modality portable] with type t := t

  include
    Stable_comparable.With_stable_witness.V1
    [@mode m]
    with type t := t
     and type comparator_witness := comparator_witness

  include Intable with type t := t

  val to_int63 : t -> Int63.t
  val of_int63_exn : Int63.t -> t
end

module type%template [@mode m = (local, global)] Immediate64_option = sig @@ portable
  include Immediate_option.S_int63

  include%template Comparator.S [@modality portable] with type t := t

  include
    Identifiable.S
    [@mode m]
    with type t := t
     and type comparator_witness := comparator_witness

  include%template Sexplib0.Sexpable.Sexp_of [@alloc stack] with type t := t

  include Equal.S [@mode m] with type t := t
end

module Addr = struct
  module Stable = Stable.Addr

  module T = struct
    include Stable.V1

    let module_name = "Sockaddr.Addr"
    let project_32bits n = Int63.O.(n land Int63.of_int64_trunc 0xffff_ffffL)
    let to_inet_addr = `Use_sockaddr_unix
    let of_inet_addr = `Use_sockaddr_unix
    let zero_last_n_bits v ~n = Int63.O.((v lsr n) lsl n)

    let matches_mask t ~ip ~valid_bits =
      let zerobits = 32 - valid_bits in
      Int63.equal
        (project_32bits (zero_last_n_bits t ~n:zerobits))
        (project_32bits (of_string ip))
    ;;

    let[@cold] add_to_ip_exn_failure () =
      failwith "Sockaddr.Addr.add_to_ip_exn: first two octets cannot change"
    ;;

    let add_to_ip_exn t int =
      let open Int63.O in
      let x = t + Int63.of_int int in
      (* checks that the first two octects don't change. *)
      if not
           (t land Int63.of_int64_trunc 0xffff_0000L
            = x land Int63.of_int64_trunc 0xffff_0000L)
      then add_to_ip_exn_failure ();
      project_32bits x
    ;;

    let%template arg_type = (Command.Arg_type.create [@mode portable]) of_string
  end

  include T

  let[@inline] [@zero_alloc] unchecked_of_int63 (t : Int63.t) : t = t

  include%template
    Identifiable.Make_using_comparator [@mode local] [@modality portable] (T)

  (* Restore the direct comparisons shadowed by [Comparable] *)
  include Int63.Replace_polymorphic_compare

  let quickcheck_generator =
    let%map.Base_quickcheck.Generator.Portable i =
      Int63.gen_incl Int63.zero Int63.((one lsl 32) - one)
    in
    of_int63_exn i
  ;;

  let quickcheck_observer = Base_quickcheck.Observer.int63
  let quickcheck_shrinker = Base_quickcheck.Shrinker.atomic

  module Option = struct
    module Stable = Stable.Option

    module T = struct
      include Stable.V1

      [%%rederive type t = Stable.V1.t [@@deriving typerep, stable_witness]]

      include%template Sexpable.To_stringable [@modality portable] (Stable.V1)

      let module_name = "Sockaddr.Addr.Option"

      include struct
        open Int63_as_option
        module Optional_syntax = Optional_syntax

        let is_some = is_some
        let is_none = is_none
        let value = value
        let unchecked_value = unchecked_value

        let value_exn =
          value_exn ~message:"[Sockaddr.Addr.Option.value_exn]: given [none]"
        ;;
      end
    end

    include T

    include%template
      Identifiable.Make_using_comparator [@mode local] [@modality portable] (T)

    (* Restore the direct comparisons shadowed by [Comparable] *)
    include Int63.Replace_polymorphic_compare
  end

  module Mcast = struct
    module Stable = Stable.Mcast
    module Current = Stable.V1

    include%template
      Identifiable.Make_using_comparator [@mode local] [@modality portable] (struct
        include Current

        let module_name = "Sockaddr.Addr.Mcast"
      end)

    include Current.Without_comparable

    let%template arg_type = (Command.Arg_type.create [@mode portable]) of_string

    module Option = struct
      module Stable = Stable.Option
      module Current = Stable.V1
      include Current.Without_comparable

      [%%rederive type t = Current.t [@@deriving typerep, stable_witness]]

      include%template Sexpable.To_stringable [@modality portable] (Current)

      include%template
        Identifiable.Make_using_comparator [@mode local] [@modality portable] (struct
          include Current

          let of_string = of_string
          let to_string = to_string
          let module_name = "Sockaddr.Addr.Mcast.Option"
        end)

      include struct
        open Int63_as_option
        module Optional_syntax = Optional_syntax

        let is_some = is_some
        let is_none = is_none
        let value = value
        let unchecked_value = unchecked_value

        let value_exn =
          value_exn ~message:"[Sockaddr.Addr.Mcast.Option.value_exn]: given [none]"
        ;;
      end
    end
  end
end

module T = struct
  include Stable.V2

  let to_host_and_port t =
    Host_and_port.create ~host:(Addr.to_string (addr t)) ~port:(port t)
  ;;

  let of_host_and_port_by_ip_only_exn hp =
    let addr = Addr.of_string (Host_and_port.host hp) in
    let port = Host_and_port.port hp in
    create ~addr ~port
  ;;

  let module_name = "Sockaddr"
end

include T

let[@inline] [@zero_alloc] unchecked_of_int63 (t : Int63.t) : t = t

include%template Identifiable.Make_using_comparator [@mode local] [@modality portable] (T)

(* Restore the direct comparisons shadowed by [Comparable] *)
include Int63.Replace_polymorphic_compare

let quickcheck_generator =
  let open Quickcheck.Let_syntax in
  let%bind addr = Addr.quickcheck_generator in
  let%bind port = Int.gen_uniform_incl 0 ((1 lsl 16) - 1) in
  return (create ~addr ~port)
;;

let to_unix_sockaddr = `Use_sockaddr_unix
let of_unix_sockaddr_exn = `Use_sockaddr_unix

module Syscall_result = struct end

module Option = struct
  module Stable = Stable.Option

  module T = struct
    include Stable.V1

    [%%rederive type t = Stable.V1.t [@@deriving typerep, stable_witness]]

    include%template Sexpable.To_stringable [@modality portable] (Stable.V1)

    let module_name = "Sockaddr.Option"

    include struct
      open Int63_as_option
      module Optional_syntax = Optional_syntax

      let is_some = is_some
      let is_none = is_none
      let value = value
      let unchecked_value = unchecked_value
      let value_exn = value_exn ~message:"[Sockaddr.Option.value_exn]: given [none]"
    end
  end

  include T

  include%template
    Identifiable.Make_using_comparator [@mode local] [@modality portable] (T)

  (* Restore the direct comparisons shadowed by [Comparable] *)
  include Int63.Replace_polymorphic_compare
end

module Mcast = struct
  module Stable = Stable.Mcast
  module Current = Stable.V1

  module T = struct
    include Current

    [%%rederive type nonrec t = Current.t [@@deriving hash ~portable, typerep]]

    include%template Sexpable.To_stringable [@modality portable] (Current)

    let module_name = "Sockaddr.Mcast"
  end

  include T

  include%template
    Identifiable.Make_using_comparator [@mode local] [@modality portable] (T)

  let create = create

  module Option = struct
    module Stable = Stable.Option
    module Current = Stable.V1

    module T = struct
      include Current

      [%%rederive type t = Current.t [@@deriving typerep, stable_witness]]

      include%template Sexpable.To_stringable [@modality portable] (Current)

      let module_name = "Sockaddr.Mcast.Option"

      include struct
        open Int63_as_option
        module Optional_syntax = Optional_syntax

        let is_some = is_some
        let is_none = is_none
        let value = value
        let unchecked_value = unchecked_value

        let value_exn =
          value_exn ~message:"[Sockaddr.Mcast.Option.value_exn]: given [none]"
        ;;
      end
    end

    include T

    include%template
      Identifiable.Make_using_comparator [@mode local] [@modality portable] (T)
  end

  module Addr = Addr.Mcast

  let with_port t p = create ~addr:(addr t) ~port:p
  let arg_type = Command.Arg_type.create of_string
end

module Bind_to = struct
  module Addr = struct
    module Stable = Stable.Bind_to.Addr
    module Current = Stable.V1
    include Current

    let does_match t addr =
      match t with
      | Any -> true
      | Address bind_addr -> Addr.equal addr bind_addr
    ;;

    let any = Any

    let address addr =
      (* [man 7 ip] says that for historical reasons, binding to [inaddr_broadcast] is
         equivalent to binding to [inaddr_any]. *)
      if Addr.(equal addr any || equal addr broadcast)
      then
        failwithf
          !"Sockaddr.Bind_to.Addr.address: use [Any], not [Address %{Addr}]"
          addr
          ()
      else Address addr
    ;;

    let localhost = address Addr.localhost

    let to_addr = function
      | Any -> Addr.any
      | Address addr -> addr
    ;;

    let of_addr_exn addr =
      if Addr.(equal addr broadcast)
      then
        failwith
          "Sockaddr.Bind_to.Addr.of_addr_exn: binding to the broadcast address is not \
           supported"
      else if Addr.(equal addr any)
      then Any
      else Address addr
    ;;
  end

  module Port = struct
    module Stable = Stable.Bind_to.Port
    module Current = Stable.V1
    include Current

    let ephemeral = Ephemeral

    let static port =
      let open Int.O in
      if port = 0
      then failwith "Sockaddr.Bind_to.Port.static: use [Ephemeral], not [Static 0]."
      else if port < 0 || port > 65535
      then
        raise_s
          [%message "Sockaddr.Bind_to.Port.static: illegal port number" ~_:(port : int)]
      else Static port
    ;;

    let to_int = function
      | Ephemeral -> 0
      | Static port -> port
    ;;

    let of_int_exn = function
      | 0 -> Ephemeral
      | port -> static port
    ;;
  end

  let of_sockaddr_exn s =
    let a, p = addr s, port s in
    Addr.of_addr_exn a, Port.of_int_exn p
  ;;
end

let arg_type = Command.Arg_type.create of_string

let anon_param ?(prefix = "") () =
  Command.Param.anon (Command.Param.( %: ) (prefix ^ "HOST:PORT") arg_type)
;;

let zero = create ~addr:Addr.any ~port:0
