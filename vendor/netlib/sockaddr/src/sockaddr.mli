@@ portable

(** [Sockaddr.t]s are combinations of IPv4 addresses and socket (port) number represented
    as an immediate. Here [t] is a 64-bit integer which has the 32 bits for IPv4 address
    and the 16 bits for port. *)

open! Core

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

(** [Addr.t] represents an IPv4 address as an ocaml 63bit integer. The lower 32bits of the
    integer value store the address, with the higher bytes storing the earlier octets. *)
module Addr : sig
  type t : immediate64 [@@deriving typerep, quickcheck]

  (** [compare] sorts [Sockaddr.Addr.t]s in the natural order you would expect. For
      example, "1.0.0.0" < "1.0.0.1" < "1.0.1.0" < "2.0.0.0". *)
  include%template Comparator.S [@modality portable] with type t := t

  include%template
    Identifiable.S
    [@mode local]
    with type t := t
     and type comparator_witness := comparator_witness

  (** [to_int_exn] and [of_int_exn] convert between [t] and an integer representing a
      32-bit IPv4 address. *)
  include Intable.S_with_zero_alloc with type t := t

  val to_int_exn : t -> int [@@zero_alloc]

  (** Like [of_int63_exn], but does not check whether the representation is valid. *)
  val unchecked_of_int63 : Int63.t -> t
  [@@zero_alloc]

  (** [matches_mask ~ip:"239.0.0.0" ~valid_bits:8] checks the IP mask "239.0.0.0/8" *)
  val matches_mask : t -> ip:string -> valid_bits:int -> bool

  (** [add_to_ip t n] return the new host by adding [n] to the ip of [t].

      It's an error if the first two octets of the IP change, e.g. 239.0.255.255 + 1
      (which would be 239.1.0.0) would raise. *)
  val add_to_ip_exn : t -> int -> t

  (** [is_multicast t] returns [true] is [t] represents a valid IPv4 multicast address *)
  val is_multicast : t -> bool

  (** Coverter to a 32-bit IPv4 representation in the lower bits of the int63. *)
  val to_int63 : t -> Int63.t

  (** Coverter to a 32-bit IPv4 representation in the lower bits of the int63. Fails if
      the higher bits are set. *)
  val of_int63_exn : Int63.t -> t

  val to_inet_addr : [ `Use_sockaddr_unix ]
  val of_inet_addr : [ `Use_sockaddr_unix ]

  (** [any] represents the standard bsd sockets [INADDR_ANY] constant, described as the
      "Address to accept any incoming messages". *)
  val any : t

  (** [broadcast] represents the standard bsd sockets [INADDR_BROADCAST] constant,
      described as the "Address to send to all hosts". *)
  val broadcast : t

  (** [localhost] represents the standard bsd sockets [INADDR_LOOPBACK] constant,
      described as the "Address to loopback in software to local host". *)
  val localhost : t

  val arg_type : t Command.Arg_type.t

  module Option : sig
    include Immediate64_option with type value := t
    include Intable.S_with_zero_alloc with type t := t

    module Stable : sig
      module V1 : sig
        type nonrec t = t [@@deriving hash, stable_witness, sexp_of ~stackify]

        include%template
          Stable_intable_comparable
          [@mode local]
          with type t := t
           and type comparator_witness = comparator_witness
      end
    end
  end

  module Stable : sig
    module V1 : sig
      type nonrec t = t [@@deriving hash, stable_witness, sexp_grammar]

      include%template
        Stable_intable_comparable
        [@mode local]
        with type t := t
         and type comparator_witness = comparator_witness

      include Equal.S with type t := t
      include Stringable.S with type t := t
    end
  end

  module Mcast : sig
      type addr
      type t = private addr

      include%template Comparator.S [@modality portable] with type t := t

      include
        Identifiable with type t := t and type comparator_witness := comparator_witness

      include%template Sexplib0.Sexpable.Sexp_of [@alloc stack] with type t := t

      include Intable with type t := t

      module Option : sig
        include Immediate64_option with type value := t

        include%template Sexplib0.Sexpable.Sexp_of [@alloc stack] with type t := t

        module Stable : sig
          module V1 : sig
            type nonrec t = t [@@deriving hash, stable_witness]

            include
              Stable_intable_comparable
              with type t := t
               and type comparator_witness = comparator_witness
          end
        end
      end

      val to_addr : t -> addr
      val of_addr : addr -> Option.t
      val of_addr_exn : addr -> t

      (** The special 24-bit mac address prefix for multicast packets. *)
      val mac_address_prefix_for_multicast : int

      (** Concatenates the bottom 23 bits of the IP4 multicast address with the
          [mac_address_prefix_for_multicast].There is a many-to-one mapping from class D
          (multicast) IPv4 addresses to MAC addresses. *)
      val to_mac_address : t -> Mac_address.t

      val arg_type : t Command.Arg_type.t

      module Stable : sig
        module V1 : sig
          type nonrec t = t [@@deriving hash, stable_witness]

          include
            Stable_intable_comparable
            with type t := t
             and type comparator_witness = comparator_witness
        end
      end
    end
    with type addr := t
end

type t : immediate64 [@@deriving compare ~localize, typerep, sexp_of ~stackify]

include%template Comparator.S [@modality portable] with type t := t

include%template
  Identifiable
  [@mode local]
  with type t := t
   and type comparator_witness := comparator_witness

(** Maximum length of [to_string t] for any [t]. *)
val max_length_as_string : int

(** [unsafe_as_string_to_iobuf_poke] writes [t] to an [Iobuf.t] as a string. For any given
    [t], its output is identical to [to_string t]. Returns the number of bytes written. *)
val unsafe_as_string_to_iobuf_poke
  :  pos:int
  -> t
  -> (read_write, _, Iobuf.global) Iobuf.t
  -> int

val quickcheck_generator : t Quickcheck.Generator.t @@ nonportable

(** [to_int_exn] and [of_int_exn] roundtrip -- they convert between [t] and its internal
    representation. [to_int_exn] is guaranteed to succeed; [of_int_exn] might fail if the
    int does not satisfy constraints required by the internal representation. *)
include Intable.S_with_zero_alloc with type t := t

(** Like [of_int63_exn], but does not check whether the representation is valid. *)
val unchecked_of_int63 : Int63.t -> t
[@@zero_alloc]

val create : addr:Addr.t -> port:int -> t

(** [create_unchecked ~addr ~port] eliminate dynamic checks on the port range and utilizes
    only the lower 16 bits. *)

val create_unchecked : addr:Addr.t -> port:int -> t

(** [of_iobuf_positions] reads a [t] from an [Iobuf.t] (assumes both the addr and port are
    stored big endian as is standard in networking) *)
val of_iobuf_positions
  :  ([> read ], _, Iobuf.global) Iobuf.t @ local
  -> addr_pos:int
  -> port_pos:int
  -> t

(** Like [of_iobuf_positions], but doesn't check bounds when accessing the iobuf. *)
val unsafe_of_iobuf_positions
  :  ([> read ], _, Iobuf.global) Iobuf.t @ local
  -> addr_pos:int
  -> port_pos:int
  -> t

val addr : t -> Addr.t [@@zero_alloc]
val port : t -> int [@@zero_alloc]
val to_host_and_port : t -> Host_and_port.t
val of_host_and_port_by_ip_only_exn : Host_and_port.t -> t
val to_unix_sockaddr : [ `Use_sockaddr_unix ]
val of_unix_sockaddr_exn : [ `Use_sockaddr_unix ]

module Syscall_result : sig end [@@deprecated "[since 2021-07] Use [Sockaddr_unix]"]

module (Mcast
  @@ nonportable) : sig @@ portable
    type sockaddr
    type t = private sockaddr [@@deriving typerep]

    include%template Comparator.S [@modality portable] with type t := t

    include%template
      Identifiable
      [@mode local]
      with type t := t
       and type comparator_witness := comparator_witness

    include%template Sexplib0.Sexpable.Sexp_of [@alloc stack] with type t := t

    include Intable with type t := t

    module Option : sig
      include Immediate64_option with type value := t

      include%template Sexplib0.Sexpable.Sexp_of [@alloc stack] with type t := t

      module Stable : sig
        module V1 : sig
          type nonrec t = t [@@deriving hash, stable_witness]

          include
            Stable_intable_comparable
            with type t := t
             and type comparator_witness = comparator_witness

          include%template Sexplib0.Sexpable.Sexp_of [@alloc stack] with type t := t
        end
      end
    end

    module (Addr @@ nonportable) = Addr.Mcast

    val create : addr:Addr.t -> port:int -> t
    val addr : t -> Addr.t
    val port : t -> int
    val to_sockaddr : t -> sockaddr
    val of_sockaddr : sockaddr -> Option.t
    val of_sockaddr_exn : sockaddr -> t
    val with_port : t -> int -> t

    module Stable : sig
      (** Follows the sexp serialization rules of Sockaddr.Stable.V2. *)
      module V1 : sig
        type nonrec t = t [@@deriving hash, stable_witness, sexp_grammar]

        include%template
          Stable_intable_comparable
          [@mode local]
          with type t := t
           and type comparator_witness = comparator_witness

        (* This is the only stable type module that implements stringable. This was done
           for convenience rather than as a design direction. Do not duplicate this in
           other types. *)
        include Stringable.S with type t := t
      end
    end

    val arg_type : t Command.Arg_type.t @@ nonportable
  end
  with type sockaddr := t

module Stable : sig
  (** Note that [V2.t_of_sexp] support two formats - both the atom [127.0.0.1:100] an the
      sexp list [(127.0.0.1 100)] are accepted. [V2.sexp_of_t] produces [127.0.0.1:100]. *)
  module V2 : sig
    type nonrec t = t [@@deriving hash, stable_witness, sexp_grammar, equal ~localize]

    include%template
      Stable_intable_comparable
      [@mode local]
      with type t := t
       and type comparator_witness = comparator_witness

    include Stringable.S with type t := t
  end

  (** Note that [V1.t_of_sexp] support two formats - both the atom [127.0.0.1:100] an the
      sexp list [(127.0.0.1 100)] are accepted. [V1.sexp_of_t] produces [(127.0.0.1 100)].
      This behavior was chosen for consistency with [Host_and_port.t]. *)
  module V1 : sig
    type nonrec t = t [@@deriving hash]

    include%template Stable_intable_comparable [@mode local] with type t := t
  end
end

module Option : sig
  include Immediate64_option with type value := t
  include Intable with type t := t

  (* [Sockaddr.Option.Stable.V1] uses the sexp format(s) of [Sockaddr.Stable.V2]. *)
  module Stable : sig
    module V1 : sig
      type nonrec t = t [@@deriving hash, sexp_grammar, stable_witness, equal ~localize]

      include%template
        Stable_intable_comparable
        [@mode local]
        with type t := t
         and type comparator_witness = comparator_witness
    end
  end
end

module Bind_to : sig
  type sockaddr := t

  module Addr : sig
    type t = private
      | Any
      | Address of Addr.t
    [@@deriving sexp_of]

    val any : t
    val localhost : t

    (* Creates an [Address], specifying a static address to bind to. Raises if given
       [0.0.0.0] (for which [any] should be called) or [255.255.255.255], which is the
       broadcast address and not a valid address to bind to *)
    val address : Addr.t -> t
    val does_match : t -> Addr.t -> bool
    val to_addr : t -> Addr.t

    (** Converts a [Sockaddr.Addr.t] to a {!t}, mapping [0.0.0.0] to {!Any}, raising on
        [255.255.255.255], and mapping all other addresses to {!Address}. *)
    val of_addr_exn : Addr.t -> t

    module Stable : sig
      module V1 : sig
        type nonrec t = t [@@deriving sexp_grammar]

        include Stable_with_witness with type t := t
      end
    end
  end

  module Port : sig
    type t = private
      | Ephemeral
      | Static of int
    [@@deriving sexp_of]

    val ephemeral : t

    (* Creates a [Static] port, raising if the input is outside the valid static port
       range [1, 65535] *)
    val static : int -> t
    val to_int : t -> int

    (** Converts an [int] to a {!t}, mapping [0] to {!ephemeral}. Raises for inputs
        outside the valid port range [0, 65535] *)
    val of_int_exn : int -> t

    module Stable : sig
      module V1 : sig
        type nonrec t = t [@@deriving sexp_grammar]

        include Stable_with_witness with type t := t
      end
    end
  end

  (** Maps a [Sockaddr.t] to an [Addr.t] and [Port.t], following the same conventions as
      [Addr.of_addr_exn] and [Port.of_int_exn]. *)
  val of_sockaddr_exn : sockaddr -> Addr.t * Port.t
end

val arg_type : t Command.Arg_type.t @@ nonportable
val anon_param : ?prefix:string -> unit -> t Command.Param.t @@ nonportable

(** The value 0.0.0.0:0 *)
val zero : t
