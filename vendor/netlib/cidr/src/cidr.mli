@@ portable

(** [Cidr.t] represents a CIDR, i.e., a range of IPv4 addresses determined by some binary
    prefix. The representation is chosen to work efficiently on 64-bit machines. *)
open Core

(** [immediate64] allows OCaml to optimize uses of this type. *)
type t : immediate64 [@@deriving hash, quickcheck]

type cidr := t

include Identifiable.S [@mode local] [@modality portable] with type t := t

val create : base_address:Sockaddr.Addr.t -> bits:int -> t
val base_address : t -> Sockaddr.Addr.t

(** Creates a [/32] cidr representing a single IP *)
val singleton : Sockaddr.Addr.t -> t

(** the number of ip addresses contained in the Cidr, equal to [2 ^ (32 - (bits t))] *)
val size : t -> int

(** Returns the maximum address in the Cidr, typically used for broadcasts *)
val broadcast_address : t -> Sockaddr.Addr.t

val bits : t -> int
val does_match : t -> Sockaddr.Addr.t -> bool
val all_matching_addresses : t -> Sockaddr.Addr.t Sequence.t
val loopback : t
val multicast : t

(** Same as 0.0.0.0/0 *)
val all_ips : t

val of_unix_cidr : [ `Use_cidr_unix ]
val to_unix_cidr : [ `Use_cidr_unix ]
val is_subset : t -> of_:t -> bool

(** True if the CIDR is a single /32 address. *)
val is_single_ip : t -> bool

val are_disjoint : t -> t -> bool

(** Construct a new [Cidr.t] by decreasing the number of bits. The [bits] argument must be
    less than or equal to [bits t]. *)
val mask_off : t -> bits:int -> t

(** Returns the other "half" of a [t] that, combined with the original, results in a [t]
    with a bit mask one less than the original's. Returns [Null] if the input is
    0.0.0.0/0. *)
val complement : t -> t or_null

(** Returns the netmask of [t]. *)
val netmask : t -> Sockaddr.Addr.t

(** Splits a cidr into two disjoint complementary cidrs such that their union is the
    original cidr. Returns [None] iff [t] is a single IP address. *)
val split : t -> (t * t) option

(** Returns the last address in the CIDR (i.e. the highest IP that matches the CIDR) *)
val last_address : t -> Sockaddr.Addr.t

(** Returns all of the Cidr blocks which contain [t], including [t] itself. (e.g. The
    supernets of 64.0.0.0/2 are
    {0 .0.0.0/0, 0.0.0.0/1, 64.0.0.0/2}
    ) *)
val supernets : t -> t list

val arg_type : t Command.Arg_type.t

(** Converts an arbitrary base and netmask to the equivalent sequence of CIDRs. The
    generated CIDRs are compact and in order. *)
val cidrs_of_netmask : base:Sockaddr.Addr.t -> mask:Sockaddr.Addr.t -> t Sequence.t

[%%template:
[@@@alloc a @ m = (heap @ global, stack @ local)]

(** The following functions generate a minimal collection of [Cidr.t]s that cover the
    exact same address space as the input collection, sorted by base address. *)

val%template coalesce_list : t list @ m -> t list @ m [@@alloc a]
val%template coalesce_iarray : t iarray @ m -> t iarray @ m [@@alloc a]]

(** Represents a set of IPv4 addresses using a collection of disjoint CIDRs. Designed for
    compact representation and fast lookup. *)
module Addr_set : sig
  type t : immutable_data [@@deriving compare ~localize, quickcheck, hash, sexp_of]

  include Invariant.S with type t := t

  val empty : t
  val is_empty : t -> bool
  val singleton : cidr -> t

  (** Fails if the given CIDRs are not mutually disjoint. *)
  val of_list : cidr list -> t Or_error.t

  val of_list_exn : cidr list -> t
  val to_list : t -> cidr list
  val to_sequence : t -> cidr Sequence.t
  val mem : t -> Sockaddr.Addr.t -> bool
  val find : t -> Sockaddr.Addr.t -> cidr option
  val find_exn : t -> Sockaddr.Addr.t -> cidr

  (** Private address space defined by RFC1918. (i.e. 10.0.0.0/8, 172.16.0.0/12 ,
      192.168.0.0/16 *)
  val rfc1918_private_address_space : unit -> t

  val find_and_call
    :  t
    -> Sockaddr.Addr.t
    -> if_found:(cidr -> 'a)
    -> if_not_found:(Sockaddr.Addr.t -> 'a)
    -> 'a

  (** Given a list of [cidr]s, remove any [cidr]s that are a subset of other elements in
      the list. Functionally, this results in a disjoint list of [t]s that has the exact
      same included IP addresses as the original list. *)
  val deduplicate : cidr list -> t

  (** Given a [t], merge any [cidr]s which can be expressed with a smaller number of bits.
      For example, 127.0.0.0/32 and 127.0.0.1/32 can be expressed as 127.0.0.0/31. *)
  val coalesce : t -> t

  (** Given a [t] T and argument [cidr] C, does two things:
      1. For any [cidr] C_P in T containing C, removes C_P from T and adds a list of
         [cidr]s C_L such that C :: C_L is a disjoint list of [cidr]s that together
         contain all addrs in C_P.
      2. For any [cidr] C_C in T contained by C, removes C_C from T. *)
  val diff_exn : t -> cidr -> t

  module Stable : sig
    module V1 : Stable_without_comparator_with_witness with type t = t
  end
end

(** Represents a map from IPv4 addresses to arbitrary values, represented using disjoint
    CIDRs as keys. Designed for compact representation and fast lookup. *)
module Addr_map : sig
  type 'a t : immutable_data with 'a
  [@@deriving compare ~localize, quickcheck, hash, sexp_of]

  include Invariant.S1 with type 'a t := 'a t

  val empty : 'a t
  val is_empty : _ t -> bool
  val singleton : cidr -> 'a -> 'a t

  (** Fails if the given CIDRs are not mutually disjoint. *)
  val of_alist : (cidr * 'a) list -> 'a t Or_error.t

  val of_alist_exn : (cidr * 'a) list -> 'a t
  val to_alist : 'a t -> (cidr * 'a) list
  val of_addr_set : Addr_set.t -> unit t
  val to_addr_set : _ t -> Addr_set.t
  val map : 'a t -> f:('a -> 'b) -> 'b t
  val mapi : 'a t -> f:(cidr -> 'a -> 'b) -> 'b t
  val to_sequence : 'a t -> (cidr * 'a) Sequence.t
  val mem : _ t -> Sockaddr.Addr.t -> bool
  val find : 'a t -> Sockaddr.Addr.t -> 'a option
  val find_or_null : 'a t -> Sockaddr.Addr.t -> 'a or_null
  val find_exn : 'a t -> Sockaddr.Addr.t -> 'a
  val findi : 'a t -> Sockaddr.Addr.t -> (cidr * 'a) option
  val findi_exn : 'a t -> Sockaddr.Addr.t -> cidr * 'a
  val find_with_default : 'a t -> Sockaddr.Addr.t -> default:'a -> 'a

  val find_and_call
    :  'a t
    -> Sockaddr.Addr.t
    -> if_found:(cidr -> 'a -> 'b)
    -> if_not_found:(Sockaddr.Addr.t -> 'b)
    -> 'b

  module Stable : sig
    module V1 : Stable1_with_witness with type 'a t = 'a t
  end
end

module Stable : sig
  module V1 : sig
    type nonrec t = t [@@deriving hash, sexp_grammar]

    include
      Stable_int63able_with_witness
      with type t := t
       and type comparator_witness = comparator_witness

    include Sexplib0.Sexpable.Sexp_of [@alloc stack] with type t := t
  end
end
