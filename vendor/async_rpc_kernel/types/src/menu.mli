@@ portable

open Core

(*_ Menu lives outside of versioned RPC to avoid ciruclar dependencies *)

(** A [Menu.t] represents the RPCs implemented by a peer. In v3 of the async-rpc protocol,
    menus are sent between peers as part of the handshake, and these menus also optionally
    include {!Rpc_shapes.Just_digests.t} of the rpcs. As of v12 of the protocol, menus may
    also include the {!Rpc_kind.t} of every rpc. *)
type t : mutable_data [@@deriving equal ~localize, globalize, sexp_of]

module With_kinds : sig
  (** A [With_kinds.t] is a [Menu.t] that carries the {!Rpc_kind.t} of every entry (i.e.
      [includes_kinds] is true). Menus we construct with kinds have this guarantee. Menus
      received from a peer have it only if the peer actually sent kinds, which requires
      protocol version >= 12, but even then the peer may send a menu without kinds. e.g.:
      - an implementation that doesn't send the v4 menu format (as of this writing,
        [Async_rpc_zero] sends [Metadata_v2] even on v12 connections)
      - a menu obtained via the legacy [__Versioned_rpc.Menu] rpc

      Use [of_menu] to recover this from a plain [Menu.t], and upcast with [(t :> Menu.t)]
      to use the ordinary [Menu] accessors *)

  type menu := t
  type nonrec t = private menu [@@deriving sexp_of]

  (** Returns [This] iff the menu carries kinds (see [includes_kinds]). *)
  val of_menu : menu -> t or_null

  (** Construct a menu from a list of rpcs and their kinds (but no shape digests). *)
  val of_supported_rpcs_and_kinds : (Description.t * Rpc_kind.t) list -> t

  (** Construct a menu from a list of rpcs, kinds, and shape digests. Raises if the
      constructor of some digest disagrees with the corresponding kind. *)
  val of_supported_rpcs_and_shapes
    :  (Description.t * Rpc_kind.t * Rpc_shapes.Just_digests.t) list
    -> t

  (** Returns a list of supported rpcs alongside the kind of each *)
  val supported_rpcs_and_kinds : t -> (Description.t * Rpc_kind.t) list
end

(** Construct a menu from a list of rpcs. But note this menu won’t know anything about the
    kinds or the digests/types of the rpcs. *)
val of_supported_rpcs
  :  Description.t list
  -> rpc_shapes:[ `Unknown ]
  -> kinds:[ `Unknown ]
  -> t

(** The name of the rpc to request the menu *)
val version_menu_rpc_name : string

module With_kinds_and_digests_in_sexp : sig
  (** Alternative sexp printer which shows the digest of every version, along with its
      kind when the menu carries kinds (unlike [sexp_of_t], the kind is never inferred
      from the digests, so a [kind] field appears iff [includes_kinds] is true). *)

  type nonrec t = t [@@deriving sexp_of]
end

(** Finds what rpcs are supported. Constructs a new list on every call *)
val supported_rpcs : t -> Description.t list

(** Finds which versions of a particular rpc are supported. Constructs a new set on every
    call *)
val supported_versions : t -> rpc_name:string -> Int.Set.t

val get : t -> int -> Description.t Modes.Global.t or_null @ local
val index : t -> Description.t @ local -> int or_null @ local

(** Like [index]; takes the parts of a [Description.t] separately, and the tag does not
    need to be globalized. *)
val index_of_parts : t -> tag:string @ local -> version:int @ local -> int or_null @ local

(** Checks if a given rpc appears in the menu *)
val mem : t -> Description.t @ local -> bool

val includes_shape_digests : t -> bool

(** Whether this menu carries the [Rpc_kind.t] of its entries *)
val includes_kinds : t -> bool

(** Find the shape of the entry in the menu for the given rpc description. Returns [Null]
    if and only if there is no entry. If the shape is unknown (due to the peer not
    supporting the latest rpc protocol version), [This Unknown] is returned. *)
val shape_digests : t -> Description.t @ local -> Rpc_shapes.Just_digests.t or_null

(** Similar to [supported_versions] but specific for the usecase of finding an RPC to
    execute. Unlike the roughly equivalent code,
    [Set.inter from_set (supported_versions menu ~rpc_name) |> Set.max_elt], this does not
    construct a new [Set.t] on every call. *)

val highest_available_version
  :  t
  -> rpc_name:string
  -> from_sorted_array:int array
  -> (int, [ `Some_versions_but_none_match | `No_rpcs_with_this_name ]) Result.t @ local
[@@zero_alloc]

(** Helper function for both-convert rpcs. Gives nice error messages. *)
val highest_shared_version
  :  rpc_name:string
  -> callee_menu:t
  -> caller_versions:Core.Int.Set.t
  -> int Or_error.t

(** Test if there is an rpc with this name with some version in the menu *)
val has_some_versions : t -> rpc_name:string -> bool

(** [check_digests_consistent t1 t2] returns whether shape digests are consistent for all
    rpcs with matching names and versions between the two menus. There is an error if
    there is a digest mismatch, either of the two menus do not [includes_shape_digests],
    or an rpc that shows up in both menus has an [Unknown] shape digest. *)
val check_digests_consistent : t -> t -> unit Or_error.t

module Stable : sig
  module V1 : sig
    val version : int

    type query = unit [@@deriving bin_io]
    type response = (string * int) list [@@deriving bin_io, equal ~localize, sexp_of]

    val response_of_model : Description.t list -> response
  end

  module V2 : sig
    val version : int

    type query = unit [@@deriving bin_io ~localize]

    type response = (Description.t * Rpc_shapes.Just_digests.t) list
    [@@deriving bin_io ~localize, equal ~localize, globalize, sexp_of]

    val bin_read_response__local : response Bin_prot.Read.reader__local
  end

  module V3 : sig
    val version : int

    type query = unit [@@deriving bin_io ~localize]

    type response : mutable_data
    [@@deriving bin_io ~localize, equal ~localize, globalize, sexp_of]

    val bin_read_response__local : response Bin_prot.Read.reader__local
    val to_v2_response : response -> V2.response or_null
  end

  module V4 : sig
    val version : int

    type query = unit [@@deriving bin_io ~localize]

    type response = t
    [@@deriving bin_io ~localize, equal ~localize, globalize, sexp_of, stable_witness]

    val bin_read_response__local : response Bin_prot.Read.reader__local
    val to_v3_response : response -> V3.response
  end
end

(** Used for the {!Versioned_rpc.Menu} rpc. Sorts the response and raises on duplicate
    entries. *)
val of_v1_response : Stable.V1.response -> t

(** Used for the v3 protocol handshake. Sorts the response. *)
val of_v2_response : Stable.V2.response -> t

(** Raises on malformed menus. *)
val of_v3_response : Stable.V3.response -> t

(** Raises on malformed menus. *)
val of_v4_response : Stable.V4.response -> t

module For_testing : sig
  (** Constructs [Stable.V4.response] without checking the invariants so tests can
      exercise how malformed menus are rejected. *)
  val create_response_unchecked
    :  descriptions:Description.t array
    -> kinds:Rpc_kind.t array or_null
    -> digests:Rpc_shapes.Just_digests.t array or_null
    -> Stable.V4.response
end
