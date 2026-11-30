open! Core
open Bonsai_web

(** A data source produces a filtered list of suggestions given a query.
    [~query_for_suggestions] controls which items are fetched/filtered. *)
type 'a t =
  query_for_suggestions:string Bonsai.t -> Bonsai.graph @ local -> 'a list Bonsai.t

module For_internal : sig
  (** Internal implementation shared with [skyline_typeahead_fast_data_source].
      [to_iarray_mapi] must pass each element's index in the resulting array to its
      callback. *)
  val incremental_cached_filter
    :  items:'collection Bonsai.t
    -> query_for_suggestions:string Bonsai.t
    -> to_search_string:('elt -> string)
    -> to_iarray_mapi:
         ('out. 'collection -> f:(int -> 'elt -> 'out) @ local -> 'out iarray)
    -> Bonsai.graph @ local
    -> 'elt iarray Bonsai.t

  val merge_with_fallback
    :  filtered:'elt iarray Bonsai.t
    -> fallback_items:(query:string -> 'elt list) Bonsai.t option
    -> max_suggestions:int option
    -> query_for_suggestions:string Bonsai.t
    -> 'elt list Bonsai.t
end

type ('a, 'collection) create_client_side :=
  to_search_string:('a -> string)
  -> ?fallback_items:(query:string -> 'a list) Bonsai.t
  -> ?max_suggestions:int
  -> 'collection Bonsai.t
  -> 'a t

(** Data source backed by a list with client-side fuzzy matching.

    [~to_search_string] is used for filtering and scoring (ordering) results. Shorter
    strings win ties, and then the original input order is used.

    [?fallback_items] produces extra items from the current query that are appended after
    all filtered results. Use this for "create new" actions (e.g. "Add email:
    foo@bar.com") where items are derived from the query text rather than selected from
    the list.

    [?max_suggestions] caps the total number of suggestions shown in the dropdown.
    Fallback items count toward the cap and take precedence over scored results — e.g.
    with [~max_suggestions:5] and 2 fallback items, at most 3 scored results are shown.
    When omitted, all matching suggestions are shown.

    The list data source avoids scoring the list for an empty query, and caches fuzzy
    matches for the previous query so extending a query filters the previous result set
    rather than rescanning every item.

    Filtering is synchronous and never uses a web worker. For worker-backed filtering of
    large inputs, use [Skyline_typeahead_fast_data_source] from the
    [skyline.typeahead_fast_data_source] library. *)
val create_from_list : ('a, 'a list) create_client_side

(** [create_from_iarray] behaves identically to [create_from_list], but avoids internally
    converting the input to an iarray. Prefer it when the input is already an iarray or
    can be converted cheaply (e.g.
    [Set.to_array set |> Iarray.unsafe_of_array__promise_no_mutation]). *)
val create_from_iarray : ('a, 'a iarray) create_client_side

(** Data source backed by a server-side RPC. [fetch] is expected to come from
    [Rpc_effect.Rpc.dispatcher] and should return a list of matching items. Results are
    throttled so only the latest query is in-flight. The server is responsible for
    filtering and ranking; [create_from_rpc] displays items in the order returned. Fuzzy
    match highlighting is still applied client-side based on [~highlight]. *)
val create_from_rpc
  :  ?on_error:('a list Or_error.t -> unit Effect.t) Bonsai.t
  -> fetch:(string -> 'a list Or_error.t Effect.t) Bonsai.t
  -> unit
  -> 'a t
