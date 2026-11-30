open! Core
open! Private_skyline_prelude
module Data_source = Skyline_picker_v2.Typeahead_controller.Data_source

type 'a t =
  { filtered : 'a iarray Bonsai.t
  ; query_for_suggestions : string Bonsai.t
  ; max_suggestions : int option
  }

let create
  (type collection elt)
  ~length
  ~(to_iarray_mapi : 'out. collection -> f:(int -> elt -> 'out) @ local -> 'out iarray)
  ~is_iarray
  ~(items : collection Bonsai.t)
  ~to_search_string
  ~query_for_suggestions
  ~max_suggestions
  ~worker_threshold
  (graph @ local)
  : elt t
  =
  let use_worker =
    let%arr items in
    length items >= worker_threshold
  in
  { query_for_suggestions
  ; max_suggestions
  ; filtered =
      (match%sub use_worker with
       | false ->
         Data_source.For_internal.incremental_cached_filter
           ~items
           ~query_for_suggestions
           ~to_search_string
           ~to_iarray_mapi
           graph
       | true ->
         Bonsai.delay graph ~f:(fun (graph @ local) ->
           let items : elt iarray Bonsai.t =
             match is_iarray with
             | Some (T : (collection, elt iarray) Type_equal.t) -> items
             | None ->
               let%arr items in
               to_iarray_mapi items ~f:(fun _ item -> item)
           in
           (* Keep the worker and its index active after the first search, including
              across model resets. Recreating the backend would lose its cached index. *)
           let started, set_started = Bonsai.state ~reset:Fn.id false graph in
           let needs_worker =
             let%arr query_for_suggestions and started in
             started || not (String.is_empty (String.strip query_for_suggestions))
           in
           (* An empty query preserves input order. Do not start a worker or transfer its
              index until there is something to score. *)
           match%sub [%lazy] needs_worker with
           | false -> items
           | true ->
             Bonsai.Edge.lifecycle
               ~on_activate:
                 (let%arr set_started in
                  set_started true)
               graph;
             Worker_filter.component
               ~items
               ~max_suggestions
               ~query_for_suggestions
               ~to_search_string
               graph))
  }
;;

let of_iarray
  ~items
  ~to_search_string
  ~query_for_suggestions
  ~max_suggestions
  ~worker_threshold
  (graph @ local)
  : 'a t
  =
  create
    ~length:Iarray.length
    ~to_iarray_mapi:Iarray.mapi
    ~is_iarray:(Some T)
    ~items
    ~to_search_string
    ~query_for_suggestions
    ~max_suggestions
    ~worker_threshold
    graph
;;

let of_list
  ~items
  ~to_search_string
  ~query_for_suggestions
  ~max_suggestions
  ~worker_threshold
  (graph @ local)
  : 'a t
  =
  create
    ~length:List.length
    ~to_iarray_mapi:Iarray.of_list_mapi
    ~is_iarray:None
    ~items
    ~to_search_string
    ~query_for_suggestions
    ~max_suggestions
    ~worker_threshold
    graph
;;

let merge_with_fallback
  { filtered; query_for_suggestions; max_suggestions }
  ~fallback_items
  (_ : Bonsai.graph @ local)
  =
  Data_source.For_internal.merge_with_fallback
    ~filtered
    ~fallback_items
    ~max_suggestions
    ~query_for_suggestions
;;
