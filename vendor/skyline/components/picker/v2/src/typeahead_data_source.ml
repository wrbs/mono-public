open! Core
open! Private_skyline_prelude

type 'a t =
  query_for_suggestions:string Bonsai.t -> Bonsai.graph @ local -> 'a list Bonsai.t

module For_internal = struct
  let incremental_cached_filter
    (type collection elt)
    ~items
    ~query_for_suggestions
    ~to_search_string
    ~(to_iarray_mapi : 'out. collection -> f:(int -> elt -> 'out) @ local -> 'out iarray)
    (graph @ local)
    =
    Incremental_cached_filter.component
      ~items
      ~query_for_suggestions
      ~to_search_string
      ~to_iarray_mapi
      graph
  ;;

  let merge_with_fallback
    ~filtered
    ~fallback_items
    ~max_suggestions
    ~query_for_suggestions
    =
    let fallback_items =
      match fallback_items with
      | None -> Bonsai.return []
      | Some fallback_items ->
        let%arr fallback_items and query_for_suggestions in
        let fallback_items = fallback_items ~query:query_for_suggestions in
        (match max_suggestions with
         | None -> fallback_items
         | Some n -> List.take fallback_items n)
    in
    let%arr filtered and fallback_items in
    (* How many ranked results fit after reserving slots for fallback items *)
    let num_filtered_to_take =
      match max_suggestions with
      | None -> Iarray.length filtered
      | Some n ->
        let num_fallback = List.length fallback_items in
        Int.clamp_exn ~min:0 ~max:(Iarray.length filtered) (n - num_fallback)
    in
    let mutable suggestions = fallback_items in
    (* Prepend the selected prefix in reverse index order so consing preserves its
       ranking. *)
    for i = num_filtered_to_take - 1 downto 0 do
      suggestions <- Iarray.unsafe_get filtered i :: suggestions
    done;
    suggestions
  ;;
end

let create_client_side
  (type collection item)
  ~(to_iarray_mapi : 'out. collection -> f:(int -> item -> 'out) @ local -> 'out iarray)
  ~to_search_string
  ?fallback_items
  ?max_suggestions
  (items : collection Bonsai.t)
  : item t
  =
  fun ~query_for_suggestions (local_ graph) ->
  let filtered =
    For_internal.incremental_cached_filter
      ~items
      ~query_for_suggestions
      ~to_search_string
      ~to_iarray_mapi
      graph
  in
  For_internal.merge_with_fallback
    ~filtered
    ~fallback_items
    ~max_suggestions
    ~query_for_suggestions
;;

let create_from_iarray ~to_search_string ?fallback_items ?max_suggestions items : 'a t =
  create_client_side
    ~to_iarray_mapi:Iarray.mapi
    ~to_search_string
    ?fallback_items
    ?max_suggestions
    items
;;

let create_from_list ~to_search_string ?fallback_items ?max_suggestions items : 'a t =
  create_client_side
    ~to_iarray_mapi:Iarray.of_list_mapi
    ~to_search_string
    ?fallback_items
    ?max_suggestions
    items
;;

let create_from_rpc ?on_error ~fetch () : 'a t =
  fun ~query_for_suggestions (local_ graph) ->
  let on_error =
    match on_error with
    | Some on_error -> on_error
    | None -> Bonsai.return (fun (_ : _ Or_error.t) -> Effect.Ignore)
  in
  let fetched_items =
    Bonsai_kernel_throttle.effect_throttle
      (let%arr query_for_suggestions and fetch and on_error in
       query_for_suggestions, fetch, on_error)
      ~equal:(fun (query_for_suggestions, fetch, _) (query_for_suggestions', fetch', _) ->
        String.equal query_for_suggestions query_for_suggestions'
        && phys_equal fetch fetch')
      ~wait:Time_ns.Span.zero
      ~effect:
        (Bonsai.return (fun (query, fetch, on_error) ->
           let%bind.Effect result = fetch query in
           let%bind.Effect () =
             match result with
             | Error _ -> on_error result
             | Ok _ -> Effect.Ignore
           in
           Effect.return result))
      graph
  in
  match%arr fetched_items with
  | None | Some (Error _) -> []
  | Some (Ok items) -> items
;;
