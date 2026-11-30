open! Core
open! Private_skyline_prelude

type 'a t = 'a Skyline_picker_v2.Typeahead_controller.Data_source.t

let default_worker_threshold = 10_000

let create_from_iarray
  ~to_search_string
  ?fallback_items
  ?max_suggestions
  ?(worker_threshold = default_worker_threshold)
  items
  : 'a t
  =
  fun ~query_for_suggestions (local_ graph) ->
  let filtered =
    Local_data_source.of_iarray
      ~items
      ~query_for_suggestions
      ~to_search_string
      ~max_suggestions
      ~worker_threshold
      graph
  in
  Local_data_source.merge_with_fallback filtered ~fallback_items graph
;;

let create_from_list
  ~to_search_string
  ?fallback_items
  ?max_suggestions
  ?(worker_threshold = default_worker_threshold)
  items
  : 'a t
  =
  fun ~query_for_suggestions (local_ graph) ->
  let filtered =
    Local_data_source.of_list
      ~items
      ~query_for_suggestions
      ~to_search_string
      ~max_suggestions
      ~worker_threshold
      graph
  in
  Local_data_source.merge_with_fallback filtered ~fallback_items graph
;;
