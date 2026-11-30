open! Core
open Bonsai_web

(** Scores and filters items asynchronously in a web worker.

    Like
    {!Skyline_picker_v2.Typeahead_controller.Data_source.For_internal.incremental_cached_filter},
    extending the query filters previous results instead of all items.

    Unlike that filter, an enclosing {!Bonsai.with_model_resetter} reset preserves the
    index, results, and generation counter. The worker survives the reset, so items are
    not re-indexed. Results stay until the query or items change. *)
val component
  :  items:'a iarray Bonsai.t
  -> max_suggestions:int option
  -> query_for_suggestions:string Bonsai.t
  -> to_search_string:('a -> string)
  -> Bonsai.graph @ local
  -> 'a iarray Bonsai.t
