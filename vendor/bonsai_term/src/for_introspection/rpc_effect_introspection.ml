open! Core
open Bonsai_introspection_protocol
module Or_no_sexp_of_provided = Rpc_effect_protocol.Or_no_sexp_of_provided
module Effect = Ui_effect

(* A native port of [lib/bonsai/web/for_introspection/rpc_effect_introspection.ml] for
   [Bonsai_term]. *)

let get_id = Effect.of_thunk Rpc_effect_protocol.Rpc_id.create
let queue : Rpc_effect_protocol.Event.t Queue.t = Queue.create ()
let is_recording_ref = ref false
let is_recording () = !is_recording_ref
let set_recording recording = is_recording_ref := recording

let pop_events () =
  let events = Queue.to_list queue in
  Queue.clear queue;
  List.map events ~f:Rpc_effect_protocol.Event.Stable.of_latest
;;

let should_record_effect = Effect.of_thunk is_recording

let maybe_record_event (event : Rpc_effect_protocol.Event.t lazy_t) =
  match is_recording () with
  | false -> ()
  | true -> Capture_queue.enqueue queue (force event)
;;

let send_and_track_rpc
  ~rpc_kind
  ~get_current_time
  ~sexp_of_query
  ~sexp_of_response
  ~path
  ~send_rpc:actually_send_rpc
  ~query
  ~get_response
  ~response_to_event
  ~here
  =
  let open Effect.Let_syntax in
  let%bind.Effect id = get_id in
  let%bind start_time = get_current_time in
  let start_event =
    lazy
      (let query =
         match sexp_of_query with
         | None -> Or_no_sexp_of_provided.No_sexp_of_provided
         | Some sexp_of_query ->
           Or_no_sexp_of_provided.Sexp_of_provided (sexp_of_query query)
       in
       Rpc_effect_protocol.Event.V1.Started
         { id; rpc_kind; start_time; query; path; here = Some here })
  in
  maybe_record_event start_event;
  let%bind response = actually_send_rpc (query, Some id) in
  let%bind end_time = get_current_time in
  let duration = Time_ns.diff end_time start_time in
  let () =
    maybe_record_event (response_to_event response ~id ~duration ~sexp_of_response)
  in
  Effect.return (get_response response)
;;

let send_and_track_rpc_from_poller
  ~rpc_kind
  ~get_current_time
  ~sexp_of_query
  ~sexp_of_response
  ~path
  ~send_rpc:actually_send_rpc
  ~get_response
  ~query
  ~here
  =
  send_and_track_rpc
    ~here
    ~rpc_kind
    ~get_current_time
    ~sexp_of_query
    ~sexp_of_response
    ~path
    ~send_rpc:actually_send_rpc
    ~get_response:(function
      | Bonsai.Effect_throttling.Poll_result.Aborted ->
        Bonsai.Effect_throttling.Poll_result.Aborted
      | Finished x -> Finished (Or_error.map ~f:get_response x))
    ~query
    ~response_to_event:(fun response ~id ~duration ~sexp_of_response ->
      match (response : 'response Or_error.t Bonsai.Effect_throttling.Poll_result.t) with
      | Aborted -> lazy (Rpc_effect_protocol.Event.V1.Aborted { id; duration })
      | Finished response ->
        lazy
          (let response =
             Or_error.map response ~f:(fun response ->
               match sexp_of_response with
               | None -> Or_no_sexp_of_provided.No_sexp_of_provided
               | Some sexp_of_response -> Sexp_of_provided (sexp_of_response response))
           in
           Finished { id; duration; response }))
;;

let send_and_track_rpc_from_dispatch
  ~rpc_kind
  ~get_current_time
  ~sexp_of_query
  ~sexp_of_response
  ~path
  ~send_rpc:actually_send_rpc
  ~get_response
  ~query
  ~here
  =
  send_and_track_rpc
    ~here
    ~rpc_kind
    ~get_current_time
    ~sexp_of_query
    ~sexp_of_response
    ~path
    ~send_rpc:actually_send_rpc
    ~query
    ~get_response:(fun x -> Or_error.map ~f:get_response x)
    ~response_to_event:(fun response ~id ~duration ~sexp_of_response ->
      lazy
        (let response =
           Or_error.map response ~f:(fun response ->
             match sexp_of_response with
             | None -> Or_no_sexp_of_provided.No_sexp_of_provided
             | Some sexp_of_response -> Sexp_of_provided (sexp_of_response response))
         in
         Rpc_effect_protocol.Event.V1.Finished { id; duration; response }))
;;

let last_sent_tracing_event_id = ref None
let tracing_event_id_to_rpc_id = Int63.Table.create ()

(* Tracing event IDs of ignored RPC events.

   Events that are ignored include [Polling_state_rpc]'s [Cancel_ongoing] and
   [Forget_client] messages. *)
let ignored_tracing_event_ids : Int63.Hash_set.t = Int63.Hash_set.create ()

(* Printing diagnostics would corrupt a full-screen terminal display, so we drop them
   until told where they should go. [Bonsai_term]'s driver points this at the devtools
   Console. [log] and [log_s] stand in for the web implementation's [print_endline] and
   [print_s]. *)
let log_ref = ref (fun (_ : string) -> ())
let set_log log = log_ref := log
let log message = !log_ref message
let log_s sexp = log (Sexp.to_string_hum sexp)

let handle_tracing_event (event @ local) =
  let open Async_rpc_kernel in
  let%tydi { event; rpc; id = tracing_event_id; payload_bytes } =
    Tracing_event.globalize event
  in
  match event with
  | Sent Query -> last_sent_tracing_event_id := Some tracing_event_id
  | Received (Response _) ->
    (* Get rpc message ID from tracing event ID *)
    (match Hashtbl.find tracing_event_id_to_rpc_id tracing_event_id with
     | Some id ->
       maybe_record_event
         (Lazy.return (Rpc_effect_protocol.Event.V1.Response_size { id; payload_bytes }))
     | None ->
       if Hash_set.mem ignored_tracing_event_ids tracing_event_id
       then ()
       else
         (* This can occur if recording is stopped while an RPC is in-flight or a
            dispatched RPC did not call [Rpc_effect_introspection.just_sent_query_with_id]
            or [Rpc_effect_introspection.just_sent_ignored_query]. *)
         log_s
           [%message
             "Received RPC response not tracked by RPC Effect Inspector."
               (rpc : Rpc.Description.t)
               (payload_bytes : int)])
  | _ -> ()
;;

let trace_connection conn =
  let open Async_rpc_kernel in
  Bus.subscribe_permanently_exn
    (Async_rpc_kernel_private.Connection.tracing_events conn)
    ~f:(fun event ->
      (match is_recording () with
       | true -> handle_tracing_event event
       | false -> ());
      (* We remove the entry upon receiving a finished response even if we aren't
         recording to prevent memory leaks. *)
      match event.event with
      | Received (Response Partial_response) -> ()
      | Received (Response _) ->
        Hashtbl.remove tracing_event_id_to_rpc_id event.id;
        Hash_set.remove ignored_tracing_event_ids event.id
      | _ -> ())
;;

let just_sent_query_with_id id =
  match id, is_recording (), !last_sent_tracing_event_id with
  | None, _, _ | _, false, _ -> ()
  | Some _, true, None -> log "No tracing event recorded when sending query."
  | Some id, true, Some tracing_event_id ->
    (match Hashtbl.add tracing_event_id_to_rpc_id ~key:tracing_event_id ~data:id with
     | `Duplicate -> log "Tracing event ID already in use."
     | `Ok -> ())
;;

let just_sent_ignored_query () =
  match is_recording (), !last_sent_tracing_event_id with
  | false, _ | true, None -> ()
  | true, Some tracing_event_id -> Hash_set.add ignored_tracing_event_ids tracing_event_id
;;

(* The web version times each RPC effect and emits a [performance.measure] entry on an
   "RPC Effect" track. There is no term equivalent, and the RPC Effect Inspector tab is
   driven by the event list rather than that track, so this is the identity. *)
let time_rpc_effect ~rpc_kind:_ effect = effect

let install () =
  Rpc_effect_kernel.Private.set_introspection
    (module struct
      let should_record_effect = should_record_effect
      let send_and_track_rpc_from_poller = send_and_track_rpc_from_poller
      let send_and_track_rpc_from_dispatch = send_and_track_rpc_from_dispatch
      let trace_connection = trace_connection
      let just_sent_query_with_id = just_sent_query_with_id
      let just_sent_ignored_query = just_sent_ignored_query
      let time_rpc_effect = time_rpc_effect
    end : Rpc_effect_kernel.S)
;;
