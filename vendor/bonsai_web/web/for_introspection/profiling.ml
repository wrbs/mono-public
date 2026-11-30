open! Core
open Js_of_ocaml
open Bonsai_introspection_protocol
module Instrumentation = Bonsai.Private.Instrumentation

module Action_logger = struct
  module Page_hooks = Page_hooks.Action_logger

  let is_profiling_var =
    Utils.Session_storage_var.create
      (module Page_hooks.Is_recording)
      ~unique_id:Page_hooks.is_recording_var_name
      ~default:Not_profiling
  ;;

  let queue : Action_logger_protocol.Entry.t Queue.t = Queue.create ()
  let last_stabilize_duration : Time_ns.Span.t option ref = ref None
  let enqueue_entry (entry : Action_logger_protocol.Entry.t) = Queue.enqueue queue entry

  let action_protocol_message_to_string
    : Action_logger_protocol.Versioned_message.t -> Js.js_string Js.t
    =
    fun message ->
    Js.bytestring
      (Bin_prot.Writer.to_string
         Action_logger_protocol.Versioned_message.bin_writer_t
         message)
  ;;

  let pop_events () =
    let messages = Queue.to_list queue in
    Queue.clear queue;
    Javascript_profiling.clear_marks ();
    Javascript_profiling.clear_measures ();
    action_protocol_message_to_string (V1 messages)
  ;;
end

module Bonsai_bug = struct
  module Page_hooks = Page_hooks.Bonsai_bug

  let is_profiling_var =
    Utils.Session_storage_var.create
      (module Page_hooks.Is_recording)
      ~unique_id:Page_hooks.is_recording_var_name
      ~default:Not_profiling
  ;;

  let queue : Bonsai_bug_protocol.Message.t Queue.t = Queue.create ()

  let enqueue_entry (entry : Bonsai_bug_protocol.Entry.t) =
    Queue.enqueue queue (Performance_measure entry)
  ;;

  let bonsai_protocol_message_to_string
    : Bonsai_bug_protocol.Versioned_message.t -> Js.js_string Js.t
    =
    fun message ->
    Js.bytestring
      (Bin_prot.Writer.to_string
         Bonsai_bug_protocol.Versioned_message.bin_writer_t
         message)
  ;;

  let pop_events () =
    let messages = Queue.to_list queue in
    Queue.clear queue;
    Javascript_profiling.clear_marks ();
    Javascript_profiling.clear_measures ();
    bonsai_protocol_message_to_string (V6 messages)
  ;;
end

module Computation_watcher = struct
  let status_var = Ui_incr.Var.create Instrumentation.Watching.Not_watching
  let status = Ui_incr.Var.watch status_var
  let queue = Queue.create ()

  let start_computation_watcher () =
    Ui_incr.Var.set status_var Watching;
    Ui_incr.Incr.stabilize ();
    (* Clear the watcher queue after the first stabilize so that the initialization of the
       incrementals don't log to console *)
    Queue.clear queue
  ;;

  let stop_computation_watcher () =
    Ui_incr.Var.set status_var Not_watching;
    Ui_incr.Incr.stabilize ()
  ;;

  let log_all_nodes_in_javascript_console () =
    Bonsai.Private.Computation_watcher.Output_queue.process_queue
      ~f:(fun node ->
        let open Js_of_ocaml in
        let stringified_node = Bonsai.Private.Computation_watcher.Node.to_string node in
        Js.Unsafe.global##.console##log
          (Js.Optdef.return (Js.string "%O"))
          (Js.Optdef.return (Js.string stringified_node)))
      queue
  ;;
end

let iter_entries performance_observer_entry_list =
  let page_load_since_epoch_ms = Js.to_float Performance.performance##.timeOrigin in
  performance_observer_entry_list##getEntries
  |> Js.to_array
  |> Array.iter ~f:(fun entry ->
    let duration =
      let duration_ms = Js.to_float entry##.duration in
      Time_ns.Span.of_ms duration_ms
    in
    match
      entry##.name |> Js.to_string |> Instrumentation.Profiled_event.of_entry_label
    with
    | None ->
      let name = entry##.name |> Js.to_string in
      let target_name =
        Incr_dom.Start_app.Private.Performance_measure.(to_string Stabilize_for_action)
      in
      if String.equal name target_name
      then Action_logger.last_stabilize_duration := Some duration
    | Some event ->
      let start_time =
        let start_time_rel_page_load_ms = Js.to_float entry##.startTime in
        let start_time_abs_ms = start_time_rel_page_load_ms +. page_load_since_epoch_ms in
        start_time_abs_ms |> Time_ns.Span.of_ms |> Time_ns.of_span_since_epoch
      in
      (match event.metadata with
       | Apply_action { action_sexp; kind } ->
         let stabilize_duration = !Action_logger.last_stabilize_duration in
         Action_logger.last_stabilize_duration := None;
         let entry : Action_logger_protocol.Entry.t =
           { action_sexp
           ; action_kind = kind
           ; start_time
           ; duration
           ; stabilize_duration
           ; here = event.here
           }
         in
         Action_logger.enqueue_entry entry
       | _ ->
         let entry : Bonsai_bug_protocol.Entry.t =
           { node_id = event.node_id
           ; node_type = Instrumentation.Profiled_event.Metadata.node_type event.metadata
           ; here = event.here
           ; start_time
           ; duration
           }
         in
         Bonsai_bug.enqueue_entry entry))
;;

let is_profiling_var =
  Utils.Session_storage_var.map2
    Action_logger.is_profiling_var
    Bonsai_bug.is_profiling_var
    ~f:(fun action_logger_profiling bonsai_bug_profiling ->
      match action_logger_profiling, bonsai_bug_profiling with
      | Profiling, _ | _, Profiling -> Bonsai.Private.Instrumentation.Profiling.Profiling
      | Not_profiling, Not_profiling -> Not_profiling)
;;

let is_profiling = Utils.Session_storage_var.to_incr is_profiling_var
let performance_observer_ref = ref None

let start_profiling () =
  match !performance_observer_ref with
  | None ->
    print_endline "Starting the Bonsai Bug profiler.";
    let performance_observer =
      let f new_entries observer =
        observer##takeRecords
        |> (ignore : PerformanceObserver.performanceEntry Js.t Js.js_array Js.t -> unit);
        iter_entries new_entries
      in
      PerformanceObserver.observe ~entry_types:[ "measure" ] ~f
    in
    performance_observer_ref := Some performance_observer
  | Some _ -> ()
;;

let stop_profiling () =
  match !performance_observer_ref with
  | Some performance_observer ->
    performance_observer_ref := None;
    performance_observer##disconnect;
    Javascript_profiling.clear_marks ();
    Javascript_profiling.clear_measures ();
    Ui_incr.stabilize ()
  | None -> ()
;;

let update_profiling () =
  match Utils.Session_storage_var.get is_profiling_var with
  | Profiling -> start_profiling ()
  | Not_profiling -> stop_profiling ()
;;

let listen_for_profiling_changes () =
  Utils.Session_storage_var.add_on_set_listener Action_logger.is_profiling_var (fun () ->
    Action_logger.last_stabilize_duration := None);
  Utils.Session_storage_var.add_on_set_listener is_profiling_var update_profiling
;;

let init_global () =
  listen_for_profiling_changes ();
  Utils.set_version (module Page_hooks.Bonsai_bug);
  Utils.set_global_property
    Page_hooks.Bonsai_bug.pop_events_var_name
    (Js.wrap_callback Bonsai_bug.pop_events : (unit -> Js.js_string Js.t) Js.callback);
  Utils.set_global_property
    Page_hooks.Bonsai_bug.start_computation_watcher_var_name
    (Js.wrap_callback Computation_watcher.start_computation_watcher
     : (unit -> unit) Js.callback);
  Utils.set_global_property
    Page_hooks.Bonsai_bug.stop_computation_watcher_var_name
    (Js.wrap_callback Computation_watcher.stop_computation_watcher
     : (unit -> unit) Js.callback);
  Utils.set_version (module Page_hooks.Action_logger);
  Utils.set_global_property
    Page_hooks.Action_logger.pop_events_var_name
    (Js.wrap_callback Action_logger.pop_events : (unit -> Js.js_string Js.t) Js.callback);
  (* We commence the bonsai profiler if we were told to debug upon app startup. *)
  match Utils.Session_storage_var.get is_profiling_var with
  | Profiling -> start_profiling ()
  | Not_profiling -> ()
;;

let run_top_level_side_effects = lazy (init_global ())

type timer = Instrumentation.Profiled_event.t * Javascript_profiling.Timer.t

let default_instrumentation_for_incr_dom_start_app =
  { Instrumentation.Config.instrument_for_profiling = is_profiling
  ; instrument_for_computation_watcher = Computation_watcher.status
  ; computation_watcher_queue = Computation_watcher.queue
  ; start_timer = (fun event -> event, Javascript_profiling.Timer.start ())
  ; stop_timer =
      (fun (event, timer) ->
        (* We place these on the performance timeline so that they can interleave with
           regular performance events (e.g. stabilize for action). *)
        let measurement = Javascript_profiling.Timer.stop timer in
        let label = Instrumentation.Profiled_event.to_entry_label event in
        let is_profiling_var =
          match event.metadata with
          | Apply_action _ -> Action_logger.is_profiling_var
          | _ -> Bonsai_bug.is_profiling_var
        in
        match Utils.Session_storage_var.get is_profiling_var with
        | Profiling ->
          Javascript_profiling.measure
            ~track:"Bonsai devtool panel sub-timings"
            label
            measurement
        | Not_profiling -> ())
  }
;;

module For_testing = struct
  let start_action_logger_profiling () =
    Utils.Session_storage_var.set Action_logger.is_profiling_var Profiling
  ;;

  let stop_action_logger_profiling () =
    Utils.Session_storage_var.set Action_logger.is_profiling_var Not_profiling
  ;;

  let start_bonsai_bug_profiling () =
    Utils.Session_storage_var.set Bonsai_bug.is_profiling_var Profiling
  ;;

  let stop_bonsai_bug_profiling () =
    Utils.Session_storage_var.set Bonsai_bug.is_profiling_var Not_profiling
  ;;

  let start_computation_watcher = Computation_watcher.start_computation_watcher
  let stop_computation_watcher = Computation_watcher.stop_computation_watcher
end
