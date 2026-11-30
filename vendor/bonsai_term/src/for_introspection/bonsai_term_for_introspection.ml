open! Core
open Bonsai_introspection_protocol
module Profiling = Bonsai.Private.Instrumentation.Profiling

module In_progress = struct
  type t =
    | Bonsai_bug of
        { event : Bonsai.Private.Instrumentation.Profiled_event.t
        ; start_time : Time_ns.t
        }
    | Action_logger of
        { action_sexp : Sexp.t option
        ; action_kind : [ `Static | `Dynamic | `Wrap ]
        ; here : Source_code_position.t
        ; start_time : Time_ns.t
        }
    | Stabilize_for_action of { start_time : Time_ns.t }
end

let bonsai_bug_is_profiling = Ui_incr.Var.create Profiling.Not_profiling
let action_logger_is_profiling = Ui_incr.Var.create Profiling.Not_profiling

let is_profiling =
  Ui_incr.map2
    (Ui_incr.Var.watch bonsai_bug_is_profiling)
    (Ui_incr.Var.watch action_logger_is_profiling)
    ~f:(fun bonsai_bug action_logger ->
      match bonsai_bug, action_logger with
      | Profiling.Profiling, _ | _, Profiling.Profiling -> Profiling.Profiling
      | Profiling.Not_profiling, Profiling.Not_profiling -> Profiling.Not_profiling)
;;

let profiling_queue : Bonsai_bug_protocol.Message.t Queue.t = Queue.create ()
let action_logger_queue : Action_logger_protocol.Entry.t Queue.t = Queue.create ()
let last_stabilize_duration : Time_ns.Span.t option ref = ref None
let incr_node_is_recording = ref false
let incr_node_queue : Incr_node_protocol.Event.Stable.t Queue.t = Queue.create ()

let install_global_hooks =
  lazy
    ((* Capture incremental-node creation for the [Incr_node_count_inspector] tab. *)
     Bonsai.Private.Annotate_incr.on_incr_annotation (fun ~here kind _incr ->
       if !incr_node_is_recording
       then (
         let kind = Bonsai.Private.Annotate_incr.Kind.name kind in
         Capture_queue.enqueue
           incr_node_queue
           (Incr_node_protocol.Event.Stable.of_latest
              (Node_created { node = { here; kind } }))));
     (* Install the [Rpc_effect_kernel] introspection for the RPC Effect Inspector tab.
        Capture stays off until the panel turns it on. *)
     Rpc_effect_introspection.install ())
;;

let config
  : ( Bonsai_driver.Instrumentation.Timeable_event.t
      , In_progress.t option )
      Bonsai.Private.Instrumentation.Config.t
  =
  { instrument_for_computation_watcher =
      Ui_incr.return Bonsai.Private.Instrumentation.Watching.Not_watching
  ; instrument_for_profiling = is_profiling
  ; computation_watcher_queue = Queue.create ()
  ; start_timer =
      (fun (event : Bonsai_driver.Instrumentation.Timeable_event.t) ->
        let is_recording var =
          match Ui_incr.Var.latest_value var with
          | Profiling.Profiling -> true
          | Profiling.Not_profiling -> false
        in
        match event with
        | Profiling_entry event ->
          (match event.metadata with
           | Apply_action { action_sexp; kind = action_kind } ->
             if is_recording action_logger_is_profiling
             then
               Some
                 (In_progress.Action_logger
                    { action_sexp
                    ; action_kind
                    ; here = event.here
                    ; start_time = Time_ns.now ()
                    })
             else None
           | Map _ | Assoc_by | Incr_compute ->
             if is_recording bonsai_bug_is_profiling
             then Some (In_progress.Bonsai_bug { event; start_time = Time_ns.now () })
             else None)
        | Stabilize_for_action ->
          if is_recording action_logger_is_profiling
          then Some (In_progress.Stabilize_for_action { start_time = Time_ns.now () })
          else None
        | Apply_actions ->
          (* A prior action may have raised before its timer stopped and consumed this. *)
          last_stabilize_duration := None;
          None
        | Graph_application
        | Preprocess
        | Gather
        | Run_eval_fun
        | First_stabilization
        | Stabilize_for_clock
        | Stabilize_after_all_apply_actions -> None)
  ; stop_timer =
      (function
        | None -> ()
        | Some (In_progress.Stabilize_for_action { start_time }) ->
          last_stabilize_duration := Some (Time_ns.diff (Time_ns.now ()) start_time)
        | Some (In_progress.Action_logger { action_sexp; action_kind; here; start_time })
          ->
          let duration = Time_ns.diff (Time_ns.now ()) start_time in
          let stabilize_duration = !last_stabilize_duration in
          last_stabilize_duration := None;
          Capture_queue.enqueue
            action_logger_queue
            { action_sexp; action_kind; start_time; duration; stabilize_duration; here }
        | Some (In_progress.Bonsai_bug { event; start_time }) ->
          let duration = Time_ns.diff (Time_ns.now ()) start_time in
          Capture_queue.enqueue
            profiling_queue
            (Performance_measure
               { Bonsai_bug_protocol.Entry.node_id = event.node_id
               ; node_type =
                   Bonsai.Private.Instrumentation.Profiled_event.Metadata.node_type
                     event.metadata
               ; here = event.here
               ; start_time
               ; duration
               }))
  }
;;

let instrumentation () =
  force install_global_hooks;
  Bonsai_driver.Instrumentation.Packed.T config
;;

let profiling_status recording =
  if recording then Profiling.Profiling else Profiling.Not_profiling
;;

let set_profiling_recording recording =
  Ui_incr.Var.set bonsai_bug_is_profiling (profiling_status recording)
;;

let pop_profiling_events () =
  let messages = Queue.to_list profiling_queue in
  Queue.clear profiling_queue;
  Bonsai_bug_protocol.Versioned_message.V6 messages
;;

let set_action_logger_recording recording =
  last_stabilize_duration := None;
  Ui_incr.Var.set action_logger_is_profiling (profiling_status recording)
;;

let pop_action_logger_events () =
  let entries = Queue.to_list action_logger_queue in
  Queue.clear action_logger_queue;
  Action_logger_protocol.Versioned_message.V1 entries
;;

let set_incr_node_recording recording =
  force install_global_hooks;
  incr_node_is_recording := recording
;;

let pop_incr_node_events () =
  let events = Queue.to_list incr_node_queue in
  Queue.clear incr_node_queue;
  events
;;

let set_rpc_effect_recording recording =
  force install_global_hooks;
  Rpc_effect_introspection.set_recording recording
;;

let pop_rpc_effect_events () = Rpc_effect_introspection.pop_events ()
let set_rpc_effect_log = Rpc_effect_introspection.set_log
