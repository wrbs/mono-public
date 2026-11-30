open! Core
module Debug_node_output = Bonsai_private_base.Debug_node_output

let default_max_console_messages = 200
let max_console_messages_ref = ref default_max_console_messages

module Message = struct
  type t =
    { time : Time_float.t
    ; level : Async_log_kernel.Level.t option
    ; message : string
    }

  let zone =
    lazy (if am_running_test then Timezone.find_exn "nyc" else force Timezone.local)
  ;;

  let ofday_string t =
    Time_float.to_ofday t.time ~zone:(force zone)
    |> Time_float.Ofday.to_millisecond_string
  ;;
end

let messages_var : Message.t list Bonsai.Expert.Var.t = Bonsai.Expert.Var.create []
let messages = Bonsai.Expert.Var.value messages_var
let pending : Message.t Queue.t = Queue.create ()
let is_console_enabled = ref false
let global_log_output_before_capture = ref None
let debug_node_output_before_capture = ref None

let append_now message =
  Queue.enqueue pending message;
  if Queue.length pending > !max_console_messages_ref
  then ignore (Queue.dequeue_exn pending : Message.t)
;;

let flush_now () =
  if not (Queue.is_empty pending)
  then (
    let appended = Queue.to_list pending in
    Queue.clear pending;
    Bonsai.Expert.Var.update messages_var ~f:(fun messages ->
      let messages = messages @ appended in
      let overflow = List.length messages - !max_console_messages_ref in
      if overflow > 0 then List.drop messages overflow else messages))
;;

let output =
  Async_log_kernel.Output.create_unbuffered
    ~flush:(fun () -> Async.return ())
    (fun event ->
      if !is_console_enabled
      then
        append_now
          { Message.time = Async_log_kernel.Message_event.time event
          ; level = Async_log_kernel.Message_event.level event
          ; message = Async_log_kernel.Message_event.message event
          }
      else
        Async_log_kernel.Message.to_write_only_text
          (Async_log_kernel.Message_event.to_serialized_message_lossy event)
          (force Message.zone)
        |> prerr_endline)
;;

let logger =
  Async_log_kernel.Log.create ~level:`Debug ~output:[ output ] ~on_error:`Raise ()
;;

let log message = Effect.of_thunk (fun () -> Async_log_kernel.Log.string logger message)
let log_s sexp = Effect.of_thunk (fun () -> Async_log_kernel.Log.sexp logger sexp)

module Private = struct
  module Message = Message

  let messages = messages
  let flush_now = flush_now

  let reset_messages () =
    Queue.clear pending;
    Bonsai.Expert.Var.update messages_var ~f:(fun _ -> [])
  ;;

  let enable_console ?(max_console_messages = default_max_console_messages) () =
    if max_console_messages <= 0
    then
      raise_s
        [%message "[max_console_messages] must be positive" (max_console_messages : int)];
    max_console_messages_ref := max_console_messages;
    reset_messages ();
    is_console_enabled := true;
    (* Route [Bonsai.Debug.debug_node] output through [logger] too so that [let%arr_debug]
       messages show up in the Console. *)
    if Option.is_none !debug_node_output_before_capture
    then debug_node_output_before_capture := Some (Debug_node_output.get_output ());
    Debug_node_output.set_output (fun message ->
      Async_log_kernel.Log.string logger message)
  ;;

  let capture_global_log () =
    if Option.is_none !global_log_output_before_capture
    then global_log_output_before_capture := Some (Async.Log.Global.get_output ());
    Async.Log.Global.set_output [ output ]
  ;;

  let disable_console () =
    is_console_enabled := false;
    max_console_messages_ref := default_max_console_messages;
    reset_messages ();
    (match !debug_node_output_before_capture with
     | None -> ()
     | Some previous_output ->
       Debug_node_output.set_output previous_output;
       debug_node_output_before_capture := None);
    match !global_log_output_before_capture with
    | None -> ()
    | Some previous_output ->
      Async.Log.Global.set_output previous_output;
      global_log_output_before_capture := None
  ;;
end
