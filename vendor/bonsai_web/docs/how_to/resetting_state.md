# Resetting State

Wrap code in `Bonsai.with_model_resetter` to get an `Effect.t` that
resets all Bonsai state in that code.

``` ocaml
let resettable_counters (graph @ local) =
  let counters, reset =
    Bonsai.with_model_resetter
      ~f:(fun graph ->
        let%arr counter1 = Counter.component graph
        and counter2 = Counter.component graph in
        {%html|
         <Bordered_card.view>
           %{counter1} %{counter2}
         </>
        |})
      graph
  in
  let%arr counters and reset in
  {%html|<Reset_panel.view ~content:%{counters} ~reset />|}
;;
```

`Bonsai.with_model_resetter'` passes `~reset` into the inner code,
letting the inner code reset its own state:

``` ocaml
module Counter = struct
  let component (graph @ local) =
    Bonsai.with_model_resetter'
      ~f:(fun ~reset (graph @ local) ->
        let%arr counter = Counter.component graph
        and reset in
        {%html|
         <div
           css="
             display: flex;
             gap: 16px;
           "
         >
           %{counter}
           <Reset_button.view ~reset />
         </div>
        |})
      graph
  ;;
end
```

## Customizing Reset Behavior

State constructors such as `Bonsai.state` or `Bonsai.state_machine`
accept a `reset` function that controls what happens when their state
gets reset by a model resetter. Here are a couple common patterns for
using this function to customize reset behavior.

### Excluding State From Reset

Sometimes we need to exclude state from the reset. For instance, a
connection status could be Bonsai state that is mirroring the status of
an external, non-Bonsai service. In that case, resetting would cause the
UI to report the wrong status while the connection itself remains
unchanged.

> Wait until the status shows "Connected", then reset the demo. The
> timer should reset and the status will show "Disconnected" even though
> the connection itself has not changed.

``` ocaml
(* [Connection_status] mirrors the connection's status into Bonsai state by
   subscribing to [on_status_change]. *)
module Connection_status = struct
  let component (graph @ local) =
    let status, set_status = Bonsai.state `Disconnected graph in
    Bonsai.Edge.lifecycle
      ~on_activate:
        (let%arr set_status in
         Connection.on_status_change conn set_status)
      graph;
    let%arr status in
    {%html|<Status_indicator.view ~status />|}
  ;;
end

let component, reset =
  Bonsai.with_model_resetter
    ~f:(fun graph ->
      let%arr status_ui = Connection_status.component graph
      and timer = Timer.component graph in
      {%html|
       <Bordered_card.view>
         %{status_ui} %{timer}
       </>
      |})
    graph
;;
```

Instead, pass an identity function to `~reset` to preserve the current
value:

> Reset the demo. The timer still resets, but the connection status is
> preserved.

``` ocaml
module Connection_status = struct
  let component (graph @ local) =
    let status, set_status =
      Bonsai.state
      (* Passing an identity function to [~reset] prevents the state from
         being reset by [Bonsai.with_model_resetter] *)
        ~reset:(fun model_when_reset -> model_when_reset)
        `Disconnected
        graph
    in
    Bonsai.Edge.lifecycle
      ~on_activate:
        (let%arr set_status in
         Connection.on_status_change conn set_status)
      graph;
    let%arr status in
    {%html|<Status_indicator.view ~status />|}
  ;;
end
```

> ‼️ Bonsai has some optimizations that apply when a state machine's
> current model equals its default model. Returning a non-default model
> from `reset` can interfere with these optimizations, so only do this
> when necessary.

### Cleaning Up During Reset

Sometimes Bonsai state causes side effects that also need to be cleaned
up during reset. For example, resetting an upload queue should cancel
its in-progress uploads.

To clean up other side effects, use `Bonsai.state_machine`. Its `~reset`
function receives an `Apply_action_context.t` which can be used to
schedule cleanup effects.

> Start an upload, then reset before it finishes. Notice how the upload
> reappears and continues progressing after reset.

``` ocaml
(* [Upload_queue] tracks in-progress uploads in a state machine, sending
   new uploads to the upload service. *)
module Upload_queue = struct
  let upload_state upload_service (graph @ local) =
    Bonsai.state_machine
      ~default_model:Model.empty
      ~apply_action:(apply_action upload_service)
      graph
  ;;

  let component upload_service (graph @ local) =
    let model, inject_action = upload_state upload_service graph in
    let subscribe_to_uploads =
      let%arr inject_action in
      Upload_service.subscribe upload_service (function
        | Progress (upload_id, progress) ->
          inject_action (Action.Upload_progressed (upload_id, progress))
        | Finished upload_id ->
          inject_action (Action.Upload_finished upload_id))
    in
    let () =
      Bonsai.Edge.lifecycle ~on_activate:subscribe_to_uploads graph
    in
    let%arr { Model.in_progress_uploads; completed_uploads; _ } = model
    and inject_action in
    {%html|
     <Upload_panel.view
       ~in_progress_uploads:%{Map.to_alist in_progress_uploads}
       ~completed_uploads
       ~start_upload:%{inject_action Action.Start_upload}
     />
    |}
  ;;
end

let component, reset =
  Bonsai.with_model_resetter
    ~f:(Upload_queue.component upload_service_without_cleanup)
    graph
;;
```

Instead, use the reset context to cancel each in-progress upload before
discarding the model:

``` ocaml
let upload_state upload_service (graph @ local) =
  Bonsai.state_machine
    ~default_model:Model.empty
    ~apply_action:(apply_action upload_service)
    ~reset:(fun context (model : Model.t) ->
      let ( (* Cancel all in-flight uploads *) ) =
        Map.iter_keys model.in_progress_uploads ~f:(fun upload_id ->
          Apply_action_context.schedule_event
            context
            (Upload_service.cancel_upload upload_service upload_id))
      in
      Model.empty)
    graph
;;
```

