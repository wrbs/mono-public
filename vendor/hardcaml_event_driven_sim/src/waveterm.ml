open Base
module M = Waveterm_intf.M
module Sim = Event_driven_sim.Simulator
module Events = Hardcaml.Wave_data_in_mutable_events
module Four_state_events = Hardcaml.Wave_data_in_mutable_events_four_state

module Make (Logic : Logic.S) = struct
  type t =
    { processes : Sim.Process.t list
    ; waveform : Hardcaml.Wave_data.t
    }

  let create_waves typ (ports_to_events : (Logic.t Port.t, _) List.Assoc.t) =
    List.map ports_to_events ~f:(fun (port, events) ->
      List.map port.mangled_names ~f:(fun name ->
        { Hardcaml.Wave_data.Wave.name
        ; width = Hardcaml.Signal.width port.base_signal
        ; typ
        ; wave_format = Hardcaml.Signal.Type.get_wave_format port.base_signal
        ; wave_data = events
        }))
    |> List.concat
  ;;

  let create_process port events ~max_time ~insert =
    let create_process_skip_first_run port ~f =
      let is_initial_run = ref true in
      Sim.Process.create
        ~here:[%here]
        [ Sim.Signal.id port.Port.signal ]
        (fun () -> if !is_initial_run then is_initial_run := false else f ())
    in
    create_process_skip_first_run port ~f:(fun () ->
      let time = Sim.Async.current_time () in
      insert events ~time (Sim.Signal.read port.Port.signal);
      max_time := Int.max time !max_time)
  ;;

  (* Shared implementation of [create] over the two- and four-state event representations.
     [create_events] is passed the port to trace and must record an event at time 0: the
     waveform viewer requires an event at index 0 or will fail, and the simulator can
     filter events until a change and may start recording after time 0. *)
  let create_generic
    ~inputs
    ~outputs
    ~internal
    ~max_time
    ~create_events
    ~insert
    ~to_wave_data
    =
    let processes_and_events (signals_to_trace : Logic.t Port.t list) =
      let t =
        List.map signals_to_trace ~f:(fun port ->
          let events = create_events port in
          let process = create_process port events ~max_time ~insert in
          port, events, process)
      in
      let processes = List.map t ~f:(fun (_, _, process) -> process) in
      let ports_to_events = List.map t ~f:(fun (port, event, _) -> port, event) in
      processes, ports_to_events
    in
    let input_processes, input_ports_to_events = processes_and_events inputs in
    let output_processes, output_ports_to_events = processes_and_events outputs in
    let internal_processes, internal_ports_to_events = processes_and_events internal in
    { processes = List.concat [ input_processes; output_processes; internal_processes ]
    ; waveform =
        List.concat
          [ create_waves Input input_ports_to_events
          ; create_waves Output output_ports_to_events
          ; create_waves Internal internal_ports_to_events
          ]
        |> Array.of_list
        |> to_wave_data
    }
  ;;

  let create ~inputs ~outputs ~internal =
    (* We track the max event time across all signals so they display consistently *)
    let max_time = ref 0 in
    if Logic.is_twostate
    then
      create_generic
        ~inputs
        ~outputs
        ~internal
        ~max_time
        ~create_events:(fun (port : Logic.t Port.t) ->
          let width = Hardcaml.Signal.width port.base_signal in
          let events = Events.create width max_time in
          (* Seed the trace with the value the signal actually holds before the simulation
             runs - zero unless it was initialized otherwise, e.g. by
             [Start_at.Randomized]. The tracing process skips its first run, so a signal
             that never changes keeps this seed for the whole waveform. *)
          Events.insert events 0 (Logic.to_bits_exn (Sim.Signal.read port.signal));
          events)
        ~insert:(fun events ~time value ->
          Events.insert events time (Logic.to_bits_exn value))
        ~to_wave_data:(fun waves -> Hardcaml.Wave_data.By_mutable_event waves)
    else
      create_generic
        ~inputs
        ~outputs
        ~internal
        ~max_time
        ~create_events:(fun (port : Logic.t Port.t) ->
          let width = Hardcaml.Signal.width port.base_signal in
          let events = Four_state_events.create width max_time in
          (* Seed the trace with the value the signal actually holds before the simulation
             runs - X unless it was explicitly initialized. *)
          Sim.Signal.read port.signal
          |> Logic.to_four_state_logic
          |> Four_state_events.insert_value events 0;
          events)
        ~insert:(fun events ~time value ->
          Four_state_events.insert_value events time (Logic.to_four_state_logic value))
        ~to_wave_data:(fun waves -> Hardcaml.Wave_data.By_mutable_event_four_state waves)
  ;;
end
