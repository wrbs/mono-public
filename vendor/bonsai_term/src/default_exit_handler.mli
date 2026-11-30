open! Core

(** Returns an event handler that calls [on_ctrl_c ()] for Ctrl-C and delegates all other
    events to [base_handler]. This can be used with [Bonsai_term.start_with_exit] without
    constraining the exit value: pass [~on_ctrl_c:(fun () -> exit value)]. *)
val ctrl_c_handler_wrapper
  :  on_ctrl_c:(unit -> 'a Effect.t)
  -> base_handler:(Event.t -> 'a Effect.t)
  -> Event.t
  -> 'a Effect.t
