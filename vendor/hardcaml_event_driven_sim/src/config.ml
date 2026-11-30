open Core

module Sim_mode = struct
  type t =
    | Evsim
    | Hybrid of Hybrid_sim_options.t

  let default_hybrid = Hybrid Hybrid_sim_options.default
  let all = [ Evsim; default_hybrid ]
end

type t =
  { is_internal_port : (Hardcaml.Signal.t -> bool) option
  ; sim_mode : Sim_mode.t
  ; combine_wires : bool
  ; register_start_at : Start_at.t
  ; memory_start_at : Start_at.t
  }

let default =
  { is_internal_port = None
  ; sim_mode = Evsim
  ; combine_wires = false
  ; register_start_at = Undefined
  ; memory_start_at = Undefined
  }
;;

let trace_all =
  { default with
    is_internal_port = Some (fun s -> not (List.is_empty (Hardcaml.Signal.names s)))
  }
;;
