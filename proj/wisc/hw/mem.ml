open! Core
open! Hardcaml
open! Signal

module Request = struct
  type 'a t =
    { enable : 'a
    ; addr : 'a [@bits 16]
    ; write : 'a
    ; data : 'a [@bits 16]
    }
  [@@deriving hardcaml]
end

module Response = struct
  type 'a t =
    { data : 'a [@bits 16]
    ; ready : 'a
    }
  [@@deriving hardcaml]
end

module Mapping = struct
  module Context = struct
    type t =
      { scope : Scope.t
      ; build_mode : Build_mode.t
      ; clocking : Signal.t Clocking.t
      ; request : Signal.t Request.t
      }
  end

  type t =
    { bits : int
    ; build : Context.t -> Signal.t Response.t
    }

  let dual_port_ram ?clock_b ?clear_b ~port_b ~name ~size () =
    let bits = address_bits_for size in
    let port_b_read = wire 16 in
    let t =
      { bits
      ; build =
          (fun { scope; build_mode; clocking; request } ->
            let q_a, q_b =
              Hardcaml_xilinx.True_dual_port_ram.create
                ~build_mode
                ~scope:(Scope.sub_scope scope name)
                ~clock_a:clocking.clock
                ~clear_a:clocking.clear
                ~clock_b:(Option.value clock_b ~default:clocking.clock)
                ~clear_b:(Option.value clear_b ~default:gnd)
                ~size
                ~port_a:
                  { address = request.addr
                  ; data = request.data
                  ; read_enable = request.enable &: ~:(request.write)
                  ; write_enable = request.enable &: request.write
                  }
                ~port_b
                ()
            in
            assign port_b_read q_b;
            let ready = reg (Clocking.to_spec clocking) request.enable in
            { data = q_a; ready })
      }
    in
    t, port_b_read
  ;;

  let ram ~name ~size =
    let t, _ =
      dual_port_ram
        ~name
        ~size
        ~port_b:
          { address = zero (address_bits_for size)
          ; data = zero 16
          ; read_enable = gnd
          ; write_enable = gnd
          }
        ()
    in
    t
  ;;

  let extend_mirroring t ~to_bits =
    match Ordering.of_int ([%compare: int] t.bits to_bits) with
    | Greater ->
      raise_s
        [%message
          "cannot extend mapped memory to less bits" (t.bits : int) (to_bits : int)]
    | Equal -> t
    | Less ->
      { bits = to_bits
      ; build =
          (fun { scope; build_mode; clocking; request } ->
            t.build
              { scope
              ; build_mode
              ; clocking
              ; request = { request with addr = sel_bottom request.addr ~width:t.bits }
              })
      }
  ;;

  let concat a b =
    let inner_bits = max a.bits b.bits in
    let a = extend_mirroring a ~to_bits:inner_bits in
    let b = extend_mirroring b ~to_bits:inner_bits in
    { bits = inner_bits + 1
    ; build =
        (fun ctx ->
          let select_b, inner_addr = split_in_half_msb ctx.request.addr ~msbs:1 in
          let inner_ctx cond =
            { ctx with
              request =
                { ctx.request with
                  enable = ctx.request.enable &: cond
                ; addr = inner_addr
                }
            }
          in
          let a_response = a.build (inner_ctx ~:select_b) in
          let b_response = b.build (inner_ctx select_b) in
          { data = mux2 a_response.ready a_response.data b_response.data
          ; ready = a_response.ready |: b_response.ready
          })
    }
  ;;

  module O = struct
    let ( <|< ) = concat
  end

  let build ?build_mode t scope ~clocking ~(request : _ Request.t) =
    [%test_eq: int] t.bits (width request.addr);
    let build_mode =
      Option.value_or_thunk build_mode ~default:(fun () : Build_mode.t ->
        if Scope.flatten_design scope then Simulation else Synthesis)
    in
    t.build { build_mode; scope; clocking; request }
  ;;
end
