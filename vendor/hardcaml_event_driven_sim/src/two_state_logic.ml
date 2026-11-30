open! Core
include Hardcaml.Bits

let to_bits_exn = Fn.id
let to_bits_or_zero = Fn.id
let of_bits = Fn.id
let to_four_state_logic = Hardcaml.Four_state_logic.of_bits

(* Two-state values are always pure, so [undefined] is unreachable and the X aware
   primitives below degenerate to exactly the [to_bool] tests the simulator used before
   four-state X semantics existed. *)
let is_pure (_ : t) = true
let undefined = zero
let is_true t = to_bool t
let is_false t = not (to_bool t)
let is_rising_edge ~last t = to_bool t && not (to_bool last)
let is_falling_edge ~last t = (not (to_bool t)) && to_bool last

(* The 9-state alphabet is matched case insensitively: VHDL tools (GHDL) report upper case
   [U X Z W L H], while Verilog VPI (Xcelium, Modelsim) conventionally reports lower case
   [x z]. *)
let of_string_9_state ?(strict = false) s =
  String.map s ~f:(fun c ->
    match Char.uppercase c with
    | '0' -> '0'
    | '1' -> '1'
    | 'L' when not strict -> '0'
    | 'H' when not strict -> '1'
    | 'U' | 'X' | 'Z' | 'W' | '-' | 'L' | 'H' ->
      raise_s
        [%message
          "9-state logic string cannot be converted to two-state logic"
            (s : string)
            (strict : bool)]
    | _ -> raise_s [%message "invalid 9-state logic string" s])
  |> of_bit_string
;;

let create_signal ?initial_value ?resolution width =
  ignore resolution;
  Event_driven_sim.Simulator.Signal.create
    (module struct
      type nonrec t = t [@@deriving sexp_of]

      let ( = ) = Hardcaml.Bits.equal
      let resolve_value = `Unresolved

      let check_value_compatibility new_value =
        if Hardcaml.Bits.width new_value <> width
        then
          raise_s
            [%message
              "attempting to assign value with wrong width" (new_value : t) (width : int)]
      ;;

      let initial_value = initial_value |> Option.value ~default:(zero width)
    end)
;;

let is_twostate = true
