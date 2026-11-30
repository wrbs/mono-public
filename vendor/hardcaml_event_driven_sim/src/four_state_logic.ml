open! Core
open Hardcaml
include Hardcaml.Four_state_logic

let to_four_state_logic = Fn.id

(* [is_true], [is_false] and the edge tests below all treat X and Z as neither high nor
   low, so conditions guarded by them do not fire and undefined clocks do not tick. *)
let is_true t = is_pure t && Bits.to_bool (bits t)
let is_false t = is_pure t && not (Bits.to_bool (bits t))
let is_rising_edge ~last t = is_false last && is_true t
let is_falling_edge ~last t = is_true last && is_false t

let to_bits_or_zero t =
  if is_pure t then to_bits_exn t else Bits.zero (Bits.width (bits t))
;;

let resolve2 x y =
  let open Bits in
  let a = mask x in
  let b = bits x in
  let c = mask y in
  let d = bits y in
  let a' = ~:a in
  let b' = ~:b in
  let c' = ~:c in
  let d' = ~:d in
  create_exn
    ~bits:(b |: d)
    ~mask:(c &: d |: (a &: c) |: (a &: b) |: (a' &: b' &: d) |: (b &: c' &: d'))
;;

let%test_unit "resolve2 works correctly" =
  let resolve_bit_slow a b =
    match a, b with
    | '0', '0' -> '0'
    | '1', '1' -> '1'
    | 'X', _ -> 'X'
    | _, 'X' -> 'X'
    | '0', '1' -> 'X'
    | '1', '0' -> 'X'
    | 'Z', b -> b
    | a, 'Z' -> a
    | _ -> failwith "unexpected values"
  in
  let resolve_slow a b =
    List.map2_exn
      (to_string a |> String.to_list)
      (to_string b |> String.to_list)
      ~f:resolve_bit_slow
    |> String.of_char_list
    |> of_string
  in
  let values = [ "0"; "1"; "Z"; "X" ] in
  List.iter values ~f:(fun a_str ->
    List.iter values ~f:(fun b_str ->
      let a = of_string a_str in
      let b = of_string b_str in
      [%test_result: t] (resolve2 a b) ~expect:(resolve_slow a b)))
;;

module For_simulator (Prop : sig
    val width : int
    val initial_value : t
    val resolution : [ `Unresolved | `Resolved ]
  end) =
struct
  type nonrec t = t

  let sexp_of_t = sexp_of_t
  let ( = ) = equal

  let rec resolve_func ~last_value values =
    match values with
    | [] -> last_value
    | [ x ] -> x
    | x :: xs -> resolve2 x (resolve_func ~last_value xs)
  ;;

  let resolve_value =
    match Prop.resolution with
    | `Resolved -> `Func resolve_func
    | `Unresolved -> `Unresolved
  ;;

  let check_value_compatibility new_value =
    if width new_value <> Prop.width
    then
      raise_s
        [%message
          "attempting to assign value with wrong width" (new_value : t) (Prop.width : int)]
  ;;

  let initial_value = Prop.initial_value
end

let create_signal ?initial_value ?(resolution = `Unresolved) width =
  Event_driven_sim.Simulator.Signal.create
    (module For_simulator (struct
        let width = width
        let initial_value = initial_value |> Option.value ~default:(don't_care width)
        let resolution = resolution
      end))
;;

(* Mapped based on how Xilinx maps VHDL states to Verilog states
   https://docs.amd.com/r/en-US/ug900-vivado-logic-simulation/VHDL-and-Verilog-Values-Mapping
*)
(* The 9-state alphabet is matched case insensitively: VHDL tools (GHDL) report upper case
   [U X Z W L H], while Verilog VPI (Xcelium, Modelsim) conventionally reports lower case
   [x z]. *)
let of_string_9_state ?(strict = false) s =
  String.map s ~f:(fun c ->
    match Char.uppercase c with
    | '0' -> '0'
    | '1' -> '1'
    | 'X' -> 'X'
    | 'Z' -> 'Z'
    | 'L' when not strict -> '0'
    | 'H' when not strict -> '1'
    | ('U' | 'W' | '-') when not strict -> 'X'
    | 'U' | 'W' | '-' | 'L' | 'H' ->
      raise_s
        [%message
          "9-state logic string cannot be converted to four-state logic"
            (s : string)
            (strict : bool)]
    | _ -> raise_s [%message "invalid 9-state logic string" s])
  |> of_string
;;

let is_twostate = false
