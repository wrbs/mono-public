open! Core
open Hardcaml_event_driven_sim
module Logic = Hardcaml_event_driven_sim.Four_state_logic

let%expect_test "constants cover every bit, not just the lsb" =
  let print t = print_s [%sexp (t : Logic.t)] in
  print (Logic.don't_care 4);
  [%expect {| XXXX |}];
  print (Logic.high_impedance 4);
  [%expect {| ZZZZ |}];
  print (Logic.zero 4);
  [%expect {| 0000 |}]
;;

let%expect_test "of_string / to_string round trip" =
  let round_trip s = print_string (Logic.to_string (Logic.of_string s)) in
  round_trip "01XZ";
  [%expect {| 01XZ |}]
;;

let%expect_test "to_four_state_logic" =
  let print value = print_endline (Hardcaml.Four_state_logic.to_string value) in
  print (Logic.to_four_state_logic (Logic.of_string "01XZ"));
  [%expect {| 01XZ |}];
  print (Two_state_logic.to_four_state_logic (Two_state_logic.of_string "1010"));
  [%expect {| 1010 |}]
;;
