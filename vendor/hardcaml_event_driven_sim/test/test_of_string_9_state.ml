open! Core
open Hardcaml_event_driven_sim

(* Every character of the VHDL 9-state alphabet, in both cases. *)
let nine_state_chars = [ '0'; '1'; 'X'; 'Z'; 'U'; 'W'; 'L'; 'H'; '-' ]

let print_conversion_table (module Logic : Hardcaml_event_driven_sim.Logic.S) =
  let result_of char ~strict =
    match Logic.of_string_9_state ~strict (String.of_char char) with
    | t -> Logic.to_string t
    | exception _ -> "raises"
  in
  let rows =
    List.map nine_state_chars ~f:(fun upper ->
      let lower = Char.lowercase upper in
      let non_strict = result_of upper ~strict:false in
      let strict = result_of upper ~strict:true in
      [%test_result: string] (result_of lower ~strict:true) ~expect:strict;
      [%test_result: string] (result_of lower ~strict:false) ~expect:non_strict;
      [ String.of_char upper; non_strict; strict ])
  in
  Ascii_table.simple_list_table_string
    ~display:Ascii_table.Display.short_box
    [ "char"; "non-strict"; "strict" ]
    rows
  |> print_string
;;

let%expect_test "four-state: 9-state conversion table" =
  print_conversion_table (module Four_state_logic);
  [%expect
    {|
    ┌──────┬────────────┬────────┐
    │ char │ non-strict │ strict │
    ├──────┼────────────┼────────┤
    │    0 │          0 │      0 │
    │    1 │          1 │      1 │
    │    X │          X │      X │
    │    Z │          Z │      Z │
    │    U │          X │ raises │
    │    W │          X │ raises │
    │    L │          0 │ raises │
    │    H │          1 │ raises │
    │    - │          X │ raises │
    └──────┴────────────┴────────┘
    |}]
;;

let%expect_test "two-state: 9-state conversion table" =
  print_conversion_table (module Two_state_logic);
  [%expect
    {|
    ┌──────┬────────────┬────────┐
    │ char │ non-strict │ strict │
    ├──────┼────────────┼────────┤
    │    0 │          0 │      0 │
    │    1 │          1 │      1 │
    │    X │     raises │ raises │
    │    Z │     raises │ raises │
    │    U │     raises │ raises │
    │    W │     raises │ raises │
    │    L │          0 │ raises │
    │    H │          1 │ raises │
    │    - │     raises │ raises │
    └──────┴────────────┴────────┘
    |}]
;;

let%expect_test "case insensitivity over a whole vector" =
  print_endline
    (Four_state_logic.of_string_9_state "uxzwlh01-" |> Four_state_logic.to_string);
  [%expect {| XXZX0101X |}];
  print_endline
    (Four_state_logic.of_string_9_state "UXZWLH01-" |> Four_state_logic.to_string);
  [%expect {| XXZX0101X |}];
  print_endline (Two_state_logic.of_string_9_state "lh01" |> Two_state_logic.to_string);
  [%expect {| 0101 |}];
  print_endline (Two_state_logic.of_string_9_state "LH01" |> Two_state_logic.to_string);
  [%expect {| 0101 |}]
;;

let%expect_test "error messages" =
  let show f = Expect_test_helpers_base.require_does_raise f in
  show (fun () -> Four_state_logic.of_string_9_state ~strict:true "0U1");
  [%expect
    {|
    ("9-state logic string cannot be converted to four-state logic"
     (s      0U1)
     (strict true))
    |}];
  show (fun () -> Two_state_logic.of_string_9_state ~strict:false "0x1");
  [%expect
    {|
    ("9-state logic string cannot be converted to two-state logic"
     (s      0x1)
     (strict false))
    |}];
  show (fun () -> Four_state_logic.of_string_9_state "0?1");
  [%expect {| ("invalid 9-state logic string" 0?1) |}]
;;
