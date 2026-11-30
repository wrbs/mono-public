open! Core
open Wisc_asm_v2

let%expect_test "Parser test" =
  let case s =
    match Parser.run { name = Some "input.s"; content = s } with
    | Error problems ->
      Problems.pp Format.std_formatter problems;
      Format.pp_print_flush Format.std_formatter ()
    | Ok { statements } ->
      let sexp =
        Loc.with_hide_in_sexp (fun () -> [%sexp (statements : Ast.Statement.t iarray)])
      in
      sexp |> Expectree.sexp_to_string |> print_endline
  in
  case "";
  [%expect {| • |}];
  case "dat";
  [%expect
    {|
    ╭─╴Instruction
    ├─╴opcode╶╴dat
    ╰─╴operands╶╴•
    |}];
  case "instr 123, %hi, lbl, 4f";
  [%expect
    {|
    ╭─╴Instruction
    ├─╴opcode╶╴instr
    ╰─╴operands
       ├─╴Expr
       │  ├─╴Constant
       │  ╰─╴123
       ├─╴Register╶╴%hi
       ├─╴Expr
       │  ╰─╴Label
       │     ├─╴Global
       │     ╰─╴lbl
       ╰─╴Expr
          ╰─╴Label
             ├─╴Local
             ├─╴4
             ╰─╴Forwards
    |}];
  case "instr %hi";
  [%expect
    {|
    ╭─╴Instruction
    ├─╴opcode╶╴instr
    ╰─╴operands
       ╰─╴Register╶╴%hi
    |}];
  case
    {|
     :label
          sto %0, label, 3b
          dat 123  ; comment goes here!
          ; trailing comment
  |};
  [%expect
    {|
    ╭─╴Label_def
    │  ├─╴Global
    │  ╰─╴label
    ├──┬─╴Instruction
    │  ├─╴opcode╶╴sto
    │  ╰─╴operands
    │     ├─╴Register╶╴%0
    │     ├─╴Expr
    │     │  ╰─╴Label
    │     │     ├─╴Global
    │     │     ╰─╴label
    │     ╰─╴Expr
    │        ╰─╴Label
    │           ├─╴Local
    │           ├─╴3
    │           ╰─╴Backwards
    ╰──┬─╴Instruction
       ├─╴opcode╶╴dat
       ╰─╴operands
          ╰─╴Expr
             ├─╴Constant
             ╰─╴123
    |}];
  ()
;;
