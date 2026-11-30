open! Core

let%expect_test "Shape" =
  Wisc_asm.For_testing.print_parser_shape ();
  [%expect
    {|
    ((⟦\t ⟧⋆
      (: «⟦A-Z_a-z⟧ ⟦0-9A-Z_a-z⟧⋆»
       ‖ . «⟦\d⟧ ⟦\d⟧⋆»
       ‖ «⟦A-Z_a-z⟧⋆ ⟦A-Z_a-z⟧»
         (⟦\t ⟧
          ⟦\t ⟧⋆
          ((«% ⟦0-9A-Z_a-z⟧ ⟦0-9A-Z_a-z⟧⋆»
            ‖ «⟦A-Z_a-z⟧ ⟦0-9A-Z_a-z⟧⋆»
            ‖ «⟦\d⟧ ⟦\d⟧⋆» (f ‖ b)
            ‖ «- ‖ ""»
              ((«⟦\d⟧» ("" ‖ _))⋆ «⟦\d⟧»
               ‖ 0o («⟦0-7⟧» ("" ‖ _))⋆ «⟦0-7⟧»
               ‖ 0b («⟦01⟧» ("" ‖ _))⋆ «⟦01⟧»
               ‖ 0x («⟦0-9A-Fa-f⟧» ("" ‖ _))⋆ «⟦0-9A-Fa-f⟧»))
           ⟦\t ⟧⋆
           ,
           ⟦\t ⟧⋆)⋆
          («% ⟦0-9A-Z_a-z⟧ ⟦0-9A-Z_a-z⟧⋆»
           ‖ «⟦A-Z_a-z⟧ ⟦0-9A-Z_a-z⟧⋆»
           ‖ «⟦\d⟧ ⟦\d⟧⋆» (f ‖ b)
           ‖ «- ‖ ""»
             ((«⟦\d⟧» ("" ‖ _))⋆ «⟦\d⟧»
              ‖ 0o («⟦0-7⟧» ("" ‖ _))⋆ «⟦0-7⟧»
              ‖ 0b («⟦01⟧» ("" ‖ _))⋆ «⟦01⟧»
              ‖ 0x («⟦0-9A-Fa-f⟧» ("" ‖ _))⋆ «⟦0-9A-Fa-f⟧»))
          ‖ ""))
      ‖ "")
     ⟦\t ⟧⋆
     (";" ⟦^\n\r⟧⋆ ‖ "")
     ("\r\n" ‖ "\n"))⋆
    (⟦\t ⟧⋆
     (: «⟦A-Z_a-z⟧ ⟦0-9A-Z_a-z⟧⋆»
      ‖ . «⟦\d⟧ ⟦\d⟧⋆»
      ‖ «⟦A-Z_a-z⟧⋆ ⟦A-Z_a-z⟧»
        (⟦\t ⟧
         ⟦\t ⟧⋆
         ((«% ⟦0-9A-Z_a-z⟧ ⟦0-9A-Z_a-z⟧⋆»
           ‖ «⟦A-Z_a-z⟧ ⟦0-9A-Z_a-z⟧⋆»
           ‖ «⟦\d⟧ ⟦\d⟧⋆» (f ‖ b)
           ‖ «- ‖ ""»
             ((«⟦\d⟧» ("" ‖ _))⋆ «⟦\d⟧»
              ‖ 0o («⟦0-7⟧» ("" ‖ _))⋆ «⟦0-7⟧»
              ‖ 0b («⟦01⟧» ("" ‖ _))⋆ «⟦01⟧»
              ‖ 0x («⟦0-9A-Fa-f⟧» ("" ‖ _))⋆ «⟦0-9A-Fa-f⟧»))
          ⟦\t ⟧⋆
          ,
          ⟦\t ⟧⋆)⋆
         («% ⟦0-9A-Z_a-z⟧ ⟦0-9A-Z_a-z⟧⋆»
          ‖ «⟦A-Z_a-z⟧ ⟦0-9A-Z_a-z⟧⋆»
          ‖ «⟦\d⟧ ⟦\d⟧⋆» (f ‖ b)
          ‖ «- ‖ ""»
            ((«⟦\d⟧» ("" ‖ _))⋆ «⟦\d⟧»
             ‖ 0o («⟦0-7⟧» ("" ‖ _))⋆ «⟦0-7⟧»
             ‖ 0b («⟦01⟧» ("" ‖ _))⋆ «⟦01⟧»
             ‖ 0x («⟦0-9A-Fa-f⟧» ("" ‖ _))⋆ «⟦0-9A-Fa-f⟧»))
         ‖ ""))
     ‖ "")
    ⟦\t ⟧⋆
    (";" ⟦^\n\r⟧⋆ ‖ "")
    |}]
;;

let%expect_test "Parser test" =
  let case s =
    Wisc_asm.For_testing.run_parse s
    |> [%sexp_of: Sexp.t Or_error.t]
    |> Expectree.sexp_to_string
    |> print_endline
  in
  case "";
  [%expect {| Ok╶╴• |}];
  case "dat";
  [%expect {|
    Ok
    ╰─╴Instruction
       ╰─╴opcode╶╴dat
    |}];
  case "instr 123, %hi, lbl, 4f";
  [%expect
    {|
    Ok
    ╰─╴Instruction
       ├─╴opcode╶╴instr
       ╰─╴operands
          ├─╴Constant╶╴123
          ├─╴Register╶╴%hi
          ├─╴Label
          │  ├─╴Global
          │  ╰─╴lbl
          ╰─╴Label
             ├─╴Local
             ├─╴4
             ╰─╴Forwards
    |}];
  case "instr %hi";
  [%expect
    {|
    Ok
    ╰─╴Instruction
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
    Ok
    ├─╴Label_def
    │  ├─╴Global
    │  ╰─╴label
    ├─╴Instruction
    │  ├─╴opcode╶╴sto
    │  ╰─╴operands
    │     ├─╴Register╶╴%0
    │     ├─╴Label
    │     │  ├─╴Global
    │     │  ╰─╴label
    │     ╰─╴Label
    │        ├─╴Local
    │        ├─╴3
    │        ╰─╴Backwards
    ╰─╴Instruction
       ├─╴opcode╶╴dat
       ╰─╴operands
          ╰─╴Constant╶╴123
    |}];
  ()
;;
