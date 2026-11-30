open! Core
open! Wisc
module Simulator = Wisc_hw.Simulator

let u16 = U16.of_int_exn
let words l = Iarray.of_list_map l ~f:u16
let print_trace sim = print_s [%sexp (Simulator.trace sim : Driver.Trace.t)]

let print_dump sim ~addr ~len =
  print_s [%sexp (Simulator.dump sim ~addr:(u16 addr) ~len:(u16 len) : U16.Hex.t array)]
;;

let%expect_test "startup state" =
  let sim = Simulator.create () in
  print_trace sim;
  [%expect
    {|
    ((pc 0) (r1 0) (r2 0) (r3 0) (r4 0) (r5 0) (r6 0) (r7 0) (r8 0) (r9 0)
     (ra 0) (rb 0) (rc 0) (rd 0) (re 0))
    |}]
;;

let%expect_test "write then dump" =
  let sim = Simulator.create () in
  print_dump sim ~addr:0x100 ~len:4;
  [%expect {| (0000 0000 0000 0000) |}];
  Simulator.write sim ~addr:(u16 0x100) ~data:(words [ 0x1234; 0xabcd; 0xffff; 0x0001 ]);
  print_dump sim ~addr:0xff ~len:6;
  [%expect {| (0000 1234 abcd ffff 0001 0000) |}];
  (* partial overwrite *)
  Simulator.write sim ~addr:(u16 0x101) ~data:(words [ 0x5555 ]);
  print_dump sim ~addr:0x100 ~len:4;
  [%expect {| (1234 5555 ffff 0001) |}]
;;

let%expect_test "escape character in data, both directions" =
  let sim = Simulator.create () in
  let escape = Char.to_int Uart_conventions.escape_char in
  let data =
    [ (escape lsl 8) lor escape
    ; escape
    ; escape lsl 8
    ; (Char.to_int Uart_conventions.escaped_escape lsl 8) lor escape
    ; (escape lsl 8) lor Char.to_int Uart_conventions.reset_char
    ]
  in
  Simulator.write sim ~addr:(u16 0x40) ~data:(words data);
  print_dump sim ~addr:0x40 ~len:(List.length data);
  [%expect {| (2e2e 002e 2e00 652e 2e52) |}];
  print_trace sim;
  [%expect
    {|
    ((pc 0) (r1 0) (r2 0) (r3 0) (r4 0) (r5 0) (r6 0) (r7 0) (r8 0) (r9 0)
     (ra 0) (rb 0) (rc 0) (rd 0) (re 0))
    |}]
;;

let%expect_test "zero length write and dump" =
  let sim = Simulator.create () in
  Simulator.write sim ~addr:(u16 0x10) ~data:(words []);
  print_dump sim ~addr:0x10 ~len:0;
  [%expect {| () |}];
  (* still in sync afterwards *)
  Simulator.write sim ~addr:(u16 0x10) ~data:(words [ 7 ]);
  print_dump sim ~addr:0x10 ~len:1;
  [%expect {| (0007) |}]
;;

let%expect_test "addresses wrap around" =
  let sim = Simulator.create () in
  Simulator.write sim ~addr:(u16 0xfffe) ~data:(words [ 1; 2; 3; 4 ]);
  print_dump sim ~addr:0xfffe ~len:4;
  [%expect {| (0001 0002 0003 0004) |}];
  print_dump sim ~addr:0 ~len:2;
  [%expect {| (0003 0004) |}]
;;

let%expect_test "large write and dump" =
  let sim = Simulator.create () in
  let len = 1000 in
  let data = Iarray.init len ~f:(fun i -> u16 (i * 7919 land 0xffff)) in
  Simulator.write sim ~addr:(u16 0x2000) ~data;
  let dumped = Simulator.dump sim ~addr:(u16 0x2000) ~len:(u16 len) in
  print_s [%sexp (Iarray.equal U16.equal data (Iarray.of_array dumped) : bool)];
  [%expect {| true |}]
;;

let%expect_test "command ids wrap around" =
  let sim = Simulator.create () in
  for i = 0 to 300 do
    match i % 3 with
    | 0 -> Simulator.write sim ~addr:(u16 i) ~data:(words [ i ])
    | 1 -> ignore (Simulator.trace sim : Driver.Trace.t)
    | _ -> ignore (Simulator.dump sim ~addr:(u16 (i - 2)) ~len:(u16 1) : U16.t array)
  done;
  print_dump sim ~addr:297 ~len:4;
  [%expect {| (0129 0000 0000 012c) |}]
;;

let%expect_test "reset" =
  let sim = Simulator.create () in
  (* [mov %1, 5] then spin *)
  Simulator.write sim ~addr:(u16 0) ~data:(Wisc_asm.assemble "  mov %1, 5\n:l\n  j l");
  Simulator.step sim;
  Simulator.step sim;
  print_trace sim;
  [%expect
    {|
    ((pc 2) (r1 5) (r2 0) (r3 0) (r4 0) (r5 0) (r6 0) (r7 0) (r8 0) (r9 0)
     (ra 0) (rb 0) (rc 0) (rd 0) (re 0))
    |}];
  Simulator.reset sim;
  (* CPU state is cleared, memory is not *)
  print_trace sim;
  [%expect
    {|
    ((pc 0) (r1 0) (r2 0) (r3 0) (r4 0) (r5 0) (r6 0) (r7 0) (r8 0) (r9 0)
     (ra 0) (rb 0) (rc 0) (rd 0) (re 0))
    |}];
  print_dump sim ~addr:0 ~len:2;
  [%expect {| (01f0 0005) |}];
  (* and commands keep working (ids restart on both sides) *)
  Simulator.reset sim;
  Simulator.reset sim;
  Simulator.step sim;
  Simulator.step sim;
  print_trace sim;
  [%expect
    {|
    ((pc 2) (r1 5) (r2 0) (r3 0) (r4 0) (r5 0) (r6 0) (r7 0) (r8 0) (r9 0)
     (ra 0) (rb 0) (rc 0) (rd 0) (re 0))
    |}]
;;

let%expect_test "step executes one instruction at a time" =
  let sim = Simulator.create () in
  let prog =
    Wisc_asm.assemble
      {|
  mov %1, 3          ; immediate
  add %2, %1, %1     ; no immediate
  add %3, 100, 200   ; two immediates
  sto 0x50, %3       ; memory write
  lda %4, 0x50       ; memory read
.1
  j 1b
|}
  in
  Simulator.write sim ~addr:(u16 0) ~data:prog;
  for _ = 1 to 7 do
    Simulator.step sim;
    let { Driver.Trace.pc; r1; r2; r3; r4; _ } = Simulator.trace sim in
    print_s
      [%message (pc : U16.Hex.t) (r1 : U16.t) (r2 : U16.t) (r3 : U16.t) (r4 : U16.t)]
  done;
  [%expect
    {|
    ((pc 0002) (r1 3) (r2 0) (r3 0) (r4 0))
    ((pc 0003) (r1 3) (r2 6) (r3 0) (r4 0))
    ((pc 0006) (r1 3) (r2 6) (r3 300) (r4 0))
    ((pc 0008) (r1 3) (r2 6) (r3 300) (r4 0))
    ((pc 000a) (r1 3) (r2 6) (r3 300) (r4 300))
    ((pc 000a) (r1 3) (r2 6) (r3 300) (r4 300))
    ((pc 000a) (r1 3) (r2 6) (r3 300) (r4 300))
    |}]
;;

let%expect_test "run and break" =
  let sim = Simulator.create () in
  let prog = Wisc_asm.assemble {|
.1
  add %1, %1, 1
  j 1b
|} in
  Simulator.write sim ~addr:(u16 0) ~data:prog;
  let r1 () = U16.to_int (Simulator.trace sim).r1 in
  Simulator.run sim;
  Simulator.advance sim ~cycles:1_000;
  Simulator.break sim;
  let a = r1 () in
  (* paused: nothing moves *)
  Simulator.advance sim ~cycles:1_000;
  let b = r1 () in
  (* tracing while running is fine too *)
  Simulator.run sim;
  Simulator.advance sim ~cycles:1_000;
  let c = r1 () in
  Simulator.advance sim ~cycles:1_000;
  let d = r1 () in
  Simulator.break sim;
  print_s
    [%message
      (a > 0 : bool) (a = b : bool) (c > b : bool) (d > c : bool) (a : int) (d : int)];
  [%expect
    {| (("a > 0" true) ("a = b" true) ("c > b" true) ("d > c" true) (a 201) (d 602)) |}]
;;

let%expect_test "run straight after break" =
  let sim = Simulator.create () in
  Simulator.write
    sim
    ~addr:(u16 0)
    ~data:(Wisc_asm.assemble ".1\n  add %1, %1, 1\n  j 1b");
  Simulator.run sim;
  Simulator.advance sim ~cycles:100;
  Simulator.break sim;
  Simulator.run sim;
  Simulator.advance sim ~cycles:100;
  Simulator.break sim;
  let a = U16.to_int (Simulator.trace sim).r1 in
  Simulator.run sim;
  Simulator.advance sim ~cycles:100;
  Simulator.break sim;
  let b = U16.to_int (Simulator.trace sim).r1 in
  print_s [%message (a : int) (b : int)];
  [%expect {| ((a 41) (b 62)) |}]
;;

(* As above, but with the host side running at a (very fast) uart-like pace, so the
   controller has to wait on [ready]/[valid]. *)
let%expect_test "paced like a uart" =
  let sim = Simulator.create ~cycles_per_byte:13 () in
  let escape = Char.to_int Uart_conventions.escape_char in
  let data = [ (escape lsl 8) lor escape; 0x1234; escape; 0xffff ] in
  Simulator.write sim ~addr:(u16 0x40) ~data:(words data);
  print_dump sim ~addr:0x40 ~len:4;
  [%expect {| (2e2e 1234 002e ffff) |}];
  Simulator.write
    sim
    ~addr:(u16 0)
    ~data:(Wisc_asm.assemble "  mov %2, 7\n.1\n  add %1, %1, 1\n  j 1b");
  Simulator.step sim;
  Simulator.step sim;
  print_trace sim;
  [%expect {|
    ((pc 4) (r1 1) (r2 7) (r3 0) (r4 0) (r5 0) (r6 0) (r7 0) (r8 0) (r9 0)
     (ra 0) (rb 0) (rc 0) (rd 0) (re 0))
    |}];
  Simulator.run sim;
  Simulator.advance sim ~cycles:1_000;
  Simulator.break sim;
  Simulator.run sim;
  Simulator.advance sim ~cycles:1_000;
  let r1 = U16.to_int (Simulator.trace sim).r1 in
  Simulator.break sim;
  print_s [%message (r1 > 100 : bool)];
  [%expect {| ("r1 > 100" true) |}];
  Simulator.reset sim;
  print_trace sim;
  [%expect {|
    ((pc 0) (r1 0) (r2 0) (r3 0) (r4 0) (r5 0) (r6 0) (r7 0) (r8 0) (r9 0)
     (ra 0) (rb 0) (rc 0) (rd 0) (re 0))
    |}];
  print_dump sim ~addr:0x40 ~len:4;
  [%expect {| (2e2e 1234 002e ffff) |}]
;;

let%expect_test "log: words reach the host in order, blocking the cpu until taken" =
  (* a slow uart, so the cpu outpaces it and blocks *)
  let sim = Simulator.create ~cycles_per_byte:20 () in
  Simulator.write
    sim
    ~addr:(u16 0)
    ~data:
      (Wisc_asm.assemble
         {|
  sto 0x3FF8, 0x2e2e
  mov %1, 0x1234
  mov %2, 8
.1
  sto 0x3FF8, %1
  add %1, %1, 0x1111
  sub %2, %2, 1
  bnz %2, 1b
.2
  j 2b
|});
  Simulator.run sim;
  Simulator.advance sim ~cycles:100;
  (* a read long enough that logs go out in the middle of it *)
  print_dump sim ~addr:0 ~len:20;
  Simulator.advance sim ~cycles:2_000;
  print_endline "";
  print_trace sim;
  [%expect {|
    2e2e123423453456(c0ff 3ff8 2e2e 01f0 1234 02f0 0008 c0f1 3ff8 011f 1111 122f 0001 d032 f0f0
     fff9 f0f0 0000 0000 0000)
    456756786789789a89ab
    ((pc 16) (r1 39612) (r2 0) (r3 0) (r4 0) (r5 0) (r6 0) (r7 0) (r8 0)
     (r9 0) (ra 0) (rb 0) (rc 0) (rd 0) (re 0))
    |}]
;;
