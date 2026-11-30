open! Core

[%%c
  {|
static int before_call_count = 0;

static void before_call() { ++before_call_count; }
|}]

let reset () = [%c.no_alloc {| before_call_count = 0; |}]
let count () = [%c.no_alloc ({| return before_call_count; |} : int)]

let%expect_test "-function-entry-hook" =
  reset ();
  print_s [%message (count () : int)];
  [%expect {| ("count ()" 1) |}]
;;
