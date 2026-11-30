open! Core
open! Async
open! Expect_test_helpers_core
open! Expect_test_helpers_async
open Am_running_test

let%expect_test "[am_running_test]" =
  print_s [%message (am_running_test : bool)];
  [%expect {| (am_running_test true) |}];
  return ()
;;

let print_am_running_test_exe = "bin/print_am_running_test.exe"

let%expect_test "[am_running_test] in a subprocess" =
  let%bind () = Process.run_forwarding_exn ~prog:print_am_running_test_exe ~args:[] () in
  [%expect {| (am_running_test true) |}];
  return ()
;;

let%expect_test "[am_running_test] in a subprocess without [TESTING_FRAMEWORK]" =
  let%bind () =
    Process.run_forwarding_exn
      ~prog:print_am_running_test_exe
      ~args:[]
      ~env:(`Replace [])
      ()
  in
  [%expect {| (am_running_test false) |}];
  return ()
;;
