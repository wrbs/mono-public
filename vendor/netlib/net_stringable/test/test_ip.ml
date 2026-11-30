open! Core
open! Expect_test_helpers_core

let to_string = Net_stringable.To_string.ip_to_string
let of_string = Net_stringable.Of_string.ip_of_string

let addr_generator =
  Int.gen_incl 0 0xFF_FF_FF_FF |> Quickcheck.Generator.map ~f:Int63.of_int
;;

let%expect_test "Round trips" =
  Quickcheck.test
    ~sexp_of:(fun i -> to_string i |> Atom)
    addr_generator
    ~f:(fun addr -> assert (Int63.equal addr (of_string (to_string addr))))
;;

let%expect_test "to_string should not raise or crash on non-sense input" =
  Quickcheck.test
    ~sexp_of:Int63.sexp_of_t
    Int63.quickcheck_generator
    ~f:(fun maybe_nonsense_input ->
      ignore (Sys.opaque_identity (to_string maybe_nonsense_input) : string))
;;

let%expect_test "to_string" =
  let test i = Int63.of_int i |> to_string |> print_endline in
  test 0x00_00_00_00;
  [%expect {| 0.0.0.0 |}];
  test 0xFF_FF_FF_FF;
  [%expect {| 255.255.255.255 |}];
  test 0x7F_00_00_01;
  [%expect {| 127.0.0.1 |}];
  test 0x0A_64_00_00;
  [%expect {| 10.100.0.0 |}];
  test 0xC0_A8_01_65;
  [%expect {| 192.168.1.101 |}]
;;

let%expect_test "Matches reference implementation" =
  Quickcheck.test
    ~sexp_of:(fun i -> Reference_implementation.To_string.ip_to_string i |> Atom)
    addr_generator
    ~f:(fun addr ->
      assert (
        String.equal
          (to_string addr)
          (Reference_implementation.To_string.ip_to_string addr)))
;;

let%expect_test "of_string should handle bad strings" =
  Quickcheck.test String.quickcheck_generator ~sexp_of:sexp_of_string ~f:(fun maybe_bad ->
    let result = Option.try_with (fun () -> of_string maybe_bad) in
    let reference_result =
      Option.try_with (fun () ->
        Reference_implementation.Of_string.ip_of_string maybe_bad)
    in
    assert (([%equal: Int63.t option] [@mode local]) result reference_result))
;;

let%expect_test "Correct behavior of of_string" =
  let test string =
    of_string string
    |> Int63.to_int_exn
    |> sprintf "%08x"
    |> Core.String.to_list
    |> List.groupi ~break:(fun i _ _ -> i mod 2 = 0)
    |> Core.List.intersperse ~sep:[ '_' ]
    |> List.concat
    |> String.of_char_list
    |> print_endline
  in
  test "0.0.0.0";
  [%expect {| 00_00_00_00 |}];
  test "0.0.0.1";
  [%expect {| 00_00_00_01 |}];
  test "0.0.0.5";
  [%expect {| 00_00_00_05 |}];
  test "0.0.1.0";
  [%expect {| 00_00_01_00 |}];
  test "0.0.1.5";
  [%expect {| 00_00_01_05 |}];
  test "10.0.1.0";
  [%expect {| 0a_00_01_00 |}];
  test "10.5.21.0";
  [%expect {| 0a_05_15_00 |}];
  test "10.5.21.6";
  [%expect {| 0a_05_15_06 |}];
  test "224.5.21.6";
  [%expect {| e0_05_15_06 |}];
  test "224.8.0.0";
  [%expect {| e0_08_00_00 |}];
  test "224.8.255.0";
  [%expect {| e0_08_ff_00 |}];
  test "224.9.0.255";
  [%expect {| e0_09_00_ff |}];
  test "255.255.255.255";
  [%expect {| ff_ff_ff_ff |}]
;;

let%expect_test "of_string shouldn't accept octals" =
  require_does_raise (fun () -> of_string "010.010.010.010");
  require_does_raise (fun () -> of_string "8.8.8.010");
  require_does_raise (fun () -> of_string "8.8.010.8");
  require_does_raise (fun () -> of_string "8.010.8.8");
  require_does_raise (fun () -> of_string "010.8.8.8");
  [%expect
    {|
    ("Invalid IPv4" (str 010.010.010.010))
    ("Invalid IPv4" (str 8.8.8.010))
    ("Invalid IPv4" (str 8.8.010.8))
    ("Invalid IPv4" (str 8.010.8.8))
    ("Invalid IPv4" (str 010.8.8.8))
    |}]
;;

let%expect_test "of_string should not accept octets that are too large" =
  require_does_raise (fun () -> of_string "256.0.0.0");
  require_does_raise (fun () -> of_string "0.256.0.0");
  require_does_raise (fun () -> of_string "0.0.256.0");
  require_does_raise (fun () -> of_string "0.0.0.256");
  require_does_raise (fun () -> of_string "256.256.256.256");
  [%expect
    {|
    ("Invalid IPv4" (str 256.0.0.0))
    ("Invalid IPv4" (str 0.256.0.0))
    ("Invalid IPv4" (str 0.0.256.0))
    ("Invalid IPv4" (str 0.0.0.256))
    ("Invalid IPv4" (str 256.256.256.256))
    |}]
;;

let%expect_test "of_string should not accept preceding or trailing characters" =
  require_does_raise (fun () -> of_string " 0.0.0.0");
  require_does_raise (fun () -> of_string "0.0.0.0 ");
  require_does_raise (fun () -> of_string " 255.0.0.0");
  require_does_raise (fun () -> of_string "0.0.0.100 ");
  [%expect
    {|
    ("Invalid IPv4" (str " 0.0.0.0"))
    ("Invalid IPv4" (str "0.0.0.0 "))
    ("Invalid IPv4" (str " 255.0.0.0"))
    ("Invalid IPv4" (str "0.0.0.100 "))
    |}]
;;

let ip_looking_generator =
  let open Quickcheck.Generator.Let_syntax in
  let octet =
    Quickcheck.Generator.weighted_union
      [ 0.9, Int.gen_incl 0 255; 0.05, return (-1); 0.05, Int.gen_incl 256 1000 ]
    >>| Int.to_string
  in
  let%bind num_octets = Int.gen_incl 3 5 in
  let%map list = List.gen_with_length num_octets octet in
  String.concat ~sep:"." list
;;

let%expect_test "IP looking strings should not pass if they're invalid" =
  Quickcheck.test ip_looking_generator ~sexp_of:sexp_of_string ~f:(fun ip_looking ->
    let result = Option.try_with (fun () -> of_string ip_looking) in
    let reference_result =
      Option.try_with (fun () ->
        Reference_implementation.Of_string.ip_of_string ip_looking)
    in
    assert (([%equal: Int63.t option] [@mode local]) result reference_result))
;;
