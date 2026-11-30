open! Core
open! Expect_test_helpers_core

let to_string = Net_stringable.To_string.cidr_to_string
let of_string = Net_stringable.Of_string.cidr_of_string

let cidr_generator =
  let%map.Quickcheck.Generator addr = Int.gen_incl 0 0xFF_FF_FF_FF
  and bits = Int.gen_incl 0 32 in
  let shift = 32 - bits in
  (bits lsl 32) lor ((addr lsr shift) lsl shift) |> Int63.of_int
;;

let%test_unit "Round trips" =
  Quickcheck.test
    ~sexp_of:(fun i -> to_string i |> Atom)
    cidr_generator
    ~f:(fun cidr -> assert (Int63.equal cidr (of_string (to_string cidr))))
;;

let%test_unit "to_string should not raise or crash on non-sense input" =
  Quickcheck.test
    ~sexp_of:Int63.sexp_of_t
    Int63.quickcheck_generator
    ~f:(fun maybe_nonsense_input ->
      print_endline (to_string maybe_nonsense_input : string))
;;

let%expect_test "to_string" =
  let test i = Int63.of_int i |> to_string |> print_endline in
  test 0x00_00_00_00_00;
  [%expect {| 0.0.0.0/0 |}];
  test 0x20_FF_FF_FF_FF;
  [%expect {| 255.255.255.255/32 |}];
  test 0x10_7F_00_00_01;
  [%expect {| 127.0.0.1/16 |}];
  test 0x01_0A_64_00_00;
  [%expect {| 10.100.0.0/1 |}];
  test 0x18_C0_A8_01_65;
  [%expect {| 192.168.1.101/24 |}]
;;

let%test_unit "Matches reference implementation" =
  Quickcheck.test
    ~sexp_of:(fun i -> Reference_implementation.To_string.cidr_to_string i |> Atom)
    cidr_generator
    ~f:(fun cidr ->
      assert (
        String.equal
          (to_string cidr)
          (Reference_implementation.To_string.cidr_to_string cidr)))
;;

let%expect_test "of_string should handle bad strings" =
  Quickcheck.test String.quickcheck_generator ~sexp_of:sexp_of_string ~f:(fun maybe_bad ->
    let result = Option.try_with (fun () -> of_string maybe_bad) in
    let reference_result =
      Option.try_with (fun () ->
        Reference_implementation.Of_string.cidr_of_string maybe_bad)
    in
    assert (([%equal: Int63.t option] [@mode local]) result reference_result))
;;

let%expect_test "Correct behavior of of_string" =
  let test string =
    of_string string
    |> Int63.to_int_exn
    |> sprintf "%010x"
    |> Core.String.to_list
    |> List.groupi ~break:(fun i _ _ -> i mod 2 = 0)
    |> Core.List.intersperse ~sep:[ '_' ]
    |> List.concat
    |> String.of_char_list
    |> print_endline
  in
  test "10.0.0.0/8";
  [%expect {| 08_0a_00_00_00 |}];
  test "11.0.0.0/8";
  [%expect {| 08_0b_00_00_00 |}];
  test "9.0.0.0/16";
  [%expect {| 10_09_00_00_00 |}];
  test "15.59.1.17/32";
  [%expect {| 20_0f_3b_01_11 |}];
  test "100.1.1.0/24";
  [%expect {| 18_64_01_01_00 |}];
  test "255.255.255.255/32";
  [%expect {| 20_ff_ff_ff_ff |}];
  test "0.0.0.0/0";
  [%expect {| 00_00_00_00_00 |}];
  test "224.8.255.0/24";
  [%expect {| 18_e0_08_ff_00 |}]
;;

let%expect_test "of_string shouldn't accept octals" =
  require_does_raise (fun () -> of_string "010.010.010.010/32");
  require_does_raise (fun () -> of_string "8.8.8.010/32");
  require_does_raise (fun () -> of_string "8.8.010.8/32");
  require_does_raise (fun () -> of_string "8.010.8.8/32");
  require_does_raise (fun () -> of_string "010.8.8.8/32");
  require_does_raise (fun () -> of_string "10.8.8.8/032");
  [%expect
    {|
    ("Invalid CIDR" (str 010.010.010.010/32))
    ("Invalid CIDR" (str 8.8.8.010/32))
    ("Invalid CIDR" (str 8.8.010.8/32))
    ("Invalid CIDR" (str 8.010.8.8/32))
    ("Invalid CIDR" (str 010.8.8.8/32))
    ("Invalid CIDR" (str 10.8.8.8/032))
    |}]
;;

let%expect_test "of_string rejects hex at the end of the string" =
  require_does_raise (fun () -> of_string "10.0.0.0/0xa");
  [%expect {| ("Invalid CIDR" (str 10.0.0.0/0xa)) |}]
;;

let%expect_test "of_string should not accept octets or bits that are too large" =
  require_does_raise (fun () -> of_string "256.0.0.0/0");
  require_does_raise (fun () -> of_string "0.256.0.0/0");
  require_does_raise (fun () -> of_string "0.0.256.0/0");
  require_does_raise (fun () -> of_string "0.0.0.256/0");
  require_does_raise (fun () -> of_string "0.0.0.0/33");
  require_does_raise (fun () -> of_string "256.256.256.256/33");
  [%expect
    {|
    ("Invalid CIDR" (str 256.0.0.0/0))
    ("Invalid CIDR" (str 0.256.0.0/0))
    ("Invalid CIDR" (str 0.0.256.0/0))
    ("Invalid CIDR" (str 0.0.0.256/0))
    ("Invalid CIDR" (str 0.0.0.0/33))
    ("Invalid CIDR" (str 256.256.256.256/33))
    |}]
;;

let%expect_test "of_string should not accept preceding or trailing characters" =
  require_does_raise (fun () -> of_string " 0.0.0.0/32");
  require_does_raise (fun () -> of_string "0.0.0.0/32 ");
  require_does_raise (fun () -> of_string " 255.0.0.0/32");
  require_does_raise (fun () -> of_string "0.0.0.100/32 ");
  [%expect
    {|
    ("Invalid CIDR" (str " 0.0.0.0/32"))
    ("Invalid CIDR" (str "0.0.0.0/32 "))
    ("Invalid CIDR" (str " 255.0.0.0/32"))
    ("Invalid CIDR" (str "0.0.0.100/32 "))
    |}]
;;

let%expect_test "of_string should not accept IPs" =
  require_does_raise (fun () -> of_string "0.0.0.0");
  [%expect {| ("Invalid CIDR" (str 0.0.0.0)) |}]
;;

let cidr_looking_generator =
  let open Quickcheck.Generator.Let_syntax in
  let octet =
    Quickcheck.Generator.weighted_union
      [ 0.9, Int.gen_incl 0 255; 0.05, return (-1); 0.05, Int.gen_incl 256 1000 ]
    >>| Int.to_string
  in
  let bits =
    Quickcheck.Generator.weighted_union
      [ 0.9, Int.gen_incl 0 32; 0.05, return (-1); 0.05, Int.gen_incl 33 200 ]
    >>| Int.to_string
  in
  let%bind num_octets = Int.gen_incl 3 5
  and num_bits = Int.gen_incl 0 2 in
  let%map octets = List.gen_with_length num_octets octet
  and bits = List.gen_with_length num_bits bits in
  String.concat ~sep:"." octets ^ "/" ^ String.concat ~sep:"/" bits
;;

let%expect_test "CIDR looking strings should not pass if they're invalid" =
  Quickcheck.test cidr_looking_generator ~sexp_of:sexp_of_string ~f:(fun cidr_looking ->
    let result = Option.try_with (fun () -> of_string cidr_looking) in
    let reference_result =
      Option.try_with (fun () ->
        Reference_implementation.Of_string.cidr_of_string cidr_looking)
    in
    assert (([%equal: Int63.t option] [@mode local]) result reference_result))
;;
