open! Core
open! Expect_test_helpers_core

let%expect_test _ =
  print_and_check_container_sexps
    (module Sockaddr.Addr)
    [ Sockaddr.Addr.of_string "10.0.0.0"
    ; Sockaddr.Addr.of_string "127.0.0.1"
    ; Sockaddr.Addr.of_string "255.255.255.255"
    ];
  [%expect
    {|
    (Set (10.0.0.0 127.0.0.1 255.255.255.255))
    (Map (
      (10.0.0.0        0)
      (127.0.0.1       1)
      (255.255.255.255 2)))
    (Hash_set (10.0.0.0 127.0.0.1 255.255.255.255))
    (Table (
      (10.0.0.0        0)
      (127.0.0.1       1)
      (255.255.255.255 2)))
    |}]
;;

let%expect_test _ =
  print_and_check_container_sexps
    (module Sockaddr.Addr.Option)
    [ Sockaddr.Addr.Option.none
    ; Sockaddr.Addr.Option.some (Sockaddr.Addr.of_string "10.0.0.0")
    ; Sockaddr.Addr.Option.some (Sockaddr.Addr.of_string "127.0.0.1")
    ; Sockaddr.Addr.Option.some (Sockaddr.Addr.of_string "255.255.255.255")
    ];
  [%expect
    {|
    (Set (
      ()
      (10.0.0.0)
      (127.0.0.1)
      (255.255.255.255)))
    (Map (
      (() 0)
      ((10.0.0.0)        1)
      ((127.0.0.1)       2)
      ((255.255.255.255) 3)))
    (Hash_set (
      ()
      (10.0.0.0)
      (127.0.0.1)
      (255.255.255.255)))
    (Table (
      (() 0)
      ((10.0.0.0)        1)
      ((127.0.0.1)       2)
      ((255.255.255.255) 3)))
    |}]
;;

let%expect_test _ =
  print_and_check_container_sexps
    (module Sockaddr)
    [ Sockaddr.of_string "10.0.0.0:0"
    ; Sockaddr.of_string "127.0.0.1:12345"
    ; Sockaddr.of_string "255.255.255.255:65535"
    ];
  [%expect
    {|
    (Set (10.0.0.0:0 127.0.0.1:12345 255.255.255.255:65535))
    (Map (
      (10.0.0.0:0            0)
      (127.0.0.1:12345       1)
      (255.255.255.255:65535 2)))
    (Hash_set (10.0.0.0:0 127.0.0.1:12345 255.255.255.255:65535))
    (Table (
      (10.0.0.0:0            0)
      (127.0.0.1:12345       1)
      (255.255.255.255:65535 2)))
    |}]
;;

let%expect_test _ =
  print_and_check_container_sexps
    (module Sockaddr.Option)
    [ Sockaddr.Option.none
    ; Sockaddr.Option.some (Sockaddr.of_string "10.0.0.0:0")
    ; Sockaddr.Option.some (Sockaddr.of_string "127.0.0.1:12345")
    ; Sockaddr.Option.some (Sockaddr.of_string "255.255.255.255:65535")
    ];
  [%expect
    {|
    (Set (
      ()
      (10.0.0.0:0)
      (127.0.0.1:12345)
      (255.255.255.255:65535)))
    (Map (
      (() 0)
      ((10.0.0.0:0)            1)
      ((127.0.0.1:12345)       2)
      ((255.255.255.255:65535) 3)))
    (Hash_set (
      ()
      (10.0.0.0:0)
      (127.0.0.1:12345)
      (255.255.255.255:65535)))
    (Table (
      (() 0)
      ((10.0.0.0:0)            1)
      ((127.0.0.1:12345)       2)
      ((255.255.255.255:65535) 3)))
    |}]
;;

let sockaddrs =
  [ "0.0.0.0:0"
  ; "0.0.0.0:32567"
  ; "0.0.0.0:32568"
  ; "10.0.0.0:80"
  ; "127.0.0.1:22"
  ; "192.168.1.1:88"
  ; "192.168.1.1:65535"
  ; "255.255.255.255:65535"
  ]
  |> List.map ~f:Sockaddr.of_string
;;

let%expect_test "mcast" =
  let mcast = Sockaddr.Mcast.of_string "224.0.0.1:12345" in
  let addr = Sockaddr.Mcast.addr mcast in
  print_s
    [%message
      (mcast : Sockaddr.Mcast.t)
        (* Either works *)
        (addr : Sockaddr.Addr.Mcast.t)
        (addr : Sockaddr.Mcast.Addr.t)];
  [%expect
    {|
    ((mcast 224.0.0.1:12345)
     (addr  224.0.0.1)
     (addr  224.0.0.1))
    |}];
  require_does_raise (fun () -> Sockaddr.Mcast.of_string "123.0.0.1:12345");
  [%expect
    {|
    (Failure
     "of_string failed on 123.0.0.1:12345 with (\"Sockaddr.Mcast: not a multicast address\" 123.0.0.1:12345)")
    |}]
;;

(* We wish to demonstrate that the C functions in sockaddr.h still correctly convert from
   the [Sockaddr.t] representation into [in_addr] and a port. To do this, we have a stub
   that uses those functions to convert a [Sockaddr.t] to a string, and we compare this
   against the ocaml-side implementation of [Sockaddr.to_string]. *)
external test_sockaddr_to_string
  :  Sockaddr.t
  -> string
  = "test_sockaddr_h_sockaddr_to_string"

let%expect_test _ =
  List.iter sockaddrs ~f:(fun sockaddr ->
    let expect = Sockaddr.to_string sockaddr in
    let actual = test_sockaddr_to_string sockaddr in
    require
      (String.equal expect actual)
      ~if_false_then_print_s:
        (lazy [%message "sockaddr_h_to_string comparison failed" ~expect ~actual]));
  [%expect {| |}]
;;

(* Test that parsing of [struct sockaddr_in] on the C-side returns the same [Sockaddr.t]. *)
external test_sockaddr_to_val_sockaddr
  :  Sockaddr.t
  -> Sockaddr.t
  = "test_sockaddr_h_val_sockaddr"

let%expect_test _ =
  List.iter sockaddrs ~f:(fun sockaddr ->
    let expect = sockaddr in
    let actual = test_sockaddr_to_val_sockaddr sockaddr in
    require_equal (module Sockaddr) expect actual);
  [%expect {| |}]
;;

external test_sockaddr_to_val_sockaddr_addr
  :  Sockaddr.t
  -> Sockaddr.Addr.t
  = "test_sockaddr_h_val_sockaddr_addr"

let%expect_test _ =
  List.iter sockaddrs ~f:(fun sockaddr ->
    let expect = Sockaddr.addr sockaddr in
    let actual = test_sockaddr_to_val_sockaddr_addr sockaddr in
    require_equal (module Sockaddr.Addr) expect actual);
  [%expect {| |}]
;;

let%test_unit _ =
  let mcast_ips =
    [ "224.0.0.0"; "224.0.130.71"; "233.54.12.29"; "239.229.3.6"; "239.255.255.255" ]
  in
  List.iter mcast_ips ~f:(fun ip ->
    let t = Sockaddr.Addr.of_string ip in
    [%test_result: bool] ~expect:true (Sockaddr.Addr.is_multicast t));
  let unicast_ips =
    [ "223.255.255.255"; "127.0.0.1"; "240.0.0.0"; "250.250.250.1"; "10.1.2.3" ]
  in
  List.iter unicast_ips ~f:(fun ip ->
    let t = Sockaddr.Addr.of_string ip in
    [%test_result: bool] ~expect:false (Sockaddr.Addr.is_multicast t))
;;

let%expect_test "Sockaddr.Addr.Mcast raises for unicast addresses" =
  print_s ([%sexp_of: Sockaddr.Addr.Mcast.t] (Sockaddr.Addr.Mcast.of_string "224.1.1.1"));
  [%expect {| 224.1.1.1 |}];
  require_does_raise (fun () -> Sockaddr.Addr.Mcast.of_string "127.0.0.1");
  [%expect {| ("Sockaddr.Addr.Mcast: not a multicast address" 127.0.0.1) |}]
;;

let%expect_test "Sockaddr.Addr.Mcast translates to appropriate mac address" =
  let test string =
    let mac_address =
      Sockaddr.Addr.Mcast.of_string string |> Sockaddr.Addr.Mcast.to_mac_address
    in
    print_s [%sexp (mac_address : Mac_address.t)]
  in
  test "224.1.2.3";
  [%expect {| 01-00-5e-01-02-03 |}];
  test "238.1.2.3";
  [%expect {| 01-00-5e-01-02-03 |}];
  test "239.255.123.177";
  [%expect {| 01-00-5e-7f-7b-b1 |}];
  test "239.255.255.255";
  [%expect {| 01-00-5e-7f-ff-ff |}];
  test "239.200.1.100";
  [%expect {| 01-00-5e-48-01-64 |}];
  test "233.54.12.101";
  [%expect {| 01-00-5e-36-0c-65 |}];
  test "233.86.230.144";
  [%expect {| 01-00-5e-56-e6-90 |}]
;;

let%expect_test "Sockaddr.Addr constants" =
  print_s ([%sexp_of: Sockaddr.Addr.t] Sockaddr.Addr.any);
  [%expect {| 0.0.0.0 |}];
  print_s ([%sexp_of: Sockaddr.Addr.t] Sockaddr.Addr.broadcast);
  [%expect {| 255.255.255.255 |}];
  print_s ([%sexp_of: Sockaddr.Addr.t] Sockaddr.Addr.localhost);
  [%expect {| 127.0.0.1 |}]
;;

external test_sockaddr_h_sockaddr_option_none
  :  unit
  -> Sockaddr.Option.t
  = "test_sockaddr_h_sockaddr_option_none"

external test_sockaddr_h_sockaddr_addr_option_none
  :  unit
  -> Sockaddr.Addr.Option.t
  = "test_sockaddr_h_sockaddr_addr_option_none"

let%expect_test "sockaddr.h option constants" =
  let sockaddr_option_none = test_sockaddr_h_sockaddr_option_none () in
  [%test_result: Sockaddr.Option.t] ~expect:Sockaddr.Option.none sockaddr_option_none;
  print_s ([%sexp_of: Sockaddr.Option.t] sockaddr_option_none);
  [%expect {| () |}];
  let sockaddr_addr_option_none = test_sockaddr_h_sockaddr_addr_option_none () in
  [%test_result: Sockaddr.Addr.Option.t]
    ~expect:Sockaddr.Addr.Option.none
    sockaddr_addr_option_none;
  print_s ([%sexp_of: Sockaddr.Addr.Option.t] sockaddr_addr_option_none);
  [%expect {| () |}]
;;

let%expect_test "[Addr.t]->[Sockaddr.Bind_to.Addr.t]" =
  let open Sockaddr in
  print_s
    [%message
      "" (Bind_to.Addr.of_addr_exn (Addr.of_string "0.0.0.0") : Sockaddr.Bind_to.Addr.t)];
  print_s
    [%message
      "" (Bind_to.Addr.of_addr_exn (Addr.of_string "1.2.3.4") : Sockaddr.Bind_to.Addr.t)];
  show_raise (fun () -> Bind_to.Addr.of_addr_exn (Addr.of_string "255.255.255.255"));
  [%expect
    {|
    ("Bind_to.Addr.of_addr_exn (Addr.of_string \"0.0.0.0\")" Any)
    ("Bind_to.Addr.of_addr_exn (Addr.of_string \"1.2.3.4\")" (Address 1.2.3.4))
    (raised (
      Failure
      "Sockaddr.Bind_to.Addr.of_addr_exn: binding to the broadcast address is not supported"))
    |}]
;;

let%expect_test "[Sockaddr.Addr.Option.none] is an invalid [Sockaddr.Addr.t]" =
  let none = Sockaddr.Addr.Option.none in
  print_s ([%sexp_of: Sockaddr.Addr.Option.t] none);
  [%expect {| () |}];
  (* The option representation is well encapsulated, but use what operations we have that
     present an int representation. *)
  require_does_raise (fun () ->
    let int_none =
      Sockaddr.Addr.Option.unchecked_value none |> Sockaddr.Addr.to_int_exn
    in
    Sockaddr.Addr.of_int_exn int_none);
  [%expect {| (Failure "Address should only use 32bits.") |}];
  require_does_raise (fun () ->
    let int_none = Sockaddr.Addr.Option.Stable.V1.to_int_exn none in
    Sockaddr.Addr.of_int_exn int_none);
  [%expect {| (Failure "Address should only use 32bits.") |}]
;;

let%expect_test "Sockaddr.unsafe_as_string_to_iobuf_poke is equivalent to \
                 Sockaddr.to_string, and doesn't write outside of expected bounds."
  =
  Quickcheck.test
    ~sexp_of:[%sexp_of: Sockaddr.t]
    Sockaddr.quickcheck_generator
    ~f:(fun sockaddr ->
      let buf = Iobuf.of_string (String.make (Sockaddr.max_length_as_string + 2) '!') in
      let len = Sockaddr.unsafe_as_string_to_iobuf_poke ~pos:1 sockaddr buf in
      let actual = Iobuf.Peek.stringo buf ~pos:1 ~len in
      let expect = Sockaddr.to_string sockaddr in
      [%test_result: string] actual ~expect ~message:"result differed from to_string";
      let iobuf_string = Iobuf.to_string buf in
      if (not (String.is_prefix iobuf_string ~prefix:"!"))
         || not (String.is_suffix iobuf_string ~suffix:"!")
      then raise_s [%message "wrote outside of expected bounds" ~iobuf_string])
;;

let%expect_test "Sockaddr.unsafe_as_string_to_iobuf_poke round-trips" =
  let cases = ref 0 in
  let buf = Iobuf.create ~len:Sockaddr.max_length_as_string in
  Quickcheck.test
    ~sexp_of:[%sexp_of: Sockaddr.t]
    Sockaddr.quickcheck_generator
    ~f:(fun sockaddr ->
      Iobuf.reset buf;
      incr cases;
      let iobuf_as_string =
        let written = Sockaddr.unsafe_as_string_to_iobuf_poke ~pos:0 sockaddr buf in
        Iobuf.resize buf ~len:written;
        Iobuf.to_string buf
      in
      let via_iobuf = Sockaddr.of_string iobuf_as_string in
      if not (Sockaddr.equal sockaddr via_iobuf)
      then
        raise_s
          [%message
            "Result via iobuf differed from to_string."
              (sockaddr : Sockaddr.t)
              (via_iobuf : Sockaddr.t)]);
  printf "checked %d cases.\n" !cases;
  [%expect {| checked 10000 cases. |}]
;;

let%expect_test "to_int63 / of_int63_exn round trip" =
  let open struct
    module type S = sig
      type t [@@deriving compare ~localize, sexp_of]

      val to_int63 : t -> Int63.t
      val of_int63_exn : Int63.t -> t
    end
  end in
  let test (type a) (module M : S with type t = a) (gen : a Quickcheck.Generator.t) =
    let trials =
      (* The default of 10_000 seems overkill. *)
      1000
    in
    Quickcheck.test ~trials ~sexp_of:[%sexp_of: M.t] gen ~f:(fun t ->
      let t' = M.to_int63 t |> M.of_int63_exn in
      if not (([%compare.equal: M.t] [@mode local]) t t')
      then raise_s [%message "Did not round trip" (t : M.t) (t' : M.t)])
  in
  let gen = Sockaddr.quickcheck_generator in
  let gen_addr = Sockaddr.Addr.quickcheck_generator in
  let gen_option =
    Quickcheck.Generator.map
      (Option.quickcheck_generator gen)
      ~f:Sockaddr.Option.of_option
  in
  let gen_addr_option =
    Quickcheck.Generator.map
      (Option.quickcheck_generator gen_addr)
      ~f:Sockaddr.Addr.Option.of_option
  in
  test (module Sockaddr.Stable.V1) gen;
  test (module Sockaddr.Stable.V2) gen;
  [%expect {| |}];
  test (module Sockaddr.Option.Stable.V1) gen_option;
  [%expect {| |}];
  test (module Sockaddr.Addr.Stable.V1) gen_addr;
  [%expect {| |}];
  test (module Sockaddr.Addr.Option.Stable.V1) gen_addr_option;
  [%expect {| |}];
  (* Did not test [Sockaddr.Mcast] because the obvious generator seems pretty bad:
     {[
       let gen_mcast_option =
         Quickcheck.Generator.filter_map
           [%quickcheck.generator: Sockaddr.t]
           ~f:(fun sockaddr ->
             if Sockaddr.Addr.is_multicast (Sockaddr.addr sockaddr)
             then Some (Sockaddr.Mcast.of_sockaddr_exn sockaddr)
             else None)
       ;;
     ]}
  *)
  ()
;;

let%expect_test "octal notation is disallowed" =
  require_does_raise (fun () -> Sockaddr.of_string "010.010.010.010:53");
  require_does_raise (fun () -> Sockaddr.of_string "8.8.8.010:53");
  require_does_raise (fun () -> Sockaddr.of_string "8.8.010.8:53");
  require_does_raise (fun () -> Sockaddr.of_string "8.010.8.8:53");
  require_does_raise (fun () -> Sockaddr.of_string "010.8.8.8:53");
  [%expect
    {|
    (Failure "Sockaddr.of_string: invalid argument \"010.010.010.010:53\"")
    (Failure "Sockaddr.of_string: invalid argument \"8.8.8.010:53\"")
    (Failure "Sockaddr.of_string: invalid argument \"8.8.010.8:53\"")
    (Failure "Sockaddr.of_string: invalid argument \"8.010.8.8:53\"")
    (Failure "Sockaddr.of_string: invalid argument \"010.8.8.8:53\"")
    |}]
;;

let%expect_test "ports with leading zeroes are unaffected by the octal notation filter" =
  [ "0.0.0.0:0"; "0.0.0.0:00000" ]
  |> List.iter ~f:(fun addr -> print_s [%sexp (Sockaddr.of_string addr : Sockaddr.t)]);
  [%expect
    {|
    0.0.0.0:0
    0.0.0.0:0
    |}]
;;
