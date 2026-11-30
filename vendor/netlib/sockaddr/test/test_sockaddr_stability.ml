open! Core
open! Expect_test_helpers_core

let%expect_test "Sockaddr.Addr.Stable.V1" =
  let examples =
    [ 0x0000_0000; 0x7f00_0001; 0xe000_0001; 0xf650_874f; 0xffff_ffff ]
    |> List.map ~f:Sockaddr.Addr.of_int_exn
  in
  print_and_check_stable_type (module Sockaddr.Addr.Stable.V1) examples;
  [%expect
    {|
    (bin_shape_digest 2b528f4b22f08e28876ffe0239315ac2)
    ((sexp   0.0.0.0)
     (bin_io "\000"))
    ((sexp   127.0.0.1)
     (bin_io "\253\001\000\000\127"))
    ((sexp   224.0.0.1)
     (bin_io "\252\001\000\000\224\000\000\000\000"))
    ((sexp   246.80.135.79)
     (bin_io "\252O\135P\246\000\000\000\000"))
    ((sexp   255.255.255.255)
     (bin_io "\252\255\255\255\255\000\000\000\000"))
    |}]
;;

let%expect_test "Sockaddr.Stable.V1" =
  let examples =
    [ 0x0000_0000_0000
    ; 0x7f00_0001_1000
    ; 0xe000_0001_c350
    ; 0xf650_874f_d431
    ; 0xffff_ffff_ffff
    ]
    |> List.map ~f:Sockaddr.of_int_exn
  in
  print_and_check_stable_type (module Sockaddr.Stable.V1) examples;
  [%expect
    {|
    (bin_shape_digest 2b528f4b22f08e28876ffe0239315ac2)
    ((sexp (0.0.0.0 0)) (bin_io "\000"))
    ((sexp (127.0.0.1 4096)) (bin_io "\252\000\016\001\000\000\127\000\000"))
    ((sexp (224.0.0.1 50000)) (bin_io "\252P\195\001\000\000\224\000\000"))
    ((sexp (246.80.135.79 54321)) (bin_io "\2521\212O\135P\246\000\000"))
    ((sexp (255.255.255.255 65535))
     (bin_io "\252\255\255\255\255\255\255\000\000"))
    |}]
;;

let%expect_test "Sockaddr.Stable.V2" =
  let examples =
    [ 0x0000_0000_0000
    ; 0x7f00_0001_1000
    ; 0xe000_0001_c350
    ; 0xf650_874f_d431
    ; 0xffff_ffff_ffff
    ]
    |> List.map ~f:Sockaddr.of_int_exn
  in
  print_and_check_stable_type (module Sockaddr.Stable.V2) examples;
  [%expect
    {|
    (bin_shape_digest 2b528f4b22f08e28876ffe0239315ac2)
    ((sexp   0.0.0.0:0)
     (bin_io "\000"))
    ((sexp   127.0.0.1:4096)
     (bin_io "\252\000\016\001\000\000\127\000\000"))
    ((sexp   224.0.0.1:50000)
     (bin_io "\252P\195\001\000\000\224\000\000"))
    ((sexp   246.80.135.79:54321)
     (bin_io "\2521\212O\135P\246\000\000"))
    ((sexp   255.255.255.255:65535)
     (bin_io "\252\255\255\255\255\255\255\000\000"))
    |}]
;;

let%expect_test "Sockaddr.Option.Stable.V1" =
  let examples =
    let open Sockaddr.Option in
    let of_int i = some (Sockaddr.of_int_exn i) in
    [ none
    ; of_int 0x0000_0000_0000
    ; of_int 0x7f00_0001_1000
    ; of_int 0xe000_0001_c350
    ; of_int 0xf650_874f_d431
    ; of_int 0xffff_ffff_ffff
    ]
  in
  print_and_check_stable_type (module Sockaddr.Option.Stable.V1) examples;
  [%expect
    {|
    (bin_shape_digest 2b528f4b22f08e28876ffe0239315ac2)
    ((sexp ()) (bin_io "\252\000\000\000\000\000\000\000\192"))
    ((sexp (0.0.0.0:0)) (bin_io "\000"))
    ((sexp (127.0.0.1:4096)) (bin_io "\252\000\016\001\000\000\127\000\000"))
    ((sexp (224.0.0.1:50000)) (bin_io "\252P\195\001\000\000\224\000\000"))
    ((sexp (246.80.135.79:54321)) (bin_io "\2521\212O\135P\246\000\000"))
    ((sexp (255.255.255.255:65535))
     (bin_io "\252\255\255\255\255\255\255\000\000"))
    |}]
;;

let%expect_test "Sockaddr.Mcast.Stable.V1" =
  let examples =
    [ 0xe000_0000; 0xe000_0234; 0xe000_0001; 0xe0f0_f0f0; 0xefff_ffff ]
    |> List.map ~f:Sockaddr.Addr.Mcast.of_int_exn
  in
  print_and_check_stable_type (module Sockaddr.Addr.Mcast.Stable.V1) examples;
  [%expect
    {|
    (bin_shape_digest 2b528f4b22f08e28876ffe0239315ac2)
    ((sexp   224.0.0.0)
     (bin_io "\252\000\000\000\224\000\000\000\000"))
    ((sexp   224.0.2.52)
     (bin_io "\2524\002\000\224\000\000\000\000"))
    ((sexp   224.0.0.1)
     (bin_io "\252\001\000\000\224\000\000\000\000"))
    ((sexp   224.240.240.240)
     (bin_io "\252\240\240\240\224\000\000\000\000"))
    ((sexp   239.255.255.255)
     (bin_io "\252\255\255\255\239\000\000\000\000"))
    |}]
;;

let%expect_test "Sockaddr.Mcast.Option.Stable.V1" =
  let examples =
    let open Sockaddr.Addr.Mcast in
    let of_int i = Option.some (of_int_exn i) in
    [ Option.none
    ; of_int 0xe000_0000
    ; of_int 0xe000_0234
    ; of_int 0xe000_0001
    ; of_int 0xe0f0_f0f0
    ; of_int 0xefff_ffff
    ]
  in
  print_and_check_stable_type (module Sockaddr.Addr.Mcast.Option.Stable.V1) examples;
  [%expect
    {|
    (bin_shape_digest 2b528f4b22f08e28876ffe0239315ac2)
    ((sexp ()) (bin_io "\252\000\000\000\000\000\000\000\192"))
    ((sexp (224.0.0.0)) (bin_io "\252\000\000\000\224\000\000\000\000"))
    ((sexp (224.0.2.52)) (bin_io "\2524\002\000\224\000\000\000\000"))
    ((sexp (224.0.0.1)) (bin_io "\252\001\000\000\224\000\000\000\000"))
    ((sexp (224.240.240.240)) (bin_io "\252\240\240\240\224\000\000\000\000"))
    ((sexp (239.255.255.255)) (bin_io "\252\255\255\255\239\000\000\000\000"))
    |}]
;;

let%expect_test "Sockaddr.Mcast.Stable vs Sockaddr.Stable" =
  let examples =
    [ 0xe000_0000_0000
    ; 0xe000_0001_c350
    ; 0xe000_0234_1000
    ; 0xe0f0_f0f0_d431
    ; 0xefff_ffff_ffff
    ]
  in
  List.iter examples ~f:(fun i ->
    let sock = Sockaddr.of_int_exn i in
    let mcast_sock = Sockaddr.Mcast.of_int_exn i in
    require_equal
      (module Sexp)
      ([%sexp_of: Sockaddr.Addr.Stable.V1.t] (Sockaddr.addr sock))
      ([%sexp_of: Sockaddr.Addr.Mcast.Stable.V1.t] (Sockaddr.Mcast.addr mcast_sock));
    require_equal
      (module Int)
      (Sockaddr.Addr.Stable.V1.to_int_exn (Sockaddr.addr sock))
      (Sockaddr.Mcast.Addr.Stable.V1.to_int_exn (Sockaddr.Mcast.addr mcast_sock));
    require_equal
      (module Sexp)
      ([%sexp_of: Sockaddr.Stable.V2.t] sock)
      ([%sexp_of: Sockaddr.Mcast.Stable.V1.t] mcast_sock);
    require_equal
      (module Int)
      (Sockaddr.Stable.V2.to_int_exn sock)
      (Sockaddr.Mcast.Stable.V1.to_int_exn mcast_sock);
    require_equal
      (module String)
      (Sockaddr.Stable.V2.to_string sock)
      (Sockaddr.Mcast.Stable.V1.to_string mcast_sock);
    (* Old reader, new writer *)
    require_equal
      (module Sockaddr)
      sock
      (mcast_sock
       |> [%sexp_of: Sockaddr.Mcast.Stable.V1.t]
       |> [%of_sexp: Sockaddr.Stable.V2.t]));
  [%expect {| |}]
;;
