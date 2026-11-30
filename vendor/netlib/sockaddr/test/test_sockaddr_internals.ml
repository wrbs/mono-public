open! Core
module Unix = Core_unix

let debug = false

let%test_unit _ =
  let ips = [ "128.2.220.240"; "127.0.0.1"; "0.0.0.1"; "239.0.0.1"; "255.255.255.255" ] in
  List.iter ips ~f:(fun ip ->
    if debug then Core.printf "ip=%s\n%!" ip;
    let t = Sockaddr.Addr.of_string ip in
    let s = Sockaddr.Addr.sexp_of_t t in
    if debug then Core.printf "\tsexp %s\n%!" (Sexp.to_string_hum s);
    let t_round_trip = Sockaddr.Addr.t_of_sexp s in
    [%test_result: Sockaddr.Addr.t] ~expect:t t_round_trip)
;;

module%test [@name "compare"] _ = struct
  let sorted =
    let open Sockaddr.Addr in
    [| of_string "0.0.0.0"
     ; of_string "0.0.0.1"
     ; of_string "0.0.0.5"
     ; of_string "0.0.1.0"
     ; of_string "0.0.1.5"
     ; of_string "10.0.1.0"
     ; of_string "10.5.21.0"
     ; of_string "10.5.21.6"
     ; of_string "224.5.21.6"
     ; of_string "224.8.0.0"
     ; of_string "224.8.255.0"
     ; of_string "224.9.0.255"
    |]
  ;;

  let%test _ = Array.is_sorted_strictly sorted ~compare:Sockaddr.Addr.compare

  let%test_unit "test compare on every pair of sockaddrs" =
    let test arg1 arg2 is_ok =
      let result = Sockaddr.Addr.compare arg1 arg2 in
      if not (is_ok result)
      then
        raise_s
          [%message
            "compare gave unexpected result"
              (arg1 : Sockaddr.Addr.t)
              (arg2 : Sockaddr.Addr.t)
              (result : int)]
    in
    let n = Array.length sorted in
    for i = 0 to n - 1 do
      test sorted.(i) sorted.(i) (fun c -> c = 0);
      for j = i + 1 to n - 1 do
        test sorted.(i) sorted.(j) (fun c -> c < 0);
        test sorted.(j) sorted.(i) (fun c -> c > 0)
      done
    done
  ;;
end

let%test_unit _ =
  let open Sockaddr in
  let saddrs =
    [ "128.2.220.240", 20
    ; "127.0.0.1", 14000
    ; "0.0.0.0", 0
    ; "239.0.0.1", 14001
    ; "255.255.255.255", 65535
    ; "1.1.1.1", 1
    ]
  in
  List.iter saddrs ~f:(fun (host, port) ->
    if debug then Core.printf "ip=%s\n%!" host;
    let t = Sockaddr.create ~addr:(Sockaddr.Addr.of_string host) ~port in
    (* extract the host and port. *)
    let host1 = Sockaddr.Addr.to_string (addr t) in
    let port1 = Sockaddr.port t in
    [%test_result: string * int] ~expect:(host, port) (host1, port1);
    (* test sexp roundtrips. *)
    let s = sexp_of_t t in
    if debug then Core.printf "\tsexp %s\n%!" (Sexp.to_string_hum s);
    let t_from_sexp = t_of_sexp s in
    [%test_result: t] ~expect:t t_from_sexp;
    (* test host and port roundtrip. *)
    let hp = to_host_and_port t in
    let t_from_hp = of_host_and_port_by_ip_only_exn hp in
    [%test_result: t] ~expect:t t_from_hp;
    (* test string roundtrip *)
    let str = to_string t in
    let t_from_string = of_string str in
    [%test_result: t] ~expect:t t_from_string;
    [%test_result: string] ~expect:(sprintf "%s:%d" host port) str;
    (* test int roundtrip *)
    let str = to_int_exn t in
    let t_from_int = of_int_exn str in
    [%test_result: t] ~expect:t t_from_int)
;;

module Inet_addr = Unix.Inet_addr

module%test _ = struct
  open Quickcheck

  let gen_addr = Int.gen_incl 0 0xffff_ffff |> Generator.map ~f:Sockaddr.Addr.of_int_exn

  let%test_unit _ =
    let open Sockaddr.Addr in
    test gen_addr ~sexp_of:[%sexp_of: t] ~f:(fun addr ->
      [%test_result: t] (t_of_sexp (sexp_of_t addr)) ~expect:addr;
      [%test_result: t] (of_string (to_string addr)) ~expect:addr;
      [%test_result: t] (of_int_exn (to_int_exn addr)) ~expect:addr)
  ;;

  let%test_unit _ =
    let open Sockaddr.Addr.Option in
    let gen_addr_option =
      Generator.union [ Generator.singleton none; Generator.map ~f:some gen_addr ]
    in
    test gen_addr_option ~sexp_of:[%sexp_of: t] ~f:(fun addr ->
      [%test_result: t] (t_of_sexp (sexp_of_t addr)) ~expect:addr;
      [%test_result: t] (of_string (to_string addr)) ~expect:addr;
      [%test_result: t] (of_int_exn (to_int_exn addr)) ~expect:addr)
  ;;

  let gen_byte = Int.gen_incl 0 255

  let gen_addr_str =
    let open Generator in
    gen_byte
    >>= fun a ->
    gen_byte
    >>= fun b ->
    gen_byte >>= fun c -> gen_byte >>= fun d -> singleton (sprintf "%d.%d.%d.%d" a b c d)
  ;;

  let%test_unit _ =
    test gen_addr_str ~sexp_of:[%sexp_of: string] ~f:(fun str ->
      let addr = Sockaddr.Addr.of_string str in
      let inet_addr = Inet_addr.of_string str in
      [%test_result: string]
        (Sockaddr.Addr.to_string addr)
        ~expect:(Inet_addr.to_string inet_addr);
      [%test_result: Sexp.t]
        (Sockaddr.Addr.sexp_of_t addr)
        ~expect:(Inet_addr.sexp_of_t inet_addr);
      (* Use [Caml.Int32.of_int] instead of [Int32.of_int_exn] to get sign extension
         rather than exception on values greater than [Int32.max_value]. *)
      [%test_result: Inet_addr.t]
        (Inet_addr.inet4_addr_of_int32
           (Stdlib.Int32.of_int (Sockaddr.Addr.to_int_exn addr)))
        ~expect:inet_addr)
  ;;

  let gen_t = Int.gen_incl 0 0xffff_ffff_ffff |> Generator.map ~f:Sockaddr.of_int_exn

  let%test_unit _ =
    let open Sockaddr in
    test gen_t ~sexp_of:[%sexp_of: t] ~f:(fun t ->
      [%test_result: t] (t_of_sexp (sexp_of_t t)) ~expect:t;
      [%test_result: t] (of_string (to_string t)) ~expect:t;
      [%test_result: t] (of_int_exn (to_int_exn t)) ~expect:t;
      [%test_result: t] (of_host_and_port_by_ip_only_exn (to_host_and_port t)) ~expect:t)
  ;;

  let%test_unit _ =
    let open Sockaddr.Option in
    let gen_t_option =
      Generator.union [ Generator.singleton none; Generator.map ~f:some gen_t ]
    in
    test gen_t_option ~sexp_of:[%sexp_of: t] ~f:(fun addr ->
      [%test_result: t] (t_of_sexp (sexp_of_t addr)) ~expect:addr;
      [%test_result: t] (of_string (to_string addr)) ~expect:addr;
      [%test_result: t] (of_int_exn (to_int_exn addr)) ~expect:addr)
  ;;

  let gen_port = Int.gen_incl 0 0xffff

  let gen_t_sexp =
    let open Generator in
    gen_addr_str
    >>= fun addr_str ->
    gen_port
    >>= fun port ->
    of_list
      [ Sexp.Atom (sprintf "%s:%d" addr_str port)
      ; Sexp.List [ Atom addr_str; Atom (Int.to_string port) ]
      ]
  ;;

  let%test_unit _ =
    let open Sockaddr in
    test gen_t_sexp ~sexp_of:[%sexp_of: Sexp.t] ~f:(fun sexp ->
      let t = [%of_sexp: t] sexp in
      let hp = [%of_sexp: Host_and_port.t] sexp in
      [%test_result: Addr.t] (addr t) ~expect:(Host_and_port.host hp |> Addr.of_string);
      [%test_result: int] (port t) ~expect:(Host_and_port.port hp);
      [%test_result: string] (to_string t) ~expect:(Host_and_port.to_string hp);
      [%test_result: Sexp.t] (sexp_of_t t) ~expect:(Atom (Host_and_port.to_string hp)))
  ;;
end
