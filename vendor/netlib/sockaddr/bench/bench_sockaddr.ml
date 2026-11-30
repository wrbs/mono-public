open! Core

let%bench_fun "Sockaddr.to_string" =
  let addr = Sockaddr.of_string "255.255.255.255:65535" in
  fun () -> Sockaddr.to_string addr
;;

let%bench_fun "Sockaddr.unsafe_as_string_to_iobuf_poke" =
  let addr = Sockaddr.of_string "255.255.255.255:65535" in
  let buf = Iobuf.create ~len:Sockaddr.max_length_as_string in
  fun () ->
    let written = Sockaddr.unsafe_as_string_to_iobuf_poke addr buf ~pos:0 in
    Iobuf.resize buf ~len:written;
    buf
;;

module Int_based_reference_benchmarks = struct
  (* This is copied from the old implementation before the code used int63, to make sure
     that int63 didn't cause any performance hit. *)
  module Addr = struct
    let ipv4_mask = 0xffff_ffff
    let is_valid_repr addr = addr land lnot ipv4_mask = 0

    let of_int_exn addr =
      if not (is_valid_repr addr) then failwith "Address should only use 32bits.";
      addr
    ;;
  end

  let of_int_exn x =
    (* host host port *)
    assert (x land 0x7fff_0000_0000_0000 = 0);
    x
  ;;
end

let%bench ("Int_based_reference_benchmarks.Addr.of_int_exn"
  [@indexed value = [ 0; 255; 0xFFFF_FFFF ]])
  =
  Int_based_reference_benchmarks.Addr.of_int_exn value
;;

let%bench ("Sockaddr.Addr.of_int_exn" [@indexed value = [ 0; 255; 0xFFFF_FFFF ]]) =
  Sockaddr.Addr.of_int_exn value
;;

let%bench ("Int_based_reference_benchmarks.of_int_exn"
  [@indexed value = [ 0; 0xFFFF_FFFF; 0xFFFF_FFFF_FFFF ]])
  =
  Int_based_reference_benchmarks.of_int_exn value
;;

let%bench ("Sockaddr.of_int_exn" [@indexed value = [ 0; 0xFFFF_FFFF; 0xFFFF_FFFF_FFFF ]]) =
  Sockaddr.of_int_exn value
;;
