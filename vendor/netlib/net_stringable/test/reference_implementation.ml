let ipv4_mask = Core.Int63.of_int64_trunc 0xffff_ffffL

module Of_string = struct
  open! Core.Core_stable

  let decimal_of_string str =
    let module String = Core.String in
    for i = 0 to String.length str - 1 do
      match str.[i] with
      | '0' .. '9' -> ()
      | _ -> assert false
    done;
    int_of_string str
  ;;

  let octet_of_string str =
    let module String = Core.String in
    (* octal notation is not supported so all strings starting with '0' besides "0" are
       rejected *)
    assert (str.[0] != '0' || String.equal str "0");
    let n = decimal_of_string str in
    assert (0 <= n && n <= 255);
    Core.Int63.of_int n
  ;;

  let ip_of_string str =
    try
      match Core.String.split str ~on:'.' with
      | [ a_str; b_str; c_str; d_str ] ->
        let a = octet_of_string a_str in
        let b = octet_of_string b_str in
        let c = octet_of_string c_str in
        let d = octet_of_string d_str in
        Core.Int63.O.((a lsl 24) lor (b lsl 16) lor (c lsl 8) lor d)
      | _ -> assert false
    with
    | _ -> failwith (Printf.sprintf "Sockaddr.Addr.of_string: invalid argument %S" str)
  ;;

  let lowest_in_range ipv4 ~bits =
    let shift = 32 - bits in
    Core.Int63.O.((ipv4 lsr shift) lsl shift)
  ;;

  let create_cidr ipv4 ~bits =
    assert (bits >= 0);
    assert (bits <= 32);
    assert (Core.Int63.O.(ipv4 land ipv4_mask = ipv4));
    Core.Int63.O.((Core.Int63.of_int bits lsl 32) lxor lowest_in_range ipv4 ~bits)
  ;;

  let cidr_of_string t =
    let prefix, suffix = Core.String.rsplit2_exn t ~on:'/' in
    create_cidr (ip_of_string prefix) ~bits:(Scanf.sscanf suffix "%d%!" Core.Fn.id)
  ;;
end

module To_string = struct
  let ip_to_string t =
    let open Core.Int63.O in
    let a = (t lsr 24) land Core.Int63.of_int 0xff |> Core.Int63.to_int_exn in
    let b = (t lsr 16) land Core.Int63.of_int 0xff |> Core.Int63.to_int_exn in
    let c = (t lsr 8) land Core.Int63.of_int 0xff |> Core.Int63.to_int_exn in
    let d = t land Core.Int63.of_int 0xff |> Core.Int63.to_int_exn in
    Printf.sprintf "%d.%d.%d.%d" a b c d
  ;;

  let base_address t = Core.Int63.O.(t land ipv4_mask)
  let bits t = Core.Int63.O.(t lsr 32) |> Core.Int63.to_int_exn

  let cidr_to_string t =
    ip_to_string (base_address t) ^ "/" ^ Printf.sprintf "%d" (bits t)
  ;;
end
