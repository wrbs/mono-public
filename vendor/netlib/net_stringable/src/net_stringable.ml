open! Base

(** A description of the representation is found in the mli. *)

module To_string = struct
  open! Int63.O

  let hundred = Int63.of_int 100
  let ten = Int63.of_int 10
  let bits_mask = Int63.of_int 0x3F lsl 32
  let oct1_mask = Int63.of_int 0xFF lsl 24
  let oct2_mask = Int63.of_int 0xFF lsl 16
  let oct3_mask = Int63.of_int 0xFF lsl 8
  let oct4_mask = Int63.of_int 0xFF

  let digit_to_char n =
    let int_n = Int63.to_int_exn n in
    Base.Int.(int_n + Char.to_int '0') |> Char.unsafe_of_int
  ;;

  (** Sets a dot at the specified position and returns the next position. *)
  let set_dot str i =
    Bytes.unsafe_set str i '.';
    Base.Int.(i + 1)
  ;;

  (** Sets a forward slash at the specified position and returns the next position. *)
  let set_slash str i =
    Bytes.unsafe_set str i '/';
    Base.Int.(i + 1)
  ;;

  (** Sets a a digit at the specified position and returns the next position. Guaranteed
      to put the correct character if the provided input is between 0 and 9. *)
  let set_digit str n i =
    Bytes.unsafe_set str i (digit_to_char n);
    Base.Int.(i + 1)
  ;;

  (** Returns how many characters it would take to represent the positive input in decimal
      notation, capped at 3. *)
  let length n = if n < ten then 1 else if n < hundred then 2 else 3

  (* Using [Int.to_string] allocates *)
  let set_int str n i =
    let i, n, set_10s =
      if n >= hundred
      then set_digit str (n / hundred) i, n % hundred, true
      else i, n, false
    in
    let i, n = if set_10s || n >= ten then set_digit str (n / ten) i, n % ten else i, n in
    set_digit str n i
  ;;

  let%template[@alloc a = (heap, stack)] ip_to_string t =
    (let oct1 = (t land oct1_mask) lsr 24 in
     let oct2 = (t land oct2_mask) lsr 16 in
     let oct3 = (t land oct3_mask) lsr 8 in
     let oct4 = t land oct4_mask in
     let length = Base.Int.(length oct1 + length oct2 + length oct3 + length oct4 + 3) in
     let bytes = (Bytes.create [@alloc a]) length in
     let (_ : int) =
       0
       |> set_int bytes oct1
       |> set_dot bytes
       |> set_int bytes oct2
       |> set_dot bytes
       |> set_int bytes oct3
       |> set_dot bytes
       |> set_int bytes oct4
     in
     Bytes.unsafe_to_string ~no_mutation_while_string_reachable:bytes)
    [@exclave_if_stack a]
  ;;

  let cidr_to_string t =
    let bits = (t land bits_mask) lsr 32 in
    let oct1 = (t land oct1_mask) lsr 24 in
    let oct2 = (t land oct2_mask) lsr 16 in
    let oct3 = (t land oct3_mask) lsr 8 in
    let oct4 = t land oct4_mask in
    let length =
      Base.Int.(length oct1 + length oct2 + length oct3 + length oct4 + length bits + 4)
    in
    let bytes = Bytes.create length in
    let (_ : int) =
      0
      |> set_int bytes oct1
      |> set_dot bytes
      |> set_int bytes oct2
      |> set_dot bytes
      |> set_int bytes oct3
      |> set_dot bytes
      |> set_int bytes oct4
      |> set_slash bytes
      |> set_int bytes bits
    in
    Bytes.unsafe_to_string ~no_mutation_while_string_reachable:bytes
  ;;
end

module Of_string = struct
  let[@cold] invalid_ip (local_ str) =
    raise_s [%message "Invalid IPv4" ~str:(String.globalize str : string)]
  ;;

  let[@cold] invalid_cidr (local_ str) =
    raise_s [%message "Invalid CIDR" ~str:(String.globalize str : string)]
  ;;

  (** Locates the index of the provided character from the start of the provided position.
      Fails if the character is located at the start or at index 4 or more, because it's
      used to find delimiters, and this would imply an empty octet, or an octet that is
      simply too large. *)
  let[@inline always] locate (local_ str) ~char ~len ~pos ~invalid =
    let pad = len - pos in
    if pad <= 0 || Char.equal (String.unsafe_get str pos) char
    then invalid str |> Nothing.unreachable_code
    else if pad > 1 && Char.equal (String.unsafe_get str (pos + 1)) char
    then 1
    else if pad > 2 && Char.equal (String.unsafe_get str (pos + 2)) char
    then 2
    else if pad > 3 && Char.equal (String.unsafe_get str (pos + 3)) char
    then 3
    else invalid str |> Nothing.unreachable_code
  ;;

  (** How long until the end of strings, used to determine the size of the bits segment of
      a cidr. Fails if the size is not between 1 and 2. *)
  let locate_bits (local_ str) ~len ~pos ~invalid =
    let pad = len - pos in
    if pad = 1 || pad = 2 then pad else invalid str |> Nothing.unreachable_code
  ;;

  (** How long until the end of strings, used to determine the size of the last octet
      segment of an ip. Fails if the size is not between 1 and 3. *)
  let locate_ending_octet (local_ str) ~len ~pos ~invalid =
    let pad = len - pos in
    if pad = 1 || pad = 2 || pad = 3 then pad else invalid str |> Nothing.unreachable_code
  ;;

  let locate_dot str ~len ~pos ~invalid = locate str ~char:'.' ~len ~pos ~invalid
  let locate_slash str ~len ~pos ~invalid = locate str ~char:'/' ~len ~pos ~invalid

  let get_digit (local_ str) ~pos ~invalid =
    match String.unsafe_get str pos with
    | '0' .. '9' as c -> Char.to_int c - Char.to_int '0'
    | _ -> invalid str |> Nothing.unreachable_code
  ;;

  let get_non_zero_digit (local_ str) ~pos ~invalid =
    let result = get_digit str ~pos ~invalid in
    if result = 0 then invalid str |> Nothing.unreachable_code else result
  ;;

  let read_1_digit (local_ str) ~pos = exclave_ get_digit str ~pos

  let read_2_digits (local_ str) ~pos ~invalid =
    (get_non_zero_digit str ~pos ~invalid * 10) + get_digit str ~invalid ~pos:(pos + 1)
  ;;

  let read_3_digits (local_ str) ~pos ~invalid =
    (get_non_zero_digit str ~pos ~invalid * 100)
    + (get_digit str ~invalid ~pos:(pos + 1) * 10)
    + get_digit str ~invalid ~pos:(pos + 2)
  ;;

  (* We don't use [of_int] because we don't want to parse hex values or leadings 0s, and
     sscanf allocates. *)
  let read_octet (local_ str) ~slen ~pos ~invalid =
    let result =
      if slen = 1
      then read_1_digit str ~invalid ~pos
      else if slen = 2
      then read_2_digits str ~pos ~invalid
      else (
        let result = read_3_digits str ~pos ~invalid in
        if result > 255 then invalid str |> Nothing.unreachable_code else result)
    in
    Int63.of_int result
  ;;

  (* We don't use [of_int] because we don't want to parse hex values or leadings 0s, and
     sscanf allocates. *)
  let read_bits (local_ str) ~slen ~pos ~invalid =
    if slen = 1
    then read_1_digit str ~pos ~invalid
    else (
      let result = read_2_digits str ~pos ~invalid in
      if result > 32 then invalid str |> Nothing.unreachable_code else result)
  ;;

  let ip_of_string_custom_invalid
    (local_ str)
    ~(local_ invalid : string @ local -> Nothing.t)
    =
    let len = String.length str in
    (* parse first octet *)
    let slen = locate_dot str ~len ~pos:0 ~invalid in
    let ip = Int63.O.(read_octet str ~invalid ~slen ~pos:0 lsl 24) in
    (* parse second octet *)
    let pos = slen + 1 in
    let slen = locate_dot str ~len ~pos ~invalid in
    let ip = Int63.O.(ip lor (read_octet str ~invalid ~slen ~pos lsl 16)) in
    (* parse third octet *)
    let pos = pos + slen + 1 in
    let slen = locate_dot str ~len ~pos ~invalid in
    let ip = Int63.O.(ip lor (read_octet str ~invalid ~slen ~pos lsl 8)) in
    (* parse last octet *)
    let pos = pos + slen + 1 in
    let slen = locate_ending_octet str ~len ~pos ~invalid in
    let ip = Int63.O.(ip lor read_octet str ~invalid ~slen ~pos) in
    ip
  [@@inline always]
  ;;

  let ip_of_string (local_ str) = ip_of_string_custom_invalid str ~invalid:invalid_ip

  let ip_and_bits_of_string (local_ str) ~(local_ invalid : string @ local -> Nothing.t) =
    let len = String.length str in
    (* parse first octet *)
    let slen = locate_dot str ~len ~pos:0 ~invalid in
    let ip = Int63.O.(read_octet str ~invalid ~slen ~pos:0 lsl 24) in
    (* parse second octet *)
    let pos = slen + 1 in
    let slen = locate_dot str ~len ~pos ~invalid in
    let ip = Int63.O.(ip lor (read_octet str ~invalid ~slen ~pos lsl 16)) in
    (* parse third octet *)
    let pos = pos + slen + 1 in
    let slen = locate_dot str ~len ~pos ~invalid in
    let ip = Int63.O.(ip lor (read_octet str ~invalid ~slen ~pos lsl 8)) in
    (* parse last octet *)
    let pos = pos + slen + 1 in
    let slen = locate_slash str ~len ~pos ~invalid in
    let ip = Int63.O.(ip lor read_octet str ~invalid ~slen ~pos) in
    (* parse bits *)
    let pos = pos + slen + 1 in
    let slen = locate_bits str ~len ~pos ~invalid in
    let bits = read_bits str ~slen ~pos ~invalid in
    ip, bits
  [@@inline always]
  ;;

  let cidr_of_string_custom_invalid
    (local_ str)
    ~(local_ invalid : string @ local -> Nothing.t)
    =
    let ip, bits = ip_and_bits_of_string str ~invalid in
    let shift = 32 - bits in
    Int63.(((ip lsr shift) lsl shift) lor (of_int bits lsl 32))
  [@@inline always]
  ;;

  let cidr_of_string str = cidr_of_string_custom_invalid str ~invalid:invalid_cidr

  let cidr_address_of_string_custom_invalid
    str
    ~(local_ invalid : string @ local -> Nothing.t)
    =
    let ip, bits = ip_and_bits_of_string str ~invalid in
    Int63.(ip lor (of_int bits lsl 32))
  [@@inline always]
  ;;

  let cidr_address_of_string str =
    cidr_address_of_string_custom_invalid str ~invalid:invalid_cidr
  ;;
end
