module Stable = struct
  module V1 = struct
    open! Core.Core_stable

    type t = Bigstring.V1.t
    [@@deriving
      bin_io ~localize, stable_witness, compare ~localize, equal ~localize, sexp_grammar]

    include (
    struct
      type t = Bigstring.V1.t_frozen [@@deriving hash]
    end :
      module type of struct
        type nonrec t [@@deriving hash]
      end
      with type t := t)

    (*=Imperative implementations were deliberately chosen for speed.

       The correctness of these implementations are verified in
       ../test/(to|of)_string_reference_test.ml with quickcheck. *)
    let to_string =
      let open Core in
      let hex_chars = "0123456789abcdef" in
      let to_hex_char i = hex_chars.[i] in
      fun t ->
        let buf = Buffer.create 36 in
        let add_dash positions =
          if List.mem positions (Buffer.length buf) ~equal:Int.equal
          then Buffer.add_char buf '-'
        in
        for i = 0 to Bigstring.length t - 1 do
          add_dash [ 8; 13; 18; 23 ];
          let local_ byte = Bigstring.get t i |> Char.to_int in
          let high_nibble = (byte lsr 4) land 0x0F in
          let low_nibble = byte land 0x0F in
          Buffer.add_char buf (to_hex_char high_nibble);
          Buffer.add_char buf (to_hex_char low_nibble)
        done;
        Buffer.contents buf
    ;;

    let of_string uuid =
      let open Core in
      let length = String.length uuid in
      let contains_dashes = String.exists ~f:([%equal: char] '-') uuid in
      let looks_like_uuid_without_dashes = (not contains_dashes) && length = 32 in
      if not (looks_like_uuid_without_dashes || length = 36)
      then
        raise_s
          [%message "This string doesn't look like a valid hex uuid" (uuid : string)];
      let hex_char_to_int c =
        if Char.is_digit c
        then Char.to_int c - Char.to_int '0'
        else Char.to_int (Char.lowercase c) - Char.to_int 'a' + 10
      in
      let bstr = Bigstring.create 16 in
      let i = ref 0 in
      let j = ref 0 in
      while !i < length do
        if Char.(uuid.[!i] <> '-')
        then (
          let high_nibble = hex_char_to_int uuid.[!i] in
          i := !i + 1;
          let low_nibble = hex_char_to_int uuid.[!i] in
          Bigstring.set_uint8_exn bstr ~pos:!j ((high_nibble lsl 4) lor low_nibble);
          j := !j + 1);
        i := !i + 1
      done;
      bstr
    ;;

    include functor Sexpable.Of_stringable.V1 [@modality portable]
    include functor Comparator.V1.Make [@modality portable]
  end

  module With_base32_encoding = struct
    module V1 = struct
      open! Core.Core_stable

      type nonrec t = V1.t
      [@@deriving
        bin_io ~localize, stable_witness, compare ~localize, equal ~localize, sexp_grammar]

      type nonrec comparator_witness = V1.comparator_witness

      include (
      struct
        type t = Bigstring.V1.t_frozen [@@deriving hash]
      end :
        module type of struct
          type nonrec t [@@deriving hash]
        end
        with type t := t)

      let to_string t =
        let open Core in
        (* This is Crockford's base32 with the numbers at the start to preserve lexical
           ordering *)
        let alphabet = "0123456789ABCDEFGHJKMNPQRSTVWXYZ" in
        let length = Bigstring.length t in
        let bit_count = length * 8 in
        let encoded_length = (bit_count + 4) / 5 in
        let encoded = Bytes.create encoded_length in
        let bit_index = ref 0 in
        for i = 0 to encoded_length - 1 do
          let value = ref 0 in
          for _ = 0 to 4 do
            if !bit_index < bit_count
            then (
              let byte_pos = !bit_index / 8 in
              let bit_pos = !bit_index % 8 in
              let bit = (Bigstring.get_uint8 t ~pos:byte_pos lsr (7 - bit_pos)) land 1 in
              value := (!value lsl 1) lor bit;
              incr bit_index)
          done;
          Bytes.set encoded i alphabet.[!value]
        done;
        Bytes.to_string encoded
      ;;

      let of_string =
        let open Core in
        let decode_char = function
          | '0' -> 0
          | '1' -> 1
          | '2' -> 2
          | '3' -> 3
          | '4' -> 4
          | '5' -> 5
          | '6' -> 6
          | '7' -> 7
          | '8' -> 8
          | '9' -> 9
          | 'A' | 'a' -> 10
          | 'B' | 'b' -> 11
          | 'C' | 'c' -> 12
          | 'D' | 'd' -> 13
          | 'E' | 'e' -> 14
          | 'F' | 'f' -> 15
          | 'G' | 'g' -> 16
          | 'H' | 'h' -> 17
          | 'J' | 'j' -> 18
          | 'K' | 'k' -> 19
          | 'M' | 'm' -> 20
          | 'N' | 'n' -> 21
          | 'P' | 'p' -> 22
          | 'Q' | 'q' -> 23
          | 'R' | 'r' -> 24
          | 'S' | 's' -> 25
          | 'T' | 't' -> 26
          | 'V' | 'v' -> 27
          | 'W' | 'w' -> 28
          | 'X' | 'x' -> 29
          | 'Y' | 'y' -> 30
          | 'Z' | 'z' -> 31
          | _ -> raise_s [%message "Invalid character"]
        in
        fun encoded ->
          let l = String.length encoded in
          if l <> 26
          then
            raise_s
              [%message
                "This string doesn't look like a valid base32 encoded UUID"
                  ~uuid:(encoded : string)];
          let bits_written = ref 0 in
          let bigstring = Bigstring.init ~f:(const '\x00') 16 in
          for i = 0 to l - 1 do
            let char = encoded.[i] in
            let index = decode_char char in
            let how_many = if i = l - 1 then 5 - (l % 8) else 5 in
            for j = how_many - 1 downto 0 do
              let bit = (index lsr j) land 1 in
              let byte_pos = !bits_written / 8 in
              let bit_pos = !bits_written mod 8 in
              let current_byte = Bigstring.get_uint8 bigstring ~pos:byte_pos in
              let new_byte = current_byte lor (bit lsl (7 - bit_pos)) in
              Bigstring.set_uint8_exn bigstring ~pos:byte_pos new_byte;
              incr bits_written
            done
          done;
          bigstring
      ;;

      include functor Sexpable.Of_stringable.V1 [@modality portable]

      (* The weird code below is needed to make the [comparator_witness] of this module
         equal to the comparator witness of the outer module.

         This is safe as the comparison function of this function behaves the same as the
         comparison function of the outer module (e.g. they're comparing the same bytes
         and ordering is preserved in the base32 encoding and the hex encoding). *)

      include (
        (val (Obj.magic
                ((Comparator.V1.make [@mode portable])
                   ~compare:[%compare: t]
                   ~sexp_of_t:[%sexp_of: t])
              : ((module Core.Comparator.S_fc
                    with type comparable_t = t
                     and type comparator_witness = comparator_witness)
                [@modality portable]))) :
          Comparator.V1.S
          [@modality portable]
          with type t := t
           and type comparator_witness := comparator_witness)
    end
  end
end

open! Core
open! Async_kernel

(*=See https://datatracker.ietf.org/doc/rfc9562/ for more details on UUIDv7.

   This implementation implements the extension where [rand_a] is filled with bytes from
   the nanosecond portion of the timestamp.

   UUIDv7 layout:

   {v
   0                   1                   2                   3
   0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1
   +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
   |                           unix_ts_ms                          |
   +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
   |          unix_ts_ms           |  ver  |       rand_a          |
   +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
   |var|                        rand_b                             |
   +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
   |                            rand_b                             |
   +-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
   v}
*)

type t = Bigstring.t [@@deriving compare ~localize, equal ~localize]
type comparator_witness = Stable.V1.comparator_witness

let (T : (t, Stable.V1.t) Type_equal.t) = T

let write_top_48_bits_to_bigstring bigstring int63 =
  Bigstring.set_int64_t_be
    bigstring
    ~pos:0
    (Int64.( lsl ) (Int64.( land ) (Int63.to_int64 int63) 0xFF_FF_FF_FF_FF_FFL) 16)
;;

let create' ~random_state ~now =
  let bigstring = Bigstring.create 16 in
  Bigstring.memset bigstring ~pos:0 ~len:16 '\x00';
  let ms, ns_component =
    let ns = Time_ns.to_int63_ns_since_epoch now in
    let ms = Int63.( / ) ns (Int63.of_int 1_000_000) in
    let ns_only =
      match [%equal: Int63.t] Int63.zero ms with
      | true -> ns
      | false -> Int63.( % ) ns ms
    in
    ms, ns_only
  in
  let ns_as_fraction = Float.of_int63 ns_component /. 1_000_000. in
  let rand_a = ns_as_fraction *. 4096. |> Float.to_int in
  write_top_48_bits_to_bigstring bigstring ms;
  for i = 0 to 9 do
    Bigstring.set bigstring (6 + i) (Random.State.char random_state)
  done;
  let () =
    let low_rand_a = rand_a lsr 8 in
    let high_rand_a = rand_a land 0x0FF in
    Bigstring.set_uint8_exn bigstring ~pos:6 ((7 lsl 4) lor low_rand_a);
    Bigstring.set_uint8_exn bigstring ~pos:7 high_rand_a
  in
  let () =
    (* Write the var bits *)
    let byte = Bigstring.get_uint8 bigstring ~pos:8 in
    let modified_byte = (1 lsl 7) lor (byte land 0x3F) in
    Bigstring.set_uint8_exn bigstring ~pos:8 modified_byte
  in
  bigstring
;;

let create
  ?(time_source = Time_source.wall_clock ())
  ?(random_state = Random.State.default)
  ()
  =
  create' ~now:(Time_source.now time_source) ~random_state
;;

let bigstring_to_hex_uuid_without_dashes =
  let hex_chars = "0123456789abcdef" in
  let to_hex_char i = hex_chars.[i] in
  fun t ->
    let buf = Buffer.create 36 in
    for i = 0 to Bigstring.length t - 1 do
      let local_ byte = Bigstring.get t i |> Char.to_int in
      let high_nibble = (byte lsr 4) land 0x0F in
      let low_nibble = byte land 0x0F in
      Buffer.add_char buf (to_hex_char high_nibble);
      Buffer.add_char buf (to_hex_char low_nibble)
    done;
    Buffer.contents buf
;;

let to_string = Stable.V1.to_string
let of_string = Stable.V1.of_string

include functor Sexpable.Of_stringable [@modality portable]
include Comparable.Make_using_comparator [@modality portable] (Stable.V1)
include Hashable.Make [@modality portable] (Stable.V1)

let to_uuid t = t |> to_string |> Uuid.of_string
let to_string_without_dashes = bigstring_to_hex_uuid_without_dashes
let of_string_without_dashes = Stable.V1.of_string
let to_string_base58_encoded t = t |> Bigstring.to_string |> Base58.raw_encode

let of_string_base58_encoded string =
  Base58.raw_decode string
  |> Option.value_exn ~message:"Failed to parse Base58 encoded string!"
  |> Bigstring.of_string
;;

let to_string_base32_encoded = Stable.With_base32_encoding.V1.to_string
let of_string_base32_encoded = Stable.With_base32_encoding.V1.of_string

let quickcheck_generator =
  let%map.Base_quickcheck.Generator.Portable now =
    (Quickcheck.Generator.filter [@mode portable])
      [%quickcheck.generator: Time_ns.t]
      ~f:(fun time_ns ->
        (* UUIDv7s can't represent times before the epoch. *)
        Time_ns.( >= ) time_ns Time_ns.epoch)
  in
  create' ~now ~random_state:(Random.State.get_default ())
;;

let quickcheck_observer =
  (Quickcheck.Observer.of_hash [@mode portable])
    (module struct
      type nonrec t = Bigstring.t_frozen [@@deriving hash]
    end)
;;

let quickcheck_shrinker = Quickcheck.Shrinker.empty ()

module With_base32_encoding = struct
  type nonrec t = t [@@deriving compare ~localize, equal ~localize, quickcheck]

  let to_string = Stable.With_base32_encoding.V1.to_string
  let of_string = Stable.With_base32_encoding.V1.of_string

  include functor Sexpable.Of_stringable [@modality portable]
  include Comparable.Make_plain_using_comparator [@modality portable] (Stable.V1)
end

module Private = struct
  let print_as_binary bytes =
    Bigstring.to_bytes bytes
    |> Bytes.to_array
    |> Array.iter ~f:(fun char ->
      for i = 0 to 7 do
        let mask = 0b01 lsl (7 - i) in
        let char = Char.to_int char land mask in
        Out_channel.output_char stdout (if Int.( <> ) char 0 then '1' else '0')
      done;
      Out_channel.output_char stdout ' ')
  ;;

  let as_bigstring = Fn.id
end
