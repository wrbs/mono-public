@@ portable

open! Base

(** {v
 This provides fast serializers/deserializers for IPv4s and CIDRs. The data
    is stored in Int63.t, with minimal allocation. IPs of the form
    <oct1>.<oct2>.<oct3>.<oct4> are stored in the following format:

    <--- most significant    ...     least significant --->
    [     31 bits     | 8 bits | 8 bits | 8 bits | 8 bits ]
    [ zeroes (unused) | <oct1> | <oct2> | <oct3> | <oct4> ]

    CIDRs of the form <lowest IPv4 address in range>/<number of bits in cidr>
    are stored in the following form:

    <--- most significant               ...              least significant --->
    [     25 bits     |         6 bits         |           32 bits            ]
    [ zeroes (unused) | number of bits in CIDR | lowest IPv4 address in range ]

    Where IPs are stored in the IP format specified above.
    v} *)

module To_string : sig
  (** The [to_string] serializers will provide the correct output as long as the input is
      correct. They will not raise on bad input. They only allocates the resulting string
      on 64 bit systems. *)

  val%template ip_to_string : Int63.t @ m -> string @ m
  [@@alloc a @ m = (heap_global, stack_local)]

  val cidr_to_string : Int63.t -> string
end

module Of_string : sig
  (** The [of_string] deserializers will not allocate on 64 bit systems. *)

  val ip_of_string : string @ local -> Int63.t
  val cidr_of_string : string @ local -> Int63.t

  (** Like [cidr_of_string], but doesn't zero the lower bits *)
  val cidr_address_of_string : string -> Int63.t

  (** The regular variants of of_string allocate on exception, which can be bad for
      performance when code is expected to raise. You can specify a custom low-allocation
      code on invalid (although it does have to raise or somehow stop the execute of the
      function). *)
  val ip_of_string_custom_invalid
    :  string @ local
    -> invalid:(string @ local -> Nothing.t) @ local
    -> Int63.t

  val cidr_of_string_custom_invalid
    :  string @ local
    -> invalid:(string @ local -> Nothing.t) @ local
    -> Int63.t

  val cidr_address_of_string_custom_invalid
    :  string @ local
    -> invalid:(string @ local -> Nothing.t) @ local
    -> Int63.t
end
