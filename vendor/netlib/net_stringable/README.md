# Net_stringable

A single-module, js_of_ocaml compatible, library implementing fast
`to_string` and `of_string` serializers for IPv4s and CIDRs. Both IPs
and CIDRs are represented as `Int63.t`, and thus are immediate under
64 bit systems. `of_string` does not allocate, and `to_string` only
allocates the resulting string.
