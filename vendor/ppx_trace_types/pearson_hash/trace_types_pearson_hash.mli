@@ portable

open! Base

(** Pearson hash, from [https://en.wikipedia.org/wiki/Pearson_hashing].

    I chose this hash basically because it is simple to implement; speed isn't so much of
    a concern.

    This hash should remain stable. Changing it wouldn't cause incorrectness, but it will
    cause trace types tests to break. *)

val hash : string -> int
