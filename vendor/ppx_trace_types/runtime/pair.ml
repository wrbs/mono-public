open Core

module T = struct
  type ('a, 'b) t = 'a * 'b [@@deriving bin_io, sexp]
end

include T
module Make_serializer = Serializer.Stable_with_two_parameters [@mode portable] (T)
module Make_deserializer = Deserializer.Stable_with_two_parameters [@mode portable] (T)

let%template serializer = (Make_serializer.make [@mode p])
[@@mode p = (portable, nonportable)]
;;

let%template deserializer = (Make_deserializer.make [@mode p])
[@@mode p = (portable, nonportable)]
;;
