open! Core
include One_format_intf

type 'a t : value mod contended

external%template wrap
  :  ((module S with type t = 'a)[@mode p])
  -> 'a t @ p
  @@ portable
  = "%identity"
[@@mode p = (portable, nonportable)]

external%template unwrap
  :  'a t @ p
  -> ((module S with type t = 'a)[@mode p])
  @@ portable
  = "%identity"
[@@mode p = (portable, nonportable)]
