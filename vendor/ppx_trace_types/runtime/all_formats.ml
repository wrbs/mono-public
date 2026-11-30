open! Core
include All_formats_intf

let stable (type a) (module M : Binable_and_sexpable.S with type t = a) =
  let module N = struct
    include M
  end
  in
  (module N : S with type t = a)
;;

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
