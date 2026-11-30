open Base

module type%template S = sig
  type 'a t

  val wrap : 'a @ p -> 'a t
  val unwrap : 'a t -> 'a @ p
  val wrap_list : 'a list @ p -> 'a t list
  val unwrap_list : 'a t list -> 'a list @ p
  val wrap_iarray : 'a iarray @ p -> 'a t iarray
  val unwrap_iarray : 'a t iarray -> 'a iarray @ p
  val wrap_option : 'a option @ p -> 'a t option
  val unwrap_option : 'a t option -> 'a option @ p
  val map : 'a t -> f:('a @ p -> 'b @ p) -> 'b t
end
[@@mode p = (portable, nonportable)]

module M = struct
  type 'a t = 'a

  let wrap t = t
  let unwrap t = t
  let wrap_list t = t
  let unwrap_list t = t
  let wrap_iarray t = t
  let unwrap_iarray t = t
  let wrap_option t = t
  let unwrap_option t = t
  let map t ~f = f t
end

module%template M = Modes.Portable [@@mode portable]
