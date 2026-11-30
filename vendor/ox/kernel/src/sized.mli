open! Base

(** @inline *)
include module type of struct
  include Ppx_size_lib.Sized (** @inline *)
end
