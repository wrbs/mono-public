@@ portable

(** A type, used with ppx_template, whose [@mode portable] version is [Modes.Portable.t]
    and whose default version is the identity type constructor. This is convenient for
    mocking mode-polymorphic uses of e.g. [List.map] from within a templated context. For
    example, the below function [my_map] takes its argument and returns its result at mode
    portable when called with [@mode portable], but by default takes and returns at mode
    nonportable.

    {[
      let%template my_map : (unit -> 'a @ p) list @ p -> 'a list @ p =
        fun xs ->
        let module M = M [@mode p] in
        List.map (M.wrap_list xs) ~f:(fun f ->
          let f = M.unwrap f in
          f () |> M.wrap)
        |> M.unwrap_list
      [@@mode p = (portable, nonportable)]
      ;;
    ]} *)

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

module M : S

module%template M : sig
  type 'a t : value mod portable

  include S [@mode portable] with type 'a t := 'a t
end
[@@mode portable]
