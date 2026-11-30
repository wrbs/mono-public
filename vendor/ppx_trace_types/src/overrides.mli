open! Base
open! Import

(** At various places, the user is allowed to provide a default converter and drop
    optionally the default converter.

    This module produces the actual converter to use in such situations. *)
module type S = sig
  type t

  val create : extra_conversions:expression list -> drop_default_conversion:bool -> t

  val to_conversion
    :  t
    -> default_conversion:expression
    -> loc:location
    -> mode:Mode_attr.t
    -> expression
end

module Serializer : S
module Deserializer : S

type t =
  { serializer : Serializer.t
  ; deserializer : Deserializer.t
  }

val create
  :  (module Attrs.For_declaration with type target = 'a)
  -> 'a
  -> loc:location
  -> mode:Mode_attr.t
  -> t
