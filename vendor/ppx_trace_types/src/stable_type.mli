open! Base
open! Import

val conversion
  :  core_type
     (** [unwrap_option] should be set to [true] when the enclosing type declaration
         carries an [[@option]] attribute that has not been consumed yet. If so,
         [conversion] expects that [core_type] corresponds to some [Option.t] (failing
         otherwise) and returns an expression that will (de)serialize the inner type as
         unboxed. *)
  -> unwrap_option:bool
  -> which_conversion:Which_conversion.t
  -> mode:Mode_attr.t
  -> portable:bool
  -> expression * preamble:structure
