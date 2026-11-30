open! Base
open! Import

module type For_declaration = sig
  type target
  type 'a t := (target, 'a) Attribute.t

  val name : string t
  val id : int t
  val sort_key : expression t
  val drop_default_serializer : unit t
  val extra_serializer : expression t
  val drop_default_deserializer : unit t
  val extra_deserializer : expression t
  val default_value : expression t
  val option : unit t
end

module type Attrs = sig
  module type For_declaration = For_declaration

  module For_label_declaration : For_declaration with type target = label_declaration

  module For_constructor_declaration :
    For_declaration with type target = constructor_declaration

  module For_row_field : For_declaration with type target = row_field

  module For_type : sig
    type target := core_type
    type 'a t := (target, 'a) Attribute.t

    val stable : unit t
    val stable_constructor : unit t
    val option : unit t
  end
end
