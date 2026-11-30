open! Ppxlib

(** A format-valued attribute. Each attribute also accepts a [.pcre] suffix to change the
    default interpretation, an [.any] suffix to match any sequence of characters, and an
    [.embed] suffix to embed an existing unstring. *)
module Format_attr : sig
  type 'context t

  val get : 'context t -> 'context -> Ir.Hole_key.t Ir.Format.t option

  (** Registers whole-payload source corrections such as [@name [%pcre ...]] to
      [@name.pcre ...], [@name [%embed ...]] to [@name.embed ...], and [@name "%{hole}"]
      to [@name hole]. *)
  val register_shorthand_corrections : 'context t -> attributes -> unit
end

(** Ppxlib attribute declarations for [ppx_unstring].

    These define the format-valued attributes plus [@custom], [@custom_restring],
    [@repeated], and [@char] on their supported AST contexts. *)

val format : constructor_declaration Format_attr.t
val format_rtag : row_field Format_attr.t
val format_type : core_type Format_attr.t
val format_type_decl : type_declaration Format_attr.t
val unit : core_type Format_attr.t
val none : core_type Format_attr.t
val stringable : core_type Format_attr.t
val custom_unstring_core_type : (core_type, expression) Attribute.t
val custom_restring_core_type : (core_type, expression) Attribute.t
val repeated : (core_type, Ir.Repeated.t) Attribute.t
val pattern : core_type Format_attr.t
val char : (core_type, expression) Attribute.t
