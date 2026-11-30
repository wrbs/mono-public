open! Base
open Ocaml_common

module Interpolation_kind : sig
  type t =
    | Normal (* %{} *)
    | Option (* ?{} *)
    | List (* *{} *)
    | String (* #{} *)
  [@@deriving sexp_of, equal ~localize]

  val to_string : t -> string
  val to_sigil : t -> string
end

module Ocaml_expr : sig
  type t = Ppxlib.Ast.expression [@@deriving sexp_of]

  val to_string : t -> string
end

module Escape_kind : sig
  type t =
    | Escaped
    | Not_escaped
  [@@deriving sexp_of]
end

module Expr : sig
  type t =
    { expr : Ppxlib.Ast.expression
    ; code : string Ppxlib.Loc.t
    ; to_t : string Ppxlib.Loc.t option
    ; loc : Ppxlib.Location.t
    ; escape_kind : Escape_kind.t
    }
  [@@deriving sexp_of]

  val loc : t -> Ppxlib.Location.t
  val contains_comment : t -> bool Or_error.t
end

module Quote : sig
  module Elt : sig
    type t =
      | Literal of string Ppxlib.Loc.t
      | Expr of
          { expr : Expr.t
          ; interpolation_kind : Interpolation_kind.t
          (** While not explicitly outlined in the types here, the parser currently only
              allows for %[{ }] and #[{ }] interpolation in quote nodes *)
          }
    [@@deriving sexp_of]

    val loc : t -> Ppxlib.Location.t
  end

  type t = Elt.t list Ppxlib.Loc.t [@@deriving sexp_of]

  val loc : t -> Ppxlib.Location.t
  val split_on_space : t -> t list
  val to_source : t -> string

  (** [inner_loc] computes the location based off of the list of provided elements. It
      retrieves the head and the tail of the list and creates a new location with
      [loc_start] from [head] and [loc_end] from [tail].

      This location can be different from the location provided by [loc] and is useful for
      ppxes *)
  val inner_loc : ?loc_ghost:bool -> Elt.t list -> Ppxlib.Location.t option
end

module Closing_tag : sig
  type t =
    { loc : Ppxlib.Location.t
    ; is_fragment_like : bool
    }
  [@@deriving sexp_of]
end

module Literal : sig
  type t =
    | Literal of string Ppxlib.Loc.t
    | Component of
        { name : Ppxlib.Longident.t Ppxlib.Loc.t
        ; code : string Ppxlib.Loc.t
        }
  [@@deriving sexp_of]
end

module Tag : sig
  type t =
    | Literal of Literal.t
    | Expr of Expr.t
    | Fragment of Location.t
  [@@deriving sexp_of]

  val loc : t -> Ppxlib.Location.t
end

module rec Node : sig
  type t =
    | Text of string Ppxlib.Loc.t
    | Expr of
        { expr : Expr.t
        ; interpolation_kind : Interpolation_kind.t
        }
    | Element of Element.t
  [@@deriving sexp_of]

  val loc : t -> Ppxlib.Location.t
end

and Element : sig
  type t =
    { tag : Tag.t
    ; attrs : Attr.t list
    ; inner : Node.t list option
    ; loc : Location.t
    ; open_loc : Location.t
    ; closing_tag : Closing_tag.t option
    }
  [@@deriving sexp_of]

  val loc : t -> Ppxlib.Location.t
end

and Attr : sig
  module Value : sig
    type t =
      | Literal of Quote.t
      | Expr of Expr.t
    [@@deriving sexp_of]

    val loc : t -> Ppxlib.Location.t
  end

  module Sigil : sig
    type t =
      | Tilde
      | Question_mark
    [@@deriving sexp_of]
  end

  module Argument : sig
    type t =
      | Element of
          { element : Element.t
          ; loc : Ppxlib.Location.t
          }
      | Expr of Expr.t
    [@@deriving sexp_of]
  end

  type t =
    | Attr of
        { name : string Ppxlib.Loc.t
        ; value : Value.t option
        ; loc : Ppxlib.Location.t
        }
    | Expr of
        { expr : Expr.t
        ; interpolation_kind : Interpolation_kind.t
        }
    | Argument of
        { name : string Ppxlib.Loc.t
        ; argument : Argument.t option
        ; loc : Location.t
        ; sigil : Sigil.t
        }
  [@@deriving sexp_of]

  val loc : t -> Ppxlib.Location.t
end

module Traverse : sig
  class map : object
    method attr : Attr.t -> Attr.t
    method attr_value : Attr.Value.t -> Attr.Value.t
    method sigil : Attr.Sigil.t -> Attr.Sigil.t
    method expr : Expr.t -> Expr.t
    method element : Element.t -> Element.t
    method argument : Attr.Argument.t -> Attr.Argument.t
    method list : ('a -> 'a) -> 'a list -> 'a list
    method location : Location.t -> Location.t
    method node : Node.t -> Node.t
    method ocaml_expr : Ocaml_expr.t -> Ocaml_expr.t
    method escape_kind : Escape_kind.t -> Escape_kind.t
    method interpolation_kind : Interpolation_kind.t -> Interpolation_kind.t
    method literal : Literal.t -> Literal.t
    method longident : Ppxlib.Longident.t -> Ppxlib.Longident.t
    method option : ('a -> 'a) -> 'a option -> 'a option
    method quote : Quote.t -> Quote.t
    method quote_elt : Quote.Elt.t -> Quote.Elt.t
    method string : string -> string
    method int : int -> int
    method bool : bool -> bool
    method closing_tag : Closing_tag.t -> Closing_tag.t
    method tag : Tag.t -> Tag.t
    method with_loc : ('a -> 'a) -> 'a Ppxlib.Loc.t -> 'a Ppxlib.Loc.t
  end

  (** [iter] does _not_ parse nested [ppx_html] statements. See [Ppx_html_traverser] if
      you want that behavior *)
  class iter : object
    method attr : Attr.t -> unit
    method attr_value : Attr.Value.t -> unit
    method sigil : Attr.Sigil.t -> unit
    method expr : Expr.t -> unit
    method element : Element.t -> unit
    method argument : Attr.Argument.t -> unit
    method list : ('a -> unit) -> 'a list -> unit
    method location : Location.t -> unit
    method node : Node.t -> unit
    method ocaml_expr : Ocaml_expr.t -> unit
    method escape_kind : Escape_kind.t -> unit
    method interpolation_kind : Interpolation_kind.t -> unit
    method literal : Literal.t -> unit
    method longident : Ppxlib.Longident.t -> unit
    method option : ('a -> unit) -> 'a option -> unit
    method quote : Quote.t -> unit
    method quote_elt : Quote.Elt.t -> unit
    method string : string -> unit
    method int : int -> unit
    method bool : bool -> unit
    method closing_tag : Closing_tag.t -> unit
    method tag : Tag.t -> unit
    method with_loc : ('a -> unit) -> 'a Ppxlib.Loc.t -> unit
  end
end
