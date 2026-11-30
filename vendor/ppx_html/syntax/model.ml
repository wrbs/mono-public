open Base

module Interpolation_kind = struct
  type t =
    | Normal (* %{} *)
    | Option (* ?{} *)
    | List (* *{} *)
    | String (* #{} *)
  [@@deriving sexp_of, equal ~localize]

  let to_string = function
    | Normal -> "percent-based (%{})"
    | Option -> "option (?{})"
    | List -> "list (*{})"
    | String -> "string (#{})"
  ;;

  let to_sigil = function
    | Normal -> "%"
    | Option -> "?"
    | List -> "*"
    | String -> "#"
  ;;
end

module Ocaml_expr = struct
  type t = Ppxlib.Ast.expression

  let to_string t =
    assert (String.is_empty (Stdlib.Format.flush_str_formatter ()));
    Ppxlib.Pprintast.expression Stdlib.Format.str_formatter t;
    Stdlib.Format.flush_str_formatter ()
  ;;

  let sexp_of_t t = Sexp.Atom (to_string t)
end

module Location = struct
  include Ppxlib.Location

  let to_string { loc_start; loc_end; _ } =
    if String.( <> ) loc_start.pos_fname loc_end.pos_fname
    then
      [%string
        "%{loc_start.pos_fname}[%{loc_start.pos_lnum#Int}:%{loc_start.pos_cnum - \
         loc_start.pos_bol#Int}]-%{loc_end.pos_fname}[%{loc_end.pos_lnum#Int}:%{loc_end.pos_cnum \
         - loc_end.pos_bol#Int}]"]
    else if Int.( <> ) loc_start.pos_lnum loc_end.pos_lnum
    then
      [%string
        "%{loc_start.pos_fname}[%{loc_start.pos_lnum#Int}:%{loc_start.pos_cnum - \
         loc_start.pos_bol#Int}-%{loc_end.pos_lnum#Int}:%{loc_end.pos_cnum - \
         loc_end.pos_bol#Int}]"]
    else if Int.( <> ) loc_start.pos_cnum loc_end.pos_cnum
    then
      [%string
        "%{loc_start.pos_fname}[%{loc_start.pos_lnum#Int}:%{loc_start.pos_cnum - \
         loc_start.pos_bol#Int}-%{loc_end.pos_cnum - loc_end.pos_bol#Int}]"]
    else
      [%string
        "%{loc_start.pos_fname}[%{loc_start.pos_lnum#Int}:%{loc_start.pos_cnum - \
         loc_start.pos_bol#Int}"]
  ;;

  let sexp_of_t t = Sexp.Atom (to_string t)
  let length t = t.loc_end.pos_cnum - t.loc_start.pos_cnum
end

module Loc = struct
  type 'a t = 'a Ppxlib.Loc.t =
    { txt : 'a
    ; loc : Location.t
    }
  [@@deriving sexp_of]
end

module Escape_kind = struct
  type t =
    | Escaped
    | Not_escaped
  [@@deriving sexp_of]
end

module Expr = struct
  type t =
    { expr : Ocaml_expr.t
    ; code : string Loc.t
    ; to_t : string Loc.t option
    ; loc : Location.t
    ; escape_kind : Escape_kind.t
    }
  [@@deriving sexp_of]

  let loc t = t.loc

  let to_source t =
    let code = t.code.txt in
    let to_t =
      match t.to_t with
      | None -> ""
      | Some to_t -> [%string "#%{to_t.txt}"]
    in
    let min_len = String.length code + String.length to_t in
    let target_len =
      Location.length t.loc
      -
      match t.escape_kind with
      | Escaped -> String.length "%{}"
      | Not_escaped -> 0
    in
    (* Try really hard to preserve the expression length *)
    let code = String.pad_right ~char:' ' code ~len:(target_len - String.length to_t) in
    let len = String.length code + String.length to_t in
    assert (len >= min_len);
    assert (len >= target_len);
    assert (len = if target_len < min_len then min_len else target_len);
    code ^ to_t
  ;;

  let contains_comment { code = { txt; _ }; _ } =
    let%map.Or_error tokens = Ocaml_parsing.string_tokens txt in
    List.exists tokens ~f:(function
      | DOCSTRING _ -> true
      | COMMENT _ -> true
      | _ -> false)
  ;;
end

module Quote = struct
  module Elt = struct
    type t =
      | Literal of string Loc.t
      | Expr of
          { expr : Expr.t
          ; interpolation_kind : Interpolation_kind.t
          }
    [@@deriving sexp_of]

    let loc = function
      | Literal t -> t.loc
      | Expr { expr; _ } -> Expr.loc expr
    ;;

    let to_source = function
      | Literal t -> t.txt
      | Expr { expr; interpolation_kind } ->
        let source = Expr.to_source expr in
        let prefix =
          match interpolation_kind with
          | String -> "#{"
          | Normal -> "%{"
          | Option -> "?"
          | List -> "*{"
        in
        prefix ^ source ^ "}"
    ;;
  end

  type t = Elt.t list Loc.t [@@deriving sexp_of]

  let inner_loc ?(loc_ghost = false) (elts : Elt.t list) =
    match elts with
    | [] -> None
    | first :: _ ->
      let first_loc = Elt.loc first in
      let last_loc = List.last elts |> Option.value_map ~f:Elt.loc ~default:first_loc in
      Some
        { Ppxlib.Location.loc_start = first_loc.loc_start
        ; loc_end = last_loc.loc_end
        ; loc_ghost
        }
  ;;

  let loc (t : t) = t.loc

  let split_on_space ({ txt; loc = _ } : t) =
    let is_ws = function
      | Elt.Literal { txt; _ } ->
        (not (String.is_empty txt)) && String.for_all txt ~f:Char.is_whitespace
      | _ -> false
    in
    txt
    |> List.group ~break:(fun a b -> is_ws a || is_ws b)
    |> List.filter ~f:(Fn.non (List.for_all ~f:is_ws))
    |> List.map ~f:(fun txt ->
      let first = List.hd_exn txt |> Elt.loc in
      let last = List.last_exn txt |> Elt.loc in
      { Loc.txt; loc = { first with loc_end = last.loc_end } })
  ;;

  let to_source (t : t) = List.map t.txt ~f:Elt.to_source |> String.concat ~sep:""
end

module Longident = struct
  type t = Ppxlib.Longident.t =
    | Lident of string
    | Ldot of t * string
    | Lapply of t * t
  [@@deriving sexp_of]
end

module Closing_tag = struct
  type t =
    { loc : Location.t
    ; is_fragment_like : bool (* if is_fragment_like then "</>" else "</Foo.f>" *)
    }
  [@@deriving sexp_of]
end

module Literal = struct
  type t =
    | Literal of string Loc.t
    | Component of
        { name : Longident.t Loc.t
        ; code : string Loc.t
        }
  [@@deriving sexp_of]
end

module Tag = struct
  type t =
    | Literal of Literal.t
    | Expr of Expr.t
    | Fragment of Location.t
  [@@deriving sexp_of]

  let loc = function
    | Literal (Literal { loc; _ } | Component { name = { loc; _ }; _ }) -> loc
    | Expr t -> Expr.loc t
    | Fragment loc -> loc
  ;;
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
end = struct
  type t =
    | Text of string Loc.t
    | Expr of
        { expr : Expr.t
        ; interpolation_kind : Interpolation_kind.t
        }
    | Element of Element.t
  [@@deriving sexp_of]

  let loc = function
    | Text t -> t.loc
    | Expr t -> Expr.loc t.expr
    | Element t -> Element.loc t
  ;;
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
end = struct
  type t =
    { tag : Tag.t
    ; attrs : Attr.t list
    ; inner : Node.t list option
    ; loc : Location.t
    ; open_loc : Location.t
    ; closing_tag : Closing_tag.t option
    }
  [@@deriving sexp_of]

  let loc t = t.loc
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
end = struct
  module Value = struct
    type t =
      | Literal of Quote.t
      | Expr of Expr.t
    [@@deriving sexp_of]

    let loc = function
      | Literal t -> Quote.loc t
      | Expr t -> Expr.loc t
    ;;
  end

  module Sigil = struct
    type t =
      | Tilde
      | Question_mark
    [@@deriving sexp_of]
  end

  module Argument = struct
    type t =
      | Element of
          { element : Element.t
          ; loc : Location.t
          }
      | Expr of Expr.t
    [@@deriving sexp_of]
  end

  type t =
    | Attr of
        { name : string Loc.t
        ; value : Value.t option
        ; loc : Location.t
        }
    | Expr of
        { expr : Expr.t
        ; interpolation_kind : Interpolation_kind.t
        }
    | Argument of
        { name : string Loc.t
        ; argument : Argument.t option
        ; loc : Location.t
        ; sigil : Sigil.t
        }
  [@@deriving sexp_of]

  let loc = function
    | Attr { name = _; value = _; loc } -> loc
    | Expr expr -> Expr.loc expr.expr
    | Argument { name = _; argument = _; sigil = _; loc } -> loc
  ;;
end

include struct
  type ocaml_expr = Ocaml_expr.t
  type location = Ppxlib.location

  type 'a with_loc = 'a Ppxlib.Loc.t =
    { txt : 'a
    ; loc : location
    }

  and interpolation_kind = Interpolation_kind.t =
    | Normal
    | Option
    | List
    | String

  and escape_kind = Escape_kind.t =
    | Escaped
    | Not_escaped

  and expr = Expr.t =
    { expr : ocaml_expr
    ; code : string with_loc
    ; to_t : string with_loc option
    ; loc : location
    ; escape_kind : escape_kind
    }

  and element = Element.t =
    { tag : tag
    ; attrs : attr list
    ; inner : node list option
    ; loc : location
    ; open_loc : location
    ; closing_tag : closing_tag option
    }

  and argument = Attr.Argument.t =
    | Element of
        { element : element
        ; loc : location
        }
    | Expr of expr

  and quote_elt = Quote.Elt.t =
    | Literal of string with_loc
    | Expr of
        { expr : expr
        ; interpolation_kind : interpolation_kind
        }

  and quote = quote_elt list with_loc

  and attr_value = Attr.Value.t =
    | Literal of quote
    | Expr of expr

  and sigil = Attr.Sigil.t =
    | Tilde
    | Question_mark

  and attr = Attr.t =
    | Attr of
        { name : string with_loc
        ; value : attr_value option
        ; loc : location
        }
    | Expr of
        { expr : expr
        ; interpolation_kind : interpolation_kind
        }
    | Argument of
        { name : string with_loc
        ; argument : argument option
        ; loc : location
        ; sigil : sigil
        }

  and longident = Longident.t =
    | Lident of string
    | Ldot of longident * string
    | Lapply of longident * longident

  and closing_tag = Closing_tag.t =
    { loc : location
    ; is_fragment_like : bool
    }

  and literal = Literal.t =
    | Literal of string with_loc
    | Component of
        { name : longident with_loc
        ; code : string with_loc
        }

  and tag = Tag.t =
    | Literal of literal
    | Expr of expr
    | Fragment of location

  and node = Node.t =
    | Text of string with_loc
    | Expr of
        { expr : expr
        ; interpolation_kind : interpolation_kind
        }
    | Element of element
  [@@deriving traverse_map, traverse_iter]
end

module Traverse = struct
  class map' =
    object
      inherit map
      method list : 'a. ('a -> 'a) -> 'a list -> 'a list = fun f -> List.map ~f
      method option : 'a. ('a -> 'a) -> 'a option -> 'a option = fun f -> Option.map ~f
      method string : string -> string = Fn.id
      method int : int -> int = Fn.id
      method bool : bool -> bool = Fn.id
      method ocaml_expr : ocaml_expr -> ocaml_expr = Fn.id
      method location : location -> location = Fn.id
    end

  class iter' =
    object
      inherit iter
      method list : 'a. ('a -> unit) -> 'a list -> unit = fun f -> List.iter ~f
      method option : 'a. ('a -> unit) -> 'a option -> unit = fun f -> Option.iter ~f
      method string : string -> unit = fun _ -> ()
      method int : int -> unit = fun _ -> ()
      method bool : bool -> unit = fun _ -> ()
      method ocaml_expr : ocaml_expr -> unit = fun _ -> ()
      method location : location -> unit = fun _ -> ()
    end

  class map = map'
  class iter = iter'
end
