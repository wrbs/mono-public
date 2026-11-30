open! Base
open! Ppxlib

val ocaml_expression : string Ppxlib.Loc.t -> expression

(** [of_string] returns the AST representation of the provided [string].

    [?filter_empty_text_nodes] (default:true) can be used to preserve whitespace
    information in the AST. This is only really useful in treesmashes

    [?on_comment] gets called for every comment node, which doesn't appear in the parsed
    AST. *)
val of_string
  :  ?filter_empty_text_nodes:bool
  -> ?on_comment:(Ppxlib.Location.t -> unit)
  -> loc:Location.t
  -> string
  -> Model.Node.t list

module Private : sig
  val collapse_prefix_and_trailing_ws : string -> string
  val collapse_ws : string -> string
end

module For_testing : sig
  module Locations : sig
    type t
  end

  val make_loc : string -> Locations.t
  val string : locs:Locations.t -> string -> unit Angstrom.t
  val char : locs:Locations.t -> char -> unit Angstrom.t
  val retrieve_error : string -> 'a
end
