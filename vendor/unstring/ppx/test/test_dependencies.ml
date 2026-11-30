open! Shadow_stdlib
open! Unstring.Export

type t = { value : int }
[@@deriving unstring ~restring ~of_string ~on_ambiguity:`Raise_opaque]
[@@format [%pcre "value= +"] value]
