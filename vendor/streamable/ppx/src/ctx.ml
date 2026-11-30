open! Ppx_helpers.Base_lite
open! Import

type t =
  { loc : location
  ; rpc : bool
  ; version : Version.t
  }
