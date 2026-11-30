open! Core

type t =
  | Initial_ok of
      { buf : Bigstring.t
      ; pos : int
      ; len : int
      }
  | Initial_error of
      { buf : Bigstring.t
      ; pos : int
      ; len : int
      }
  | Rpc_error of Error.t

module Kind = struct
  type t =
    | Initial_ok
    | Initial_error
  [@@deriving sexp_of]
end
