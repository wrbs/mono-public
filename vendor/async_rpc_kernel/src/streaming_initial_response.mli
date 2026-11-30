open! Core

(** What an expert streaming rpc implementation writes as the initial response of its
    stream:

    - [Initial_ok]: the stream starts and updates may follow. The bytes must be a whole
      [Stream_initial_message] payload whose [initial] is [Ok _].
    - [Initial_error]: the stream failed to start with a user-level error. This is
      terminal and the peer treats it as the end of the stream. The bytes must be a whole
      [Stream_initial_message] payload whose [initial] is [Error _].
    - [Rpc_error]: the stream failed to start with an rpc-level error. This is also
      terminal. The error is not relayed byte-for-byte and is re-encoded as an
      [Uncaught_exn].

    When the deferred returned by the implementation becomes determined, the ownership of
    [buf] passes to the library, so it's the responsibility of the implementation to
    ensure [buf] is not mutated once the deferred is determined. *)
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

module Kind : sig
  type t =
    | Initial_ok
    | Initial_error
  [@@deriving sexp_of]
end
