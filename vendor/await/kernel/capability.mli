@@ portable

open! Base

[%%template:
[@@@kind.default k = (value_or_null, value_or_null & value_or_null)]

(** An ['a Await.Capability.t] is a "capability" type based on an [Await.t].

    A type [t] which is exposed as being type-equal to [capability Await.Capability.t] can
    be used in contexts which have a local [Await.t], but cannot close over a [t] directly
    due to, eg, requiring an [unyielding] closure.

    This is primarily useful in scopes, to call, eg
    [Concurrent.with_scope_with_capability]. *)
type ('a : k) t =
  { capability : 'a @@ unyielding
  ; await : Await.t
  }
[@@deriving fields ~getters]]
