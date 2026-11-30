open Core

type ('key, 'value, 'cmp) t =
  | Value of 'value
  | Map of ('key, ('key, 'value, 'cmp) t, 'cmp) Map.t
