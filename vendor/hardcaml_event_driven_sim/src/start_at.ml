open Core

type t =
  | Undefined
  | Zero
  | Randomized of Splittable_random.t
