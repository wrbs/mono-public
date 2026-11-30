(** The bare definition of [Or_default.t], with no dependencies, so that
    [ppx_roundtrippable_command_param] can use it without pulling [Core] into the ppx
    driver. Everything else lives in [Or_default]. *)

type 'a t =
  | Custom of 'a
  | Default

val of_option : 'a option -> 'a t
