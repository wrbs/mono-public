open! Core

(** Like Persistent_var, but reads directly from session storage all the time instead
    using an intermediate var after the initial read. *)
module Session_storage_var : sig
  type 'a t

  val create
    :  (module Stringable.S with type t = 'a)
    -> unique_id:string
    -> default:'a
    -> 'a t

  val get : 'a t -> 'a
  val set : 'a t -> 'a -> unit
  val add_on_set_listener : 'a t -> (unit -> unit) -> unit
  val to_incr : 'a t -> 'a Ui_incr.t

  (** [set] on the output of this will raise. *)
  val map2 : 'a t -> 'b t -> f:('a -> 'b -> 'c) -> 'c t
end

(** Sets a property on the JavaScript global object. *)
val set_global_property : string -> 'a -> unit

(** Specialized function for setting [is_introspection_supported_var_name] to
    [supported_version] on the JavaScript global object. *)
val set_version : (module Bonsai_introspection_protocol.Page_hooks.Devtool_page) -> unit
