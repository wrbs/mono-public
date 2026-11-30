open! Core
open! Async

(** a connection to an hg command server *)
type t

module Ssh : sig
  type t =
    { host : string
    ; user : string option
    ; options : string list
    }
end

(** [create addr] starts an hg command server at that location. A local server starts in
    [working_dir], which defaults to the home directory. *)
val create
  :  ?env:Process.env
  -> ?hg_binary:string
  -> ?config:(string * string) list
  -> ?working_dir:string
  -> accepted_encodings:[ `Ascii | `Utf8 ] list
  -> Ssh.t option
  -> t Or_error.t Deferred.t

(** [pid t] is the pid of the server process. *)
val pid : t -> Pid.t Deferred.t

(** [destroy t] closes stdin on the hg process and waits for it to exit *)
val destroy : t -> unit Deferred.t

(** [run_command t ~cwd args] uses [t] to run "hg $args" in [cwd]. Returns an error if the
    server has exited or breaks protocol. *)
val run_command : t -> cwd:string -> string list -> Process.Output.t Or_error.t Deferred.t

module For_tests : sig
  val process : t -> Process.t Deferred.t
end
