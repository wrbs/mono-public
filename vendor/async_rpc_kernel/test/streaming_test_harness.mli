open! Core
open! Async
open! Import

val read_bin_prot : 'a Bin_prot.Type_class.reader -> Bigstring.t @ local -> pos:int -> 'a

val initial_response
  :  'a Bin_prot.Type_class.writer
  -> ('a, Error.t) Result.t
  -> Rpc.State_rpc.Expert.Streaming_initial_response.t

val write_update
  :  ?expected_result:[ `Ok | `Closed ]
  -> 'a Bin_prot.Type_class.writer
  -> _ Rpc.Pipe_rpc.Direct_stream_writer.t
  -> 'a
  -> unit

module Fixed_rpcs : sig
  (** Streams [query] updates then eof. *)
  module Counting_pipe : sig
    val rpc : (int, int, Error.t) Rpc.Pipe_rpc.t
  end

  (** Always fails to start with a user-level error. *)
  module Initial_user_error_pipe : sig
    val rpc : (unit, int, Error.t) Rpc.Pipe_rpc.t
  end

  (** Streams a single update then holds the stream open until the peer closes it; used to
      test aborts. [on_closed] is called when the stream closes. *)
  module Held_open_pipe : sig
    val rpc : (unit, int, Error.t) Rpc.Pipe_rpc.t
  end

  (** Streams two updates then ends the stream via [close_with_error]. *)
  module Close_with_error_pipe : sig
    val rpc : (unit, int, Error.t) Rpc.Pipe_rpc.t
  end

  (** Responds with bytes that are not a well-formed [Stream_initial_message]. *)
  module Garbage_initial_pipe : sig
    val rpc : (unit, int, Error.t) Rpc.Pipe_rpc.t
  end

  (** Responds with state [query] and updates [query + 1] and [query + 2]. *)
  module Counting_state : sig
    val rpc : (int, int, int, Error.t) Rpc.State_rpc.t
  end

  (** Not implemented by the server. Callers will observe [Unimplemented_rpc] error before
      the initial response. *)
  module Unimplemented_pipe : sig
    val rpc : (unit, int, Error.t) Rpc.Pipe_rpc.t
  end

  val implementations
    :  on_held_open_pipe_closed:(unit -> unit)
    -> unit Rpc.Implementation.t list

  val descriptions : Rpc.Description.t list
end

(** Serves [Fixed_rpcs.implementations] plus [additional_implementations] and runs [f]
    against a client connection to that server. *)
val with_server_connection
  :  ?additional_implementations:unit Rpc.Implementation.t list
  -> ?on_held_open_pipe_closed:(unit -> unit)
  -> (Rpc.Connection.t -> 'a Deferred.t)
  -> 'a Deferred.t
