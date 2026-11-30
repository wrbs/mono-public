(** Flow control for an HTTP response body that libcurl streams into a [Pipe].

    libcurl hands a response body to the application in chunks (typically up to 16kB) by
    calling the write callback set by [Curl.set_writefunction_buf]. [t] copies each chunk
    into a pipe for the consumer to read, and uses the pipe's size budget to decide how
    much of the body may be buffered ahead of the consumer:

    - while the pipe is within its size budget, chunks are written and the callback
      returns [Curl.Proceed];
    - once the pipe is over budget, the callback returns [Curl.Pause] so that libcurl
      stops reading the response. [t] then unpauses the transfer when the consumer has
      drained the pipe;
    - if the consumer closes the pipe, the callback returns [Curl.Abort] so that libcurl
      cancels the transfer.

    [t] makes no libcurl calls itself: unpausing is supplied by the caller as an effect,
    so that the state machine can be tested without a real transfer. *)

open! Core
open! Async

type t

(** [create ~writer ~unpause ~on_response_ready] creates the flow control state for a
    single transfer. [writer] is the write end of the pipe the body is streamed into; its
    size budget is what bounds buffering.

    [unpause] must resume the transfer that [t]'s write callback paused, which for libcurl
    means calling [curl_easy_pause] with no bits set followed by giving the multi handle a
    chance to make progress. [unpause] may hand data buffered while paused to the write
    callback before it returns, so it can fail with [CURLE_WRITE_ERROR] once the consumer
    has closed the pipe; [t] treats that as the expected end of an abandoned transfer and
    ignores it.

    [t] also calls [unpause] when the consumer closes the pipe while the transfer is
    paused, so that the next write callback can return [Curl.Abort].

    [on_response_ready] is called at most once. Either when the first body chunk arrives,
    or when the transfer finishes without one. *)
val create
  :  writer:Bigstring.t Pipe.Writer.t
  -> unpause:(unit -> unit)
  -> on_response_ready:(unit -> unit)
  -> t

(** The write callback for the transfer, to be installed with
    [Curl.set_writefunction_buf]. *)
val writefunction : t -> (Bigstring.t -> Curl.write_result) Staged.t

(** [notify_transfer_done t] tells [t] that the libcurl transfer has finished, so that [t]
    stops trying to unpause it. *)
val notify_transfer_done : t -> unit
