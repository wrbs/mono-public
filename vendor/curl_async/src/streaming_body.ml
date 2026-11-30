open! Core
open! Async

type t =
  { writer : Bigstring.t Pipe.Writer.t
  ; unpause : unit -> unit
  ; on_response_ready : unit -> unit
  ; mutable response_ready_fired : bool
  ; mutable paused : bool
  ; mutable transfer_done : bool
  }

let notify_response_ready t =
  if not t.response_ready_fired
  then (
    t.response_ready_fired <- true;
    t.on_response_ready ())
;;

let unpause_transfer t =
  t.paused <- false;
  (* [unpause] may hand the data libcurl buffered while the transfer was paused to the
     write callback before it returns. If the consumer has closed the pipe, that write
     callback returns [Curl.Abort], which libcurl reports as [CURLE_WRITE_ERROR]. That is
     the expected end of an abandoned transfer and is not an error. *)
  match t.unpause () with
  | () -> ()
  | exception Curl.CurlException (CURLE_WRITE_ERROR, (_ : int), (_ : string))
    when Pipe.is_closed t.writer -> ()
;;

let pause_transfer t =
  t.paused <- true;
  don't_wait_for
    (let%map.Deferred () = Pipe.pushback t.writer in
     if t.paused && not t.transfer_done then unpause_transfer t)
;;

let create ~writer ~unpause ~on_response_ready =
  let t =
    { writer
    ; unpause
    ; on_response_ready
    ; response_ready_fired = false
    ; paused = false
    ; transfer_done = false
    }
  in
  (* If the consumer closes the reader, actively wake up curl so the next write callback
     can return [Curl.Abort]. Without this, a paused transfer would sit forever waiting
     for the pipe to drain. (A transfer that is neither paused nor actively transferring
     data still has to rely on libcurl's own timeouts to notice; cancelling such a
     transfer cleanly would require exposing [Curl.Multi.remove] through [Curl_async],
     which is out of scope here.) *)
  don't_wait_for
    (let%map.Deferred () = Pipe.closed writer in
     if t.paused && not t.transfer_done then unpause_transfer t);
  t
;;

let notify_transfer_done t =
  t.transfer_done <- true;
  notify_response_ready t
;;

let can_write t = Deferred.is_determined (Pipe.pushback t.writer)

let writefunction t =
  stage (fun bstr ->
    notify_response_ready t;
    match Pipe.is_closed t.writer with
    | true -> Curl.Abort
    | false ->
      (match can_write t with
       | false ->
         pause_transfer t;
         Curl.Pause
       | true ->
         let chunk = Bigstring.copy bstr in
         Pipe.write_without_pushback t.writer chunk;
         Curl.Proceed ()))
;;
