open! Core
open! Async
open Async_rpc_kernel

let metadata_key =
  (Rpc_metadata.V2.Key.Query.default_for_legacy [@alert "-legacy_query_metadata"])
;;

let rpc =
  Rpc.Rpc.create
    ~name:"metadata"
    ~version:1
    ~bin_query:Unit.bin_t
    ~bin_response:Unit.bin_t
    ~include_in_error_count:Only_on_exn
;;

let metadata_implementation = Rpc.Rpc.implement rpc (fun () () -> return ())

let set_metadata_receive_hook conn =
  match
    Async_rpc_kernel.Async_rpc_kernel_private.Connection.set_metadata_hooks
      conn
      ~key:metadata_key
      ~when_sending:(fun (_ : Rpc.Description.t) ~query_id:(_ : Int63.t) -> Null)
      ~on_receive:(fun (_ : Rpc.Description.t) ~query_id:(_ : Int63.t) payload ctx ->
        print_s [%sexp (payload : Rpc_metadata.V2.Payload.t or_null)];
        ctx)
  with
  | `Ok -> ()
  | `Already_set -> raise_s [%message "metadata hook was already set"]
;;

let make_metadata metadata =
  Rpc_metadata.V2.singleton
    metadata_key
    (Rpc_metadata.V2.Payload.of_string_maybe_truncate metadata)
;;

let%expect_test "metadata-aware rpc dispatch sends metadata to the server" =
  let caller = Babel.Caller.Rpc.singleton rpc in
  let%bind conn =
    Common.get_client
      [ metadata_implementation ]
      ~server_connection_state:set_metadata_receive_hook
  in
  let%bind conn = Versioned_rpc.Connection_with_menu.create conn >>| ok_exn in
  let%bind () = Babel.Caller.Rpc.dispatch_multi caller conn () >>| ok_exn in
  [%expect {| () |}];
  let%map () =
    Babel.Caller.Rpc.Expert.dispatch_multi_with_metadata
      caller
      conn
      ~metadata:(make_metadata "metadata")
      ()
    >>| ok_exn
  in
  [%expect {| (metadata) |}]
;;
