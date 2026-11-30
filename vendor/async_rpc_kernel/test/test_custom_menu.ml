open! Core
open! Async
module Rpc = Async_rpc.Rpc
module Menu = Async_rpc_kernel.Menu
module Rpc_kind = Async_rpc_kernel.Rpc_kind

let print_menu ~custom_menu =
  let%bind server =
    Rpc.Connection.serve
      ~custom_menu
      ~implementations:
        (Rpc.Implementations.create_exn
           ~implementations:[]
           ~on_unknown_rpc:`Raise
           ~on_exception:Log_on_background_exn)
      ~initial_connection_state:(fun (_ : Socket.Address.Inet.t) (_ : Rpc.Connection.t) ->
        ())
      ~where_to_listen:Tcp.Where_to_listen.of_port_chosen_by_os
      ()
  in
  let port = Tcp.Server.listening_on server in
  let where_to_connect =
    Tcp.Where_to_connect.of_host_and_port { Host_and_port.host = "localhost"; port }
  in
  let%bind client = Rpc.Connection.client where_to_connect >>| Result.ok_exn in
  match Rpc.Connection.peer_menu client with
  | None -> raise_s [%message "No menu received"]
  | Some menu ->
    let entries =
      Menu.With_kinds.of_menu menu
      |> Or_null.value_exn
      |> Menu.With_kinds.supported_rpcs_and_kinds
    in
    print_s
      [%message
        (entries : (Rpc.Description.t * Rpc_kind.t) list)
          ~includes_kinds:(Menu.includes_kinds menu : bool)];
    let%bind () = Rpc.Connection.close client in
    Tcp.Server.close server
;;

let%expect_test "custom_menu overrides auto-generated menu" =
  let custom_menu =
    (* Fake rpcs which don't actually exist. *)
    Menu.With_kinds.of_supported_rpcs_and_kinds
      [ { Rpc.Description.name = "custom-rpc"; version = 1 }, Rpc_kind.Rpc
      ; { Rpc.Description.name = "custom-one-way"; version = 1 }, Rpc_kind.One_way
      ; { Rpc.Description.name = "custom-pipe"; version = 1 }, Rpc_kind.Streaming_rpc
      ]
  in
  let%bind () = print_menu ~custom_menu:(fun () -> custom_menu) in
  [%expect
    {|
    ((entries
      ((((name custom-one-way) (version 1)) One_way)
       (((name custom-pipe) (version 1)) Streaming_rpc)
       (((name custom-rpc) (version 1)) Rpc)))
     (includes_kinds true))
    |}];
  return ()
;;

let%expect_test "custom_menu reflects dynamic state across connections" =
  let dynamic_menu =
    let menu_version = ref 0 in
    fun () ->
      incr menu_version;
      Menu.With_kinds.of_supported_rpcs_and_kinds
        [ { Rpc.Description.name = "dynamic-rpc"; version = !menu_version }, Rpc_kind.Rpc
        ]
  in
  let%bind () = print_menu ~custom_menu:dynamic_menu in
  [%expect
    {| ((entries ((((name dynamic-rpc) (version 1)) Rpc))) (includes_kinds true)) |}];
  let%map () = print_menu ~custom_menu:dynamic_menu in
  [%expect
    {| ((entries ((((name dynamic-rpc) (version 2)) Rpc))) (includes_kinds true)) |}]
;;
