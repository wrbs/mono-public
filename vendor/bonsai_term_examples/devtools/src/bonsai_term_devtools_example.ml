open! Core
open! Async
open Bonsai_term
open Bonsai.Let_syntax
open Event

module Double_rpc = struct
  let rpc =
    Rpc.Rpc.create
      ~name:"double"
      ~version:0
      ~bin_query:bin_int
      ~bin_response:bin_int
      ~include_in_error_count:Only_on_exn
  ;;
end

let implementations =
  Rpc.Implementations.create_exn
    ~implementations:
      [ Rpc.Rpc.implement Double_rpc.rpc (fun () count -> Deferred.return (count * 2)) ]
    ~on_unknown_rpc:`Close_connection
    ~on_exception:Log_on_background_exn
;;

let preview_connector =
  lazy
    (Rpc_effect_kernel.Connector.for_preview implementations ~connection_state:(fun _ ->
       ()))
;;

let connector (_ : Rpc_effect_kernel.Where_to_connect.t) = force preview_connector

module Self_endpoint = Rpc_effect_kernel.Where_to_connect.Register ()

let counter ~exit ~dimensions ~devtools_hint ~devtools_handler (graph @ local) =
  let count, set_count = Bonsai.state 0 graph in
  let flavor = Bonsai_term_color_scheme.flavor graph in
  let double =
    Rpc_effect_kernel.Rpc.dispatcher
      ~sexp_of_query:[%sexp_of: int]
      ~sexp_of_response:[%sexp_of: int]
      Double_rpc.rpc
      ~where_to_connect:(Bonsai.return Self_endpoint.where_to_connect)
      graph
  in
  let view =
    let%arr count
    and flavor
    and { Dimensions.width; height } = dimensions in
    let color color = Bonsai_term_color_scheme.color ~flavor color in
    let text ?(attrs = []) string =
      View.text
        ~attrs:
          ([ Attr.fg (color Bonsai_term_color_scheme.Text)
           ; Attr.bg (color Bonsai_term_color_scheme.Crust)
           ]
           @ attrs)
        string
    in
    View.zcat
      [ View.vcat
          [ text
              ~attrs:[ Attr.bold; Attr.fg (color Bonsai_term_color_scheme.Blue) ]
              "Bonsai_term devtools example"
          ; text [%string "count: %{count#Int}"]
          ; text
              [%string
                "press +/- to change the count, d to double it via RPC, \
                 %{devtools_hint}, q to quit"]
          ]
      ; View.rectangle
          ~attrs:[ Attr.bg (color Bonsai_term_color_scheme.Crust) ]
          ~width
          ~height
          ()
      ]
  in
  let handler =
    let%arr count and set_count and double and devtools_handler in
    fun (event : Event.t) ->
      let%bind.Captured_or_ignored () = devtools_handler event in
      match event with
      | Key_press { key = ASCII ('+' | '='); mods = [] } ->
        Captured_or_ignored.capture
          (Effect.Many
             [ set_count (count + 1)
             ; Bonsai_term.Debug.log [%string "incrementing count"]
             ])
      | Key_press { key = ASCII ('-' | '_'); mods = [] } ->
        Captured_or_ignored.capture
          (Effect.Many
             [ set_count (count - 1)
             ; Bonsai_term.Debug.log [%string "decrementing count"]
             ])
      | Key_press { key = ASCII 'd'; mods = [] } ->
        Captured_or_ignored.capture
          (match%bind.Effect double count with
           | Ok doubled ->
             Effect.Many
               [ set_count doubled; Bonsai_term.Debug.log "doubled count via RPC" ]
           | Error error -> Bonsai_term.Debug.log (Error.to_string_hum error))
      | Key_press { key = ASCII 'q'; mods = [] } -> Captured_or_ignored.capture (exit ())
      | _ -> Captured_or_ignored.ignore
  in
  ~view, ~handler
;;

let app ~devtools_hint ~devtools_handler ~exit ~dimensions (graph @ local) =
  let%sub ~view, ~handler =
    Rpc_effect_kernel.Private.with_connector
      connector
      (fun (graph @ local) ->
        let ~view, ~handler =
          counter ~exit ~dimensions ~devtools_hint ~devtools_handler graph
        in
        let%arr view and handler in
        ~view, ~handler)
      graph
  in
  ~view, ~handler
;;

let alternative_key_bindings =
  Bonsai_term_devtools_kernel.Key_bindings.create
    ~toggle:[ Bonsai_term_devtools_kernel.Key_binding.create ~mods:[ Ctrl ] (ASCII 'O') ]
    ~focus_forward:[ Bonsai_term_devtools_kernel.Key_binding.create Tab ]
    ~focus_backward:[ Bonsai_term_devtools_kernel.Key_binding.create ~mods:[ Shift ] Tab ]
    ()
;;

let command_for ?devtools_key_bindings ~devtools_hint () =
  let devtools_handler = Bonsai.return (fun _ -> Captured_or_ignored.ignore) in
  let app = app ~devtools_hint ~devtools_handler in
  let start =
    Command.Param.return (fun () ->
      Bonsai_term_devtools_kernel.start_with_exit ?devtools_key_bindings app)
  in
  Command.async_or_error
    ~summary:[%string "A counter with devtools on %{devtools_hint}"]
    start
;;

let app_with_open_control ~open_ ~exit ~dimensions graph =
  let devtools_handler =
    let%arr open_ in
    fun (event : Event.t) ->
      match event with
      | Key_press { key = ASCII 'o'; mods = [] } -> Captured_or_ignored.capture open_
      | _ -> Captured_or_ignored.ignore
  in
  app
    ~devtools_hint:"o to open devtools programmatically or F12 to toggle devtools"
    ~devtools_handler
    ~exit
    ~dimensions
    graph
;;

let custom_controls_command =
  let start =
    Command.Param.return (fun () ->
      let devtools_controls = Bonsai_term_devtools_kernel.Controls.create () in
      Bonsai_term_devtools_kernel.start_with_exit
        ~devtools_controls
        (fun ~exit ~dimensions graph ->
           let open_ =
             Bonsai_term_devtools_kernel.Controls.open_ devtools_controls graph
           in
           app_with_open_control ~open_ ~exit ~dimensions graph))
  in
  Command.async_or_error
    ~summary:"A counter that opens devtools through a Controls.t handle"
    start
;;

let command =
  Command.group
    ~summary:"A small counter for exercising Bonsai_term devtools"
    [ "default", command_for ~devtools_hint:"F12 for devtools" ()
    ; ( "alternative-keybindings"
      , command_for
          ~devtools_key_bindings:alternative_key_bindings
          ~devtools_hint:"Ctrl-O for devtools"
          () )
    ; "custom-controls", custom_controls_command
    ]
;;
