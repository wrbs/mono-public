open! Core
open! Bonsai_term
open Bonsai.Let_syntax
open Event

let text ?(attrs = []) ~flavor string =
  View.text
    ~attrs:
      ([ Attr.fg (Bonsai_term_color_scheme.color ~flavor Bonsai_term_color_scheme.Text)
       ; Attr.bg (Bonsai_term_color_scheme.color ~flavor Bonsai_term_color_scheme.Crust)
       ]
       @ attrs)
    string
;;

let muted_text ~flavor string =
  text
    ~flavor
    ~attrs:
      [ Attr.fg (Bonsai_term_color_scheme.color ~flavor Bonsai_term_color_scheme.Subtext0)
      ]
    string
;;

let fill_background ~flavor ({ Dimensions.width; height } : Dimensions.t) view =
  View.zcat
    [ view
    ; View.rectangle
        ~width
        ~height
        ~attrs:
          [ Attr.bg
              (Bonsai_term_color_scheme.color ~flavor Bonsai_term_color_scheme.Crust)
          ]
        ()
    ]
;;

let framed_tile ~flavor ~is_focused ~focused_accent ~title body =
  let accent =
    if is_focused
    then Bonsai_term_color_scheme.color ~flavor focused_accent
    else Bonsai_term_color_scheme.color ~flavor Bonsai_term_color_scheme.Surface2
  in
  Bonsai_term_border_box.view
    ~line_type:(if is_focused then Thick else Round_corners)
    ~title
    ~title_attrs:
      [ Attr.bold
      ; Attr.fg accent
      ; Attr.bg (Bonsai_term_color_scheme.color ~flavor Bonsai_term_color_scheme.Crust)
      ]
    ~attrs:
      [ Attr.fg accent
      ; Attr.bg (Bonsai_term_color_scheme.color ~flavor Bonsai_term_color_scheme.Crust)
      ]
    ~left_padding:1
    ~right_padding:1
    body
;;

(* The header is not focusable nor resizable. *)
let header_component ~focused_name ~dimensions ~is_focused:_ (graph @ local) =
  let flavor = Bonsai_term_color_scheme.flavor graph in
  let view =
    let%arr { Dimensions.width; _ } = dimensions
    and focused_name
    and flavor in
    View.hcat
      [ text ~flavor ~attrs:[ Attr.bold ] " Workbench "
      ; muted_text
          ~flavor
          [%string
            "focused:%{focused_name}  Tab cycle  p toggle inspector  Esc focus counter"]
      ]
    |> fill_background ~flavor { Dimensions.width; height = 1 }
  in
  let%arr view in
  ~view, ~handler:(fun _ -> Captured_or_ignored.ignore)
;;

(* Handles [+]/[-]/[0] and ignores everything else. Because [app] passes this as
   [keyboard_fallback], those keys work even while the inspector is focused. *)
let counter_component ~dimensions ~is_focused (graph @ local) =
  let count, set_count = Bonsai.state 0 graph in
  let flavor = Bonsai_term_color_scheme.flavor graph in
  let view =
    let%arr ({ Dimensions.width; height } as dimensions) = dimensions
    and is_focused
    and count
    and flavor in
    let body =
      View.vcat
        [ text ~flavor [%string "count: %{count#Int}"]
        ; muted_text ~flavor "+ / -  change    0  reset"
        ; text ~flavor ""
        ; muted_text ~flavor [%string "size: %{width#Int}x%{height#Int}"]
        ; text ~flavor ""
        ; muted_text ~flavor "Keys the focused inspector ignores fall back"
        ; muted_text ~flavor "to this counter, so + / - always work."
        ]
    in
    framed_tile
      ~flavor
      ~is_focused
      ~focused_accent:Bonsai_term_color_scheme.Blue
      ~title:" Counter "
      body
    |> fill_background ~flavor dimensions
  in
  let handler =
    let%arr count and set_count in
    fun (event : Event.t) ->
      match event with
      | Key_press { key = ASCII ('+' | '='); mods = [] } ->
        Captured_or_ignored.capture (set_count (count + 1))
      | Key_press { key = ASCII ('-' | '_'); mods = [] } ->
        Captured_or_ignored.capture (set_count (count - 1))
      | Key_press { key = ASCII '0'; mods = [] } ->
        Captured_or_ignored.capture (set_count 0)
      | Key_press _ | Paste _ | Mouse _ -> Captured_or_ignored.ignore
  in
  let%arr view and handler in
  ~view, ~handler
;;

(* Logs clicks (in tile-local coordinates). The log state is persisted even when the
   inspector is hidden. *)
let inspector_component ~dimensions ~is_focused (graph @ local) =
  let clicks, set_clicks = Bonsai.state [] graph in
  let flavor = Bonsai_term_color_scheme.flavor graph in
  let view =
    let%arr ({ Dimensions.width; height } as dimensions) = dimensions
    and is_focused
    and clicks
    and flavor in
    let log =
      match clicks with
      | [] -> [ muted_text ~flavor "(no clicks yet)" ]
      | clicks -> List.map clicks ~f:(fun click -> text ~flavor click)
    in
    let body =
      View.vcat
        ([ muted_text ~flavor "Click to log local positions."
         ; muted_text ~flavor "x clear   p hide (keeps state)"
         ; muted_text ~flavor [%string "size: %{width#Int}x%{height#Int}"]
         ; text ~flavor ""
         ]
         @ log)
    in
    framed_tile
      ~flavor
      ~is_focused
      ~focused_accent:Bonsai_term_color_scheme.Mauve
      ~title:" Inspector "
      body
    |> fill_background ~flavor dimensions
  in
  let handler =
    let%arr clicks and set_clicks in
    fun (event : Event.t) ->
      match event with
      | Key_press { key = ASCII 'x'; mods = [] } ->
        Captured_or_ignored.capture (set_clicks [])
      | Mouse { kind = Left; position = { x; y }; _ } ->
        let click = [%string "click at %{x#Int},%{y#Int}"] in
        Captured_or_ignored.capture (set_clicks (List.take (click :: clicks) 5))
      | Key_press _ | Paste _ | Mouse _ -> Captured_or_ignored.ignore
  in
  let%arr view and handler in
  ~view, ~handler
;;

let app ~dimensions (graph @ local) =
  let is_inspector_open, toggle_inspector = Bonsai.toggle ~default_model:true graph in
  let inspector =
    Bonsai_term_tile_layout.tile
      ~key:"inspector"
      ~initial_size:(Weight 2)
      inspector_component
  in
  let counter =
    Bonsai_term_tile_layout.tile ~key:"counter" ~initial_size:(Weight 3) counter_component
  in
  (* Focus state is created outside [component] so the app can render the focused tile's
     name in the header. *)
  let focus = Bonsai_term_tile_layout.Focus.create ~initial:"counter" graph in
  let focused_name =
    let%arr focused = Bonsai_term_tile_layout.focused focus in
    match focused with
    | None -> "none"
    | Some key -> key
  in
  let header =
    Bonsai_term_tile_layout.tile
      ~key:"header"
      ~initial_size:(Cells 1)
      ~focusable:false
      ~resizable:false
      (header_component ~focused_name)
  in
  let main =
    Bonsai_term_tile_layout.container
      ~key:"main"
      ~initial_size:(Weight 3)
      ~orientation:Vertical
      (Nonempty_list.create header [ counter ])
  in
  let layout =
    Bonsai_term_tile_layout.container
      ~key:"root"
      ~orientation:Horizontal
      (Nonempty_list.create main [ inspector ])
  in
  (* [p] switches the rendered root between the whole layout and [main] *)
  let root =
    let%arr is_inspector_open in
    if is_inspector_open then "root" else "main"
  in
  let divider_attrs =
    let flavor = Bonsai_term_color_scheme.flavor graph in
    let%arr flavor in
    [ Attr.fg (Bonsai_term_color_scheme.color ~flavor Bonsai_term_color_scheme.Mauve)
    ; Attr.bg (Bonsai_term_color_scheme.color ~flavor Bonsai_term_color_scheme.Crust)
    ]
  in
  let output =
    Bonsai_term_tile_layout.component
      ~focus:(`Handle focus)
      ~root
      ~divider_attrs
      ~dimensions
      ~layout
      graph
  in
  let view =
    let%arr output in
    output.Bonsai_term_tile_layout.view
  in
  let handler =
    let%arr output and is_inspector_open and toggle_inspector in
    fun (event : Event.t) ->
      match event with
      | Key_press { key = ASCII 'p'; mods = [] } ->
        let refocus =
          (* Don't leave focus on the inspector when it is hidden. *)
          if is_inspector_open
          then output.actions.focus (Some "counter")
          else Effect.return ()
        in
        Captured_or_ignored.capture (Effect.all_unit [ toggle_inspector; refocus ])
      | Key_press { key = Tab; mods = [] } when is_inspector_open ->
        Captured_or_ignored.capture (output.actions.move_focus ~within:None Forward)
      | Key_press { key = Tab; mods = [ Shift ] } when is_inspector_open ->
        Captured_or_ignored.capture (output.actions.move_focus ~within:None Backward)
      | Key_press { key = Escape; mods = [] } ->
        Captured_or_ignored.capture (output.actions.focus (Some "counter"))
      | _ -> output.handler ~keyboard_fallback:"counter" event
  in
  ~view, ~handler
;;

let command =
  Async.Command.async_or_error
    ~summary:{|Demo app with a toggleable inspector sidebar|}
    (let%map_open.Command () = return () in
     fun () -> Bonsai_term_devtools_kernel.start app)
;;
