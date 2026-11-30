open! Core
open! Bonsai_term
open Bonsai.Let_syntax

let color ~flavor color = Bonsai_term_color_scheme.color ~flavor color

let text ?(attrs = []) ~flavor string =
  View.text
    ~attrs:
      ([ Attr.fg (color ~flavor Bonsai_term_color_scheme.Text)
       ; Attr.bg (color ~flavor Bonsai_term_color_scheme.Crust)
       ]
       @ attrs)
    string
;;

let muted_text ~flavor string =
  text ~flavor ~attrs:[ Attr.fg (color ~flavor Bonsai_term_color_scheme.Subtext0) ] string
;;

let fill_background ~flavor ({ Dimensions.width; height } : Dimensions.t) view =
  View.zcat
    [ view
    ; View.rectangle
        ~width
        ~height
        ~attrs:[ Attr.bg (color ~flavor Bonsai_term_color_scheme.Crust) ]
        ()
    ]
;;

let framed_tile ~flavor ~is_focused ~focused_accent ~title body =
  let accent =
    if is_focused
    then color ~flavor focused_accent
    else color ~flavor Bonsai_term_color_scheme.Surface2
  in
  Bonsai_term_border_box.view
    ~line_type:(if is_focused then Thick else Round_corners)
    ~title
    ~title_attrs:
      [ Attr.bold
      ; Attr.fg accent
      ; Attr.bg (color ~flavor Bonsai_term_color_scheme.Crust)
      ]
    ~attrs:[ Attr.fg accent; Attr.bg (color ~flavor Bonsai_term_color_scheme.Crust) ]
    ~left_padding:1
    ~right_padding:1
    body
;;

let tile_component
  ~title
  ~description
  ~focused_accent
  ~help
  ~dimensions
  ~is_focused
  (graph @ local)
  =
  let last_event, set_last_event = Bonsai.state "None" graph in
  let flavor = Bonsai_term_color_scheme.flavor graph in
  let view =
    let%arr ({ Dimensions.width; height } as dimensions) = dimensions
    and is_focused
    and last_event
    and flavor in
    let focus_status = if is_focused then "focused" else "not focused" in
    let body =
      [ text ~flavor description
      ; muted_text ~flavor [%string "State: %{focus_status}"]
      ; muted_text ~flavor [%string "Size: %{width#Int}x%{height#Int}"]
      ; muted_text ~flavor [%string "Last event: %{last_event}"]
      ]
      @ List.map help ~f:(fun line -> text ~flavor line)
      |> View.vcat
    in
    framed_tile ~flavor ~is_focused ~focused_accent ~title body
    |> fill_background ~flavor dimensions
  in
  let handler =
    let%arr set_last_event in
    fun (event : Event.t) ->
      match event with
      | Key_press { key = ASCII 'c'; mods = [] } ->
        Captured_or_ignored.capture (set_last_event "None")
      | Key_press _ | Paste _ | Mouse { kind = Left | Right | Middle | Scroll _; _ } ->
        Captured_or_ignored.capture
          (set_last_event (Sexp.to_string_hum ([%sexp_of: Event.t] event)))
      | Mouse { kind = Hover | Drag | Release; _ } -> Captured_or_ignored.ignore
  in
  let%arr view and handler in
  ~view, ~handler
;;

let tile_1 =
  Bonsai_term_tile_layout.tile
    ~key:"tile-1"
    ~initial_size:(Weight 3)
    (tile_component
       ~title:" Tile 1 "
       ~description:"Weight 3"
       ~focused_accent:Bonsai_term_color_scheme.Blue
       ~help:
         [ ""
         ; "Tab / Shift-Tab  cycle focus"
         ; "1 / 2 / 3        focus a tile"
         ; "Escape          clear focus"
         ; "Click            focus and route locally"
         ; "Drag divider     resize adjacent tiles"
         ; "c                 clear the last event"
         ])
;;

let tile_2 =
  Bonsai_term_tile_layout.tile
    ~key:"tile-2"
    ~initial_size:(Cells 8)
    (tile_component
       ~title:" Tile 2 "
       ~description:"Fixed at 8 cells"
       ~focused_accent:Bonsai_term_color_scheme.Mauve
       ~help:[])
;;

let tile_3 =
  Bonsai_term_tile_layout.tile
    ~key:"tile-3"
    ~initial_size:(Weight 1)
    (tile_component
       ~title:" Tile 3 "
       ~description:"Weight 1"
       ~focused_accent:Bonsai_term_color_scheme.Teal
       ~help:[])
;;

let right_column =
  Bonsai_term_tile_layout.container
    ~key:"container-1"
    ~initial_size:(Weight 2)
    ~orientation:Vertical
    (Nonempty_list.create tile_2 [ tile_3 ])
;;

let layout =
  Bonsai_term_tile_layout.container
    ~key:"container-2"
    ~orientation:Horizontal
    (Nonempty_list.create tile_1 [ right_column ])
;;

let app ~dimensions (graph @ local) =
  let output =
    Bonsai_term_tile_layout.component ~focus:(`Initial "tile-1") ~dimensions ~layout graph
  in
  let view =
    let%arr output in
    output.view
  in
  let handler =
    let%arr output in
    fun (event : Event.t) ->
      match event with
      | Key_press { key = Tab; mods = [] } ->
        Captured_or_ignored.capture
          (output.actions.move_focus ~within:(Some "container-2") Forward)
      | Key_press { key = Tab; mods = [ Shift ] } ->
        Captured_or_ignored.capture
          (output.actions.move_focus ~within:(Some "container-2") Backward)
      | Key_press { key = ASCII '1'; mods = [] } ->
        Captured_or_ignored.capture (output.actions.focus (Some "tile-1"))
      | Key_press { key = ASCII '2'; mods = [] } ->
        Captured_or_ignored.capture (output.actions.focus (Some "tile-2"))
      | Key_press { key = ASCII '3'; mods = [] } ->
        Captured_or_ignored.capture (output.actions.focus (Some "tile-3"))
      | Key_press { key = Escape; mods = [] } ->
        Captured_or_ignored.capture (output.actions.focus None)
      | _ -> output.handler event
  in
  ~view, ~handler
;;

let command =
  Async.Command.async_or_error
    ~summary:{|Sizing, focus, and divider-resize basics|}
    (let%map_open.Command () = return () in
     fun () -> Bonsai_term_devtools_kernel.start app)
;;
