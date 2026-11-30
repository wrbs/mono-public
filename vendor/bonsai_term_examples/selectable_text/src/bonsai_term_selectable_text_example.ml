open! Core
open Async
open! Bonsai_term
open Bonsai.Let_syntax
module Color_scheme = Bonsai_term_color_scheme

module Scroll_direction = struct
  type t =
    | Up
    | Down
end

let header_height = 3
let footer_height = 2
let box_border_width = 1
let box_padding = 1
let box_vertical_chrome = 2 * (box_border_width + box_padding)
let box_horizontal_chrome = 2 * (box_border_width + box_padding)

let paragraphs =
  [ [ "Triple-click any line in this paragraph."
    ; "All three lines share one logical block,"
    ; "so the whole paragraph becomes selected."
    ]
  ; [ "Selections can keep going after text leaves the viewport."
    ; "Start a drag, park at the top or bottom edge,"
    ; "and the demo auto-scrolls one line at a time."
    ]
  ; [ "You can also scroll without selecting anything."
    ; "Use j and k for one line, d and u for half a screen,"
    ; "or g and G to jump to the top and bottom."
    ]
  ; [ "Double-click still selects a word under the pointer."
    ; "A subsequent drag extends the selection word by word,"
    ; "which is handy for selecting a precise phrase."
    ]
  ; [ "Unicode grapheme clusters remain intact while selecting."
    ; "Try dragging across this hamster: 🐹 hello 🐹"
    ; "Multi-code-point graphemes too: héllo ❤️ farmer 🧑‍🌾"
    ; "The copied text contains exactly what you highlighted."
    ]
  ; [ "Selections survive scrolling out of the viewport."
    ; "Right-click or press Ctrl-C after a long drag,"
    ; "and every selected paragraph is copied in reading order."
    ]
  ]
;;

let color ~flavor color = Color_scheme.color ~flavor color

let app_with_exit ~exit ~dimensions (local_ graph) =
  let flavor = Color_scheme.flavor graph in
  let t =
    Bonsai_term_selectable_text.create
      ~same_block:(fun a b -> a / 100 = b / 100)
      (module Int)
      graph
  in
  let selectable_text = Bonsai_term_selectable_text.selectable_text t in
  let selected_text = Bonsai_term_selectable_text.selected_text t in
  let content =
    let%arr selectable_text and flavor in
    paragraphs
    |> List.mapi ~f:(fun paragraph_index lines ->
      lines
      |> List.mapi ~f:(fun line_index line ->
        let id = (paragraph_index * 100) + line_index in
        selectable_text ~id ~attrs:[ Attr.fg (color ~flavor Text) ] line)
      |> View.vcat)
    |> List.intersperse ~sep:(View.text "")
    |> View.vcat
  in
  let scroller_dimensions =
    let%arr { Dimensions.height; width } = dimensions in
    { Dimensions.height =
        Int.max 0 (height - header_height - footer_height - box_vertical_chrome)
    ; width = Int.max 0 (width - box_horizontal_chrome - 1)
    }
  in
  let%sub { view = scrolled_content
          ; inject
          ; less_keybindings_handler
          ; scroll_position
          ; _
          }
    =
    Bonsai_term_scroller.component
      ~crop_width_if_too_big:`No
      ~dimensions:scroller_dimensions
      content
      graph
  in
  let view =
    let%arr scrolled_content
    and scroll_position
    and selected_text
    and flavor
    and { Dimensions.width; height } = dimensions
    and { Dimensions.height = scroller_height; width = _ } = scroller_dimensions in
    let header =
      View.vcat
        [ View.text
            ~attrs:[ Attr.bold; Attr.fg (color ~flavor Mauve) ]
            "  bonsai_term selectable text"
        ; View.text
            ~attrs:[ Attr.fg (color ~flavor Subtext0) ]
            "  Drag to select; double-click a word; triple-click a paragraph."
        ; View.text
            ~attrs:[ Attr.fg (color ~flavor Subtext1) ]
            "  Park a drag on the viewport edge to keep selecting while it scrolls."
        ]
    in
    let scrollbar =
      Bonsai_term_scroller.Scrollbar.Style.vertical_bar
        ~track_attrs:[ Attr.fg (color ~flavor Overlay0) ]
        ~thumb_attrs:[ Attr.fg (color ~flavor Mauve); Attr.bold ]
        ~scroll_position
        ~height:scroller_height
        ()
    in
    let status =
      match selected_text with
      | None ->
        View.text
          ~attrs:[ Attr.italic; Attr.fg (color ~flavor Overlay2) ]
          "  Selection: nothing selected"
      | Some selection ->
        let preview = String.substr_replace_all selection ~pattern:"\n" ~with_:" / " in
        View.text
          ~attrs:[ Attr.fg (color ~flavor Green) ]
          [%string "  Selection: %{preview}"]
    in
    let help =
      View.text
        ~attrs:[ Attr.fg (color ~flavor Subtext0) ]
        "  j/k scroll  d/u half-page  g/G top/bottom  right-click or Ctrl-C copy  q exit"
    in
    let selectable_text_box =
      Bonsai_term_border_box.view
        ~line_type:Bonsai_term_border_box.Line_type.Round_corners
        ~left_padding:box_padding
        ~right_padding:box_padding
        ~top_padding:box_padding
        ~bottom_padding:box_padding
        ~attrs:[ Attr.fg (color ~flavor Mauve) ]
        (View.hcat [ scrolled_content; scrollbar ])
    in
    let foreground =
      View.vcat
        [ header
        ; View.center
            ~within:{ height = View.height selectable_text_box; width }
            selectable_text_box
        ; status
        ; help
        ]
    in
    let background =
      View.rectangle ~width ~height ~attrs:[ Attr.bg (color ~flavor Crust) ] ()
    in
    View.with_colors
      ~fill_backdrop:true
      ~fg:(color ~flavor Text)
      ~bg:(color ~flavor Crust)
      (View.zcat [ foreground; background ])
  in
  let auto_scroll =
    let%arr inject
    and { Dimensions.height; width } = scroller_dimensions in
    let viewport_left = box_border_width + box_padding in
    let viewport_top = header_height + box_border_width + box_padding in
    { Bonsai_term_selectable_text.Auto_scroll.region_at =
        (fun { Position.x; y } ->
          if height <= 0 || x < viewport_left || x >= viewport_left + width
          then None
          else if y = viewport_top
          then Some Scroll_direction.Up
          else if y = viewport_top + height - 1
          then Some Scroll_direction.Down
          else None)
    ; scroll =
        (function
          | Scroll_direction.Up -> inject Bonsai_term_scroller.Action.Up
          | Down -> inject Bonsai_term_scroller.Action.Down)
    }
  in
  let fallback_handler =
    let%arr less_keybindings_handler in
    fun (event : Event.t) ->
      match event with
      | Key_press { key = ASCII ('q' | 'Q'); mods = [] } -> exit ()
      | Key_press _ | Mouse _ | Paste _ ->
        let%bind.Effect (_ : Captured_or_ignored.t) = less_keybindings_handler event in
        Effect.return ()
  in
  let handler =
    Bonsai_term_selectable_text.handler
      ~auto_scroll
      t
      ~view
      ~handler:fallback_handler
      graph
  in
  let handler =
    let%arr handler in
    fun event -> Captured_or_ignored.capture (handler event)
  in
  ~view, ~handler
;;

let app ~dimensions graph =
  app_with_exit ~exit:(fun () -> Effect.Ignore) ~dimensions graph
;;

let command =
  Command.async_or_error
    ~summary:{|Selectable text demo with multi-click selection and scrolling|}
    (let%map_open.Command () = return () in
     fun () ->
       Bonsai_term_devtools_kernel.start_with_exit (fun ~exit ~dimensions graph ->
         app_with_exit ~exit:(fun () -> exit ()) ~dimensions graph))
;;
