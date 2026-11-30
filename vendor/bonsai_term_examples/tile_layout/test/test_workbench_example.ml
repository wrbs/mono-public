open! Core
open Bonsai_term
open Event

let key ?(mods = []) key = Event.Key_press { key; mods }
let mouse kind ~x ~y = Event.Mouse { kind; position = { x; y }; mods = [] }

let send handle event =
  Bonsai_term_test.send_event handle event;
  Bonsai_test.Handle.recompute_view handle
;;

let app ~dimensions graph =
  let ~view, ~handler =
    Bonsai_term_tile_layout_example.Workbench_example.app ~dimensions graph
  in
  let handler =
    let%arr.Bonsai handler in
    fun event -> Bonsai.Effect.ignore_m (handler event)
  in
  ~view, ~handler
;;

let create_handle () =
  Bonsai_term_test.create_handle ~initial_dimensions:{ width = 90; height = 14 } app
;;

let%expect_test "the counter starts focused and receives keys" =
  let handle = create_handle () in
  Bonsai_test.Handle.show handle;
  send handle (key (ASCII '+'));
  send handle (key (ASCII '+'));
  Bonsai_test.Handle.show handle;
  [%expect
    {|
    ┌──────────────────────────────────────────────────────────────────────────────────────────┐
    │ Workbench focused:counter  Tab cycle  p toggle inspe│╭  Inspector  ───────────────────╮  │
    │─────────────────────────────────────────────────────┤│ Click to log local positions.  │  │
    │┏  Counter  ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓     ││ x clear   p hide (keeps state) │  │
    │┃ count: 0                                     ┃     ││ size: 36x14                    │  │
    │┃ + / -  change    0  reset                    ┃     ││                                │  │
    │┃                                              ┃     ││ (no clicks yet)                │  │
    │┃ size: 53x12                                  ┃     │╰────────────────────────────────╯  │
    │┃                                              ┃     │                                    │
    │┃ Keys the focused inspector ignores fall back ┃     │                                    │
    │┃ to this counter, so + / - always work.       ┃     │                                    │
    │┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    └──────────────────────────────────────────────────────────────────────────────────────────┘

    ┌──────────────────────────────────────────────────────────────────────────────────────────┐
    │ Workbench focused:counter  Tab cycle  p toggle inspe│╭  Inspector  ───────────────────╮  │
    │─────────────────────────────────────────────────────┤│ Click to log local positions.  │  │
    │┏  Counter  ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓     ││ x clear   p hide (keeps state) │  │
    │┃ count: 2                                     ┃     ││ size: 36x14                    │  │
    │┃ + / -  change    0  reset                    ┃     ││                                │  │
    │┃                                              ┃     ││ (no clicks yet)                │  │
    │┃ size: 53x12                                  ┃     │╰────────────────────────────────╯  │
    │┃                                              ┃     │                                    │
    │┃ Keys the focused inspector ignores fall back ┃     │                                    │
    │┃ to this counter, so + / - always work.       ┃     │                                    │
    │┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    └──────────────────────────────────────────────────────────────────────────────────────────┘
    |}]
;;

let%expect_test "tab skips the non-focusable header, and keys the inspector ignores fall \
                 back to the counter"
  =
  let handle = create_handle () in
  send handle (key Tab);
  (* The inspector doesn't handle [+], so it falls back to the counter. *)
  send handle (key (ASCII '+'));
  Bonsai_test.Handle.show handle;
  (* Tab again wraps around to the counter without stopping on the header. *)
  send handle (key Tab);
  Bonsai_test.Handle.show handle;
  [%expect
    {|
    ┌──────────────────────────────────────────────────────────────────────────────────────────┐
    │ Workbench focused:inspector  Tab cycle  p toggle ins│┏  Inspector  ━━━━━━━━━━━━━━━━━━━┓  │
    │─────────────────────────────────────────────────────┤┃ Click to log local positions.  ┃  │
    │╭  Counter  ───────────────────────────────────╮     │┃ x clear   p hide (keeps state) ┃  │
    ││ count: 1                                     │     │┃ size: 36x14                    ┃  │
    ││ + / -  change    0  reset                    │     │┃                                ┃  │
    ││                                              │     │┃ (no clicks yet)                ┃  │
    ││ size: 53x12                                  │     │┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛  │
    ││                                              │     │                                    │
    ││ Keys the focused inspector ignores fall back │     │                                    │
    ││ to this counter, so + / - always work.       │     │                                    │
    │╰──────────────────────────────────────────────╯     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    └──────────────────────────────────────────────────────────────────────────────────────────┘

    ┌──────────────────────────────────────────────────────────────────────────────────────────┐
    │ Workbench focused:counter  Tab cycle  p toggle inspe│╭  Inspector  ───────────────────╮  │
    │─────────────────────────────────────────────────────┤│ Click to log local positions.  │  │
    │┏  Counter  ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓     ││ x clear   p hide (keeps state) │  │
    │┃ count: 1                                     ┃     ││ size: 36x14                    │  │
    │┃ + / -  change    0  reset                    ┃     ││                                │  │
    │┃                                              ┃     ││ (no clicks yet)                │  │
    │┃ size: 53x12                                  ┃     │╰────────────────────────────────╯  │
    │┃                                              ┃     │                                    │
    │┃ Keys the focused inspector ignores fall back ┃     │                                    │
    │┃ to this counter, so + / - always work.       ┃     │                                    │
    │┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    └──────────────────────────────────────────────────────────────────────────────────────────┘
    |}]
;;

let%expect_test "hiding the inspector with [p] preserves its state" =
  let handle = create_handle () in
  (* Click inside the inspector: it logs the click in tile-local coordinates. *)
  send handle (mouse Left ~x:60 ~y:5);
  Bonsai_test.Handle.show handle;
  (* [p] hides the inspector (the root becomes the header/counter column) and refocuses
     the counter. *)
  send handle (key (ASCII 'p'));
  Bonsai_test.Handle.show handle;
  (* [p] shows it again with its click log intact. *)
  send handle (key (ASCII 'p'));
  Bonsai_test.Handle.show handle;
  [%expect
    {|
    ┌──────────────────────────────────────────────────────────────────────────────────────────┐
    │ Workbench focused:inspector  Tab cycle  p toggle ins│┏  Inspector  ━━━━━━━━━━━━━━━━━━━┓  │
    │─────────────────────────────────────────────────────┤┃ Click to log local positions.  ┃  │
    │╭  Counter  ───────────────────────────────────╮     │┃ x clear   p hide (keeps state) ┃  │
    ││ count: 0                                     │     │┃ size: 36x14                    ┃  │
    ││ + / -  change    0  reset                    │     │┃                                ┃  │
    ││                                              │     │┃ click at 6,5                   ┃  │
    ││ size: 53x12                                  │     │┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛  │
    ││                                              │     │                                    │
    ││ Keys the focused inspector ignores fall back │     │                                    │
    ││ to this counter, so + / - always work.       │     │                                    │
    │╰──────────────────────────────────────────────╯     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    └──────────────────────────────────────────────────────────────────────────────────────────┘

    ┌──────────────────────────────────────────────────────────────────────────────────────────┐
    │ Workbench focused:counter  Tab cycle  p toggle inspector  Esc focus counter              │
    │──────────────────────────────────────────────────────────────────────────────────────────│
    │┏  Counter  ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓                                          │
    │┃ count: 0                                     ┃                                          │
    │┃ + / -  change    0  reset                    ┃                                          │
    │┃                                              ┃                                          │
    │┃ size: 90x12                                  ┃                                          │
    │┃                                              ┃                                          │
    │┃ Keys the focused inspector ignores fall back ┃                                          │
    │┃ to this counter, so + / - always work.       ┃                                          │
    │┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛                                          │
    │                                                                                          │
    │                                                                                          │
    │                                                                                          │
    └──────────────────────────────────────────────────────────────────────────────────────────┘

    ┌──────────────────────────────────────────────────────────────────────────────────────────┐
    │ Workbench focused:counter  Tab cycle  p toggle inspe│╭  Inspector  ───────────────────╮  │
    │─────────────────────────────────────────────────────┤│ Click to log local positions.  │  │
    │┏  Counter  ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓     ││ x clear   p hide (keeps state) │  │
    │┃ count: 0                                     ┃     ││ size: 36x14                    │  │
    │┃ + / -  change    0  reset                    ┃     ││                                │  │
    │┃                                              ┃     ││ click at 6,5                   │  │
    │┃ size: 53x12                                  ┃     │╰────────────────────────────────╯  │
    │┃                                              ┃     │                                    │
    │┃ Keys the focused inspector ignores fall back ┃     │                                    │
    │┃ to this counter, so + / - always work.       ┃     │                                    │
    │┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    └──────────────────────────────────────────────────────────────────────────────────────────┘
    |}]
;;

let%expect_test "the divider next to the non-resizable header cannot be dragged, but the \
                 inspector divider can"
  =
  let handle = create_handle () in
  (* Try to drag the horizontal divider below the header. *)
  send handle (mouse Left ~x:10 ~y:1);
  send handle (mouse Drag ~x:10 ~y:4);
  send handle (mouse Release ~x:10 ~y:4);
  Bonsai_test.Handle.show handle;
  (* Drag the vertical divider between the counter column and the inspector. *)
  send handle (mouse Left ~x:53 ~y:6);
  send handle (mouse Drag ~x:43 ~y:6);
  send handle (mouse Release ~x:43 ~y:6);
  Bonsai_test.Handle.show handle;
  [%expect
    {|
    ┌──────────────────────────────────────────────────────────────────────────────────────────┐
    │ Workbench focused:counter  Tab cycle  p toggle inspe│╭  Inspector  ───────────────────╮  │
    │─────────────────────────────────────────────────────┤│ Click to log local positions.  │  │
    │┏  Counter  ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓     ││ x clear   p hide (keeps state) │  │
    │┃ count: 0                                     ┃     ││ size: 36x14                    │  │
    │┃ + / -  change    0  reset                    ┃     ││                                │  │
    │┃                                              ┃     ││ (no clicks yet)                │  │
    │┃ size: 53x12                                  ┃     │╰────────────────────────────────╯  │
    │┃                                              ┃     │                                    │
    │┃ Keys the focused inspector ignores fall back ┃     │                                    │
    │┃ to this counter, so + / - always work.       ┃     │                                    │
    │┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    │                                                     │                                    │
    └──────────────────────────────────────────────────────────────────────────────────────────┘

    ┌──────────────────────────────────────────────────────────────────────────────────────────┐
    │ Workbench focused:counter  Tab cycle  p to│╭  Inspector  ───────────────────╮            │
    │───────────────────────────────────────────┤│ Click to log local positions.  │            │
    │┏  Counter  ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━││ x clear   p hide (keeps state) │            │
    │┃ count: 0                                 ││ size: 46x14                    │            │
    │┃ + / -  change    0  reset                ││                                │            │
    │┃                                          ││ (no clicks yet)                │            │
    │┃ size: 43x12                              │╰────────────────────────────────╯            │
    │┃                                          │                                              │
    │┃ Keys the focused inspector ignores fall b│                                              │
    │┃ to this counter, so + / - always work.   │                                              │
    │┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━│                                              │
    │                                           │                                              │
    │                                           │                                              │
    │                                           │                                              │
    └──────────────────────────────────────────────────────────────────────────────────────────┘
    |}]
;;
