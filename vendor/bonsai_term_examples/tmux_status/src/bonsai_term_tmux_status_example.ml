open! Core
open! Async
open Bonsai_term
open Bonsai.Let_syntax

module Status = struct
  type t =
    | Working
    | Idle
    | Needs_input
  [@@deriving equal, sexp_of]
end

let app ~exit ~dimensions:_ (local_ graph) =
  let status, set_status = Bonsai.state Status.Working graph in
  let working_attrs =
    [ Attr.bg (Attr.Color.rgb ~r:137 ~g:180 ~b:250)
    ; Attr.fg (Attr.Color.rgb ~r:17 ~g:17 ~b:27)
    ; Attr.bold
    ]
  in
  let spinner =
    Bonsai_term_spinner.component ~attrs:(Bonsai.return working_attrs) graph
  in
  let status_view =
    let%arr status and spinner in
    match status with
    | Working ->
      View.hcat
        [ View.text ~attrs:working_attrs " "
        ; spinner
        ; View.text ~attrs:working_attrs " WORKING... "
        ; View.text " compiling the demo"
        ]
    | Idle ->
      View.text ~attrs:[ Attr.fg (Attr.Color.rgb ~r:108 ~g:112 ~b:134); Attr.bold ] "IDLE"
    | Needs_input ->
      View.text
        ~attrs:
          [ Attr.bg (Attr.Color.rgb ~r:250 ~g:179 ~b:135)
          ; Attr.fg (Attr.Color.rgb ~r:17 ~g:17 ~b:27)
          ; Attr.bold
          ]
        " NEEDS INPUT "
  in
  (* $MDX part-begin=component *)
  Bonsai_term_tmux_status.component
    ~title:(Bonsai.return (Some "tmux status demo"))
    ~status:(status_view >>| Option.some)
    graph;
  (* $MDX part-end *)
  let view =
    let%arr status and status_view in
    View.vcat
      [ View.text ~attrs:[ Attr.bold ] "Bonsai Term tmux status demo"
      ; View.text ""
      ; View.text
          "Run this app inside tmux, then open a tree with <prefix> s or <prefix> w."
      ; View.text "The default tmux prefix is Ctrl-b."
      ; View.text ""
      ; View.text "Change status with w: working, i: idle, or a: needs input; q quits."
      ; View.text ""
      ; View.hcat [ View.text "Published status: "; status_view ]
      ; View.text
          [%string "Current state: %{Sexp.to_string_hum ([%sexp_of: Status.t] status)}"]
      ]
  in
  let handler =
    let%arr set_status in
    function
    | Event.Key_press { key = ASCII 'w'; mods = [] } -> set_status Working
    | Event.Key_press { key = ASCII 'i'; mods = [] } -> set_status Idle
    | Event.Key_press { key = ASCII 'a'; mods = [] } -> set_status Needs_input
    | Event.Key_press { key = ASCII 'q'; mods = [] } -> exit ()
    | _ -> Effect.Ignore
  in
  ~view, ~handler
;;

let command =
  Command.async_or_error
    ~summary:"Demonstrate application-defined tmux status views"
    (let%map_open.Command () = return () in
     fun () -> Bonsai_term.start_with_exit app)
;;
