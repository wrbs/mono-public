open! Core
open! Bonsai_web
module Colors = Skyline_tokens_v2.Colors
module Font = Skyline_tokens_v2.Font

module Style =
  [%css
  stylesheet
    {|
      /* Enough of a reset that styles from the app behind us don't bleed in. Every rule
         below this one is more specific by virtue of coming later. */
      .container * {
        box-sizing: border-box;
        margin: 0;
        padding: 0;
        border: 0;
        background: none;
        color: inherit;
        font: inherit;
        letter-spacing: normal;
        text-decoration: none;
        text-transform: none;
      }

      .container {
        position: fixed;
        top: auto;
        right: 0;
        bottom: 0;
        left: 0;
        display: flex;
        flex-direction: column;
        width: auto;
        /* Take up most of the viewport. */
        height: 80vh;
        margin: 0;
        padding: 0;
        overflow: hidden;
        border: none;
        border-top: 2px solid #{Colors.Border.danger#Css_gen.Color};
        background-color: #{Colors.Background.one#Css_gen.Color};
        box-shadow: 0 -4px 24px #{Colors.Shadow.default#Css_gen.Color};
        color: #{Colors.Text.default#Css_gen.Color};
        font-family: #{Font.Family.sans#Font.Family};
        font-size: #{Font.size_sm#Css_gen.Length};
        line-height: #{Font.line_height_sm#Css_gen.Length};

        &::backdrop {
          background-color: rgba(0, 0, 0, 0.4);
        }
      }

      /* Minimized: collapse to just the header, tucked into the bottom-right corner. */
      .container:has(.minimize_toggle:checked) {
        right: 16px;
        left: auto;
        width: max-content;
        max-width: calc(100vw - 32px);
        height: auto;
        min-height: 0;
        border: 2px solid #{Colors.Border.danger#Css_gen.Color};
        border-bottom: none;
        border-radius: 8px 8px 0 0;

        &::backdrop {
          background-color: transparent;
        }
      }

      .container:has(.minimize_toggle:checked) .body {
        display: none;
      }

      .container:has(.minimize_toggle:checked) .header {
        border-bottom: none;
      }

      .header {
        display: flex;
        flex: none;
        align-items: center;
        gap: 8px;
        padding: 8px 12px;
        border-bottom: 1px solid #{Colors.Border.default#Css_gen.Color};
        background-color: #{Colors.Background.soft_danger#Css_gen.Color};
        color: #{Colors.Text.danger#Css_gen.Color};
      }

      .title {
        font-weight: #{Font.Weight.bold#Font.Weight};
      }

      .header_spacer {
        flex: 1 1 auto;
        min-width: 24px;
      }

      .minimize {
        display: inline-flex;
        flex: none;
        align-items: center;
        justify-content: center;
        width: 24px;
        height: 24px;
        border-radius: 4px;
        cursor: pointer;
      }

      .minimize:hover {
        background-color: #{Colors.Background.danger_ghost_hover#Css_gen.Color};
      }

      .minimize:active {
        background-color: #{Colors.Background.danger_ghost_active#Css_gen.Color};
      }

      .minimize:focus-within {
        outline: 2px solid #{Colors.Outline.danger_focus_visible#Css_gen.Color};
        outline-offset: 1px;
      }

      /* Sits next to the minimize chevron, but deliberately quieter. */
      .dismiss {
        display: inline-flex;
        flex: none;
        align-items: center;
        justify-content: center;
        width: 24px;
        height: 24px;
        border-radius: 4px;
        opacity: 0.5;
        color: #{Colors.Text.secondary#Css_gen.Color};
        cursor: pointer;
      }

      .dismiss:hover {
        opacity: 1;
      }

      .dismiss:focus-within {
        outline: 2px solid #{Colors.Outline.default_focus_visible#Css_gen.Color};
        outline-offset: 1px;
        opacity: 1;
      }

      .icon {
        display: block;
        flex: none;
        width: 16px;
        height: 16px;
        /* Some Lucide icons are clipped by a pixel without this. */
        overflow: visible;
      }

      /* Point the chevron in the direction the panel is about to move. */
      .container:has(.minimize_toggle:checked) .minimize_icon,
      .container:not(:has(.minimize_toggle:checked)) .restore_icon {
        display: none;
      }

      .body {
        display: flex;
        flex: 1 1 auto;
        flex-direction: column;
        gap: 12px;
        padding: 12px;
        overflow: auto;
      }

      .message {
        font-weight: #{Font.Weight.semibold#Font.Weight};
        white-space: pre-wrap;
      }

      .stack_trace {
        padding: 8px 12px;
        overflow: auto;
        border: 1px solid #{Colors.Border.default#Css_gen.Color};
        border-radius: 4px;
        background-color: #{Colors.Background.code#Css_gen.Color};
        font-family: #{Font.Family.monospace#Font.Family};
        font-size: #{Font.size_xs#Css_gen.Length};
        line-height: #{Font.line_height_xs#Css_gen.Length};
        white-space: pre-wrap;
      }

      .footer {
        display: flex;
        flex-direction: column;
        gap: 4px;
        color: #{Colors.Text.secondary#Css_gen.Color};
        font-size: #{Font.size_xs#Css_gen.Length};
        line-height: #{Font.line_height_xs#Css_gen.Length};
      }
      /* For a hidden, but still focusable, checkbox. */
      .toggle {
        position: absolute;
        width: 1px;
        height: 1px;
        margin: -1px;
        overflow: hidden;
        clip-path: inset(50%);
        white-space: nowrap;
      }
    |}]

(* Lucide icons, with their paths inlined rather than depending on [Lucide]. *)
module Icon = struct
  let view ~attr ~path =
    Vdom.Node.inner_html_svg
      ~tag:"svg"
      ~attrs:
        [ attr
        ; Vdom.Attr.create "viewBox" "0 0 24 24"
        ; Vdom.Attr.create "fill" "none"
        ; Vdom.Attr.create "stroke" "currentColor"
        ; Vdom.Attr.create "stroke-width" "2"
        ; Vdom.Attr.create "stroke-linecap" "round"
        ; Vdom.Attr.create "stroke-linejoin" "round"
        ]
      ~this_html_is_sanitized_and_is_totally_safe_trust_me:path
      ()
  ;;

  (* [Lucide.circle_x] *)
  let circle_x =
    view
      ~path:
        {|<circle cx="12" cy="12" r="10" /> <line x1="12" x2="12" y1="8" y2="12" /> <line x1="12" x2="12.01" y1="16" y2="16" />|}
  ;;

  (* [Lucide.chevron_down] *)
  let chevron_down = view ~path:{|<path d="m6 9 6 6 6-6" />|}

  (* [Lucide.chevron_up] *)
  let chevron_up = view ~path:{|<path d="m18 15-6-6-6 6" />|}

  (* [Lucide.x] *)
  let x = view ~path:{|<path d="M18 6 6 18" /> <path d="m6 6 12 12" />|}
end

let stack_trace (exn : Exn.t) =
  Js_of_ocaml.Js_error.of_exn exn
  |> Option.bind ~f:(fun error ->
    Js_of_ocaml.Js_error.stack error
    |> Option.map ~f:String.strip
    |> Option.filter ~f:(Fn.non String.is_empty))
;;

let dismiss_effect ~id _event =
  Effect.of_sync_fun
    (fun () ->
      match Js_of_ocaml.Dom_html.getElementById_opt id with
      | None -> ()
      | Some error_page ->
        let error_page = Browser_extra.Coercion.of_jsoo_html_element error_page in
        error_page##remove)
    ()
;;

let view ~id (exn : Exn.t) =
  let error_message =
    match exn with
    | Failure message -> message
    | exn -> Exn.to_string exn
  in
  let stack_trace = stack_trace exn in
  let stack_trace_view =
    let%map.Option stack_trace in
    {%html|<pre %{Style.stack_trace}>#{stack_trace}</pre>|}
  in
  {%html|
    <!-- [tabindex] so we don't fight with Focus_stealer. -->
    <div
      %{Vdom.Attr.id id}
      %{Style.container}
      %{Vdom.Attr.tabindex (-1)}
      role="alert"
    >
      <div %{Style.header}>
        %{Icon.circle_x ~attr:Style.icon}
        <span %{Style.title}>Uncaught exception</span>
        <span %{Style.header_spacer}></span>
        <label %{Style.dismiss} title="Dismiss">
          <input
            type="checkbox"
            on_click=%{dismiss_effect ~id}
            %{Vdom.Attr.create "aria-label" "Dismiss the error panel"}
            %{Style.toggle}
          />
          %{Icon.x ~attr:Style.icon}
        </label>
        <label %{Style.minimize} title="Minimize">
          <input
            type="checkbox"
            %{Vdom.Attr.create "aria-label" "Minimize the error panel"}
            %{Style.toggle}
            %{Style.minimize_toggle}
          />
          %{Icon.chevron_down ~attr:(Vdom.Attr.many [ Style.icon; Style.minimize_icon ])}
          %{Icon.chevron_up ~attr:(Vdom.Attr.many [ Style.icon; Style.restore_icon ])}
        </label>
      </div>
      <div %{Style.body}>
        <span %{Style.message}>#{error_message}</span>
        ?{stack_trace_view}
        <div %{Style.footer}>
          <span>
            App crashed with a fatal error. The data on the page is stale and may not be
            updating live. Please report this to the app owners.
          </span>
          <span>#{String.concat ~sep:" " Version_util_compat.version_list}</span>
        </div>
      </div>
    </div>
  |}
;;
