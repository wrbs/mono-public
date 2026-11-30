# Dynamic Scope

`Bonsai.Dynamic_scope` allows you to pass some `Bonsai.t` to an entire
subgraph of your Bonsai app without explicitly threading it through.
This is similar to [React's
Context](https://react.dev/learn/passing-data-deeply-with-context). Some
usecases are:

-   Keyboard shortcuts
-   Getting / setting the current [Url.t](/docs/how_to/url_var.md)
-   Accumulating errors / notifications somewhere central in your UI
-   Theming

## Reading `Dynamic_scope.t`s

For instance, we might want to configure a theme for a whole app. The
demo below has three components, each of which looks up the theme and
uses it to pick their styles. Because we're using a dynamic scope, the
theme value does not need to be threaded as a parameter. If there's no
theme set, we use the fallback value of `Dark`.

``` ocaml
let theme =
  Bonsai.Dynamic_scope.create ~name:"theme" ~fallback:Theme.Dark ()
;;

module Title_bar = struct
  let component (local_ graph) =
    let%arr theme = Bonsai.Dynamic_scope.lookup theme graph in
    {%html|
     <div %{Theme.title_bar theme}>
       <span %{Theme.dot theme}></span>
       Garden
     </div>
    |}
  ;;
end

module Body = struct
  let component (local_ graph) =
    let%arr theme = Bonsai.Dynamic_scope.lookup theme graph in
    {%html|
     <div %{Theme.body theme}>
       <span>
         This component gets its theme from the fallback value of a dynamic
         scope
       </span>
     </div>
    |}
  ;;
end

module Status_bar = struct
  let component (local_ graph) =
    let%arr theme = Bonsai.Dynamic_scope.lookup theme graph in
    {%html|
     <div %{Theme.status_bar theme}>
       <span>v1.0.0</span>
     </div>
    |}
  ;;
end

let app (local_ graph) =
  let%arr title = Title_bar.component graph
  and body = Body.component graph
  and status = Status_bar.component graph
  and theme = Bonsai.Dynamic_scope.lookup theme graph in
  {%html|
   <div %{Theme.frame theme}>
     %{title} %{body} %{status}
   </div>
  |}
;;
```

## Setting `Dynamic_scope.t`s

We can provide a value for a `Dynamic_scope.t` using the `set` function.
The value can be a `Bonsai.t` itself, which other `Bonsai.t` values can
depend on. Click the toggle below and watch the entire mini-app toggle
its theme:

``` ocaml
let app (local_ graph) =
  let current, set_current = Bonsai.state Theme.Light graph in
  let themed =
    Bonsai.Dynamic_scope.set theme current ~inside:Mini_app.component graph
  in
  let%arr current and set_current and themed in
  {%html|
   <div
     css="
       display: flex;
       flex-direction: column;
       gap: 10px;
     "
   >
     <button
       %{toggle_style}
       on_click=%{fun _ -> set_current (Theme.flip current)}
     >
       Toggle theme
     </button>
     %{themed}
   </div>
  |}
;;
```

## Reverting with `set'`

`set'` is like `set`, but the body receives a `revert` function. Any
Bonsai components wrapped in `revert` will ignore the surrounding `set`
and fall back to the next enclosing scope (or if there is none, the
`fallback` value). This is useful for opting out of a dynamic scope
value, such as a status bar or debug overlay that always uses a fixed
style despite the app's theme.

In the layout below the **outer shell** is rendered outside any `set'`,
so it picks up the `Dark` fallback. Inside it, `set' theme Light` flips
the inner mini-app to `Light`. And within that, the status bar is
wrapped in `revert`, so it opts back out and matches the outer shell:

``` ocaml
let app (local_ graph) =
  let inner_card =
    Bonsai.Dynamic_scope.set'
      theme
      (Bonsai.return Theme.Light)
      ~f:(fun { revert } (local_ graph) ->
        let%arr title = Title_bar.component graph
        and body = Body.component graph
        and status = revert Status_bar.component graph
        and theme = Bonsai.Dynamic_scope.lookup theme graph in
        {%html|
         <div %{Theme.frame theme}>
           %{title} %{body} %{status}
         </div>
        |})
      graph
  in
  let%arr theme = Bonsai.Dynamic_scope.lookup theme graph
  and inner_card in
  {%html|
   <div %{Theme.shell theme}>
     <div %{Theme.shell_label theme}>Outer shell · fallback</div>
     %{inner_card}
     <div %{Theme.shell_footnote}>
       The shell, plus the status bar inside, render Dark.
     </div>
   </div>
  |}
;;
```

## Downsides of Dynamic Scope

Dynamic Scope is powerful, but it can make your code more difficult to
reason about, because the values of your variables depend on where your
component is *called*, not where it is *defined*.

