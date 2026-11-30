# Structuring Bonsai code

## How do I implement routing in Bonsai?

Routing in Bonsai is implemented on the client-side, that is, your
**frontend** code is responsible for rendering different page content
depending on your URL. This is in contrast to server-side routing, where
the **server** sends different page content based on your URL.

To implement routing, create a single `Url_var.t` at your Bonsai
application's entrypoint that is then passed throughout your
application. The `Url_var` can access your page's URL and modify it just
like any piece of state in Bonsai (i.e. you can set and get the URL).
When creating the `Url_var.t`, you'll pass in a `parse_exn` (url →
`Route.t`) function and an `unparse` (`Route.t` → url) function where
`Route.t` is a type that you define. Your OCaml code can pattern match
on the `Route.t` to conditionally render Bonsai nodes. Typically this
type is an OCaml variant for the different routes, tuples for url
segments, and records for query parameters.

For instance, if we had a simple app with a home route, a route for blog
posts with the id, and a route for search results, we'd have a variant
like this:

``` ocaml
module Route = struct
  type t =
    | Homepage [@index]
    | Post of int
    | Search of { query : string }
end
```

Usually we implement the parsing/unparsing functions with the
[`Uri_parsing`](/docs/how_to/uri_parsing.md) library. The Uri_parsing
library can either be called manually, or a URI parser can be derived
from a type definition using
[`ppx_uri_parsing`](/docs/how_to/uri_parsing.md). We recommend deriving
when possible, since it reduces the amount of code needed.

Here's an example of `Uri_parsing` in action, but with the `Url_var`
part mocked out to avoid changing this page's URL.

``` ocaml
open Uri_parsing

module Route = struct
  type t =
    | Homepage [@index]
    | Post of int
    | Search of { query : string }
  [@@deriving typed_variants, sexp, equal, uri_parsing]
end

module Navigation_buttons = struct
  let component ~set_uri () =
    let%arr set_uri in
    {%html|
     <div
       css="
         display: flex;
         gap: 8px;
         margin-bottom: 16px;
         flex-wrap: wrap;
       "
     >
       <button on_click_js_of_ocaml=%{fun _ -> set_uri Route.Homepage}>
         Go Home
       </button>
       <button on_click_js_of_ocaml=%{fun _ -> set_uri (Post 42)}>
         View Post 42
       </button>
       <button on_click_js_of_ocaml=%{fun _ -> set_uri (Post 123)}>
         View Post 123
       </button>
       <button
         on_click_js_of_ocaml=%{fun _ ->
           set_uri (Search { query = "bonsai" })}
       >
         Search "bonsai"
       </button>
       <button
         on_click_js_of_ocaml=%{fun _ ->
           set_uri (Search { query = "routing" })}
       >
         Search "routing"
       </button>
     </div>
    |}
  ;;
end

let component (local_ graph) =
  let current_route, set_uri = Url_helper.create (module Route) graph in
  let page_content =
    match%sub current_route with
    | Route.Homepage -> Bonsai.return Home_page.view
    | Post post_id ->
      let%arr post_id in
      Post_page.view ~post_id
    | Search { query } ->
      let%arr query in
      Search_page.view ~query
  in
  let string_of_route = unstage (Parser.to_string Route.parser) in
  let%arr current_url_display =
    Url_display.component ~current_route ~string_of_route ()
  and nav_buttons = Navigation_buttons.component ~set_uri ()
  and page_content in
  {%html|
   <div css="max-width: 600px">
     <h3 css="margin-top: 0">URL-Based Routing Demo</h3>
     %{current_url_display} %{nav_buttons} %{page_content}
   </div>
  |}
;;
```

Since this app is a demo, we're using a custom `Url_helper` to avoid
actually changing the page's URL state. In practice, you'd typically
construct a `Url_var.t` using the
[`Url_var.Typed.make`](/docs/how_to/url_var.md) function.

## When should I use `'a Bonsai.t * 'b Bonsai.t` vs `('a * 'b) Bonsai.t`?

If a component computes several values that callers will use separately,
we generally recommend returning a tuple or record of separate
`Bonsai.t` values rather than one `Bonsai.t` containing a tuple or
record. This usually results in a graph structure that matches how the
values are used, i.e. callers do not need to split apart a combined
value just to depend on one field.

However some Bonsai APIs like `match%sub` or `Bonsai.assoc` require
returning a single `Bonsai.t`. In those cases, we recommend combining
the `Bonsai.t` values at the boundary, then splitting them after the
`match%sub` using `let%sub`:

``` ocaml
let page =
  match%sub route with
  | Dashboard ->
    let title, body = Dashboard.component graph in
    let%arr title and body in
    title, body
  | Settings ->
    let title, body = Settings.component graph in
    let%arr title and body in
    title, body
in
let%sub title, body = page in
...
```

## How much should I split computations into separate `Bonsai.t`s?

When writing Bonsai code, you often have a choice between breaking up a
computation into a bunch of small `let%arr` blocks that compute
intermediate values, versus computing everything all at once in a single
`let%arr` block.

For example, you could write:

``` ocaml
let trimmed_query =
  let%arr query in
  String.strip query
in
let normalized_query =
  let%arr trimmed_query in
  String.lowercase trimmed_query
in
let visible_rows =
  let%arr rows and normalized_query in
  filter_rows rows ~query:normalized_query
in
let row_count =
  let%arr visible_rows in
  List.length visible_rows
in
let%arr normalized_query and visible_rows and row_count in
Search_results.view ~query:normalized_query ~rows:visible_rows ~row_count
```

Or you could write:

``` ocaml
let%arr query and rows in
let query = query |> String.strip |> String.lowercase in
let visible_rows = filter_rows rows ~query in
let row_count = List.length visible_rows in
Search_results.view ~query ~rows:visible_rows ~row_count
```

Neither shape is necessarily better. The first example can be better
when an intermediate value is expensive to compute or recomputes more
frequently than other values, since a more granular graph can use
[incremental
cutoffs](/docs/guide/bonsais_lifecycle.md#what-are-incremental-cutoffs)
to avoid recomputing unrelated work when only some inputs change.
However, each node in the graph adds some amount of overhead, both in
memory and in runtime when recomputing values.

We recommend optimizing for legibility first, and only reworking the
graph as performance becomes a concern. Any reworking should be done
with benchmarking to validate that the changes actually improve
performance.

## What are the differences between views and components?

We recommend splitting your code into two categories:

-   **Views** contain only pure presentation logic. They take in
    ordinary, non-`Bonsai.t` values, return a `Vdom.Node.t`, and do not
    use `Bonsai.t`, `graph`, or `let%arr`.
-   **Components** build the Bonsai computation graph. They may take
    `Bonsai.t` inputs or `graph`, and return a `Bonsai.t`. Typically
    they will not contain any presentation logic like `ppx_html` or
    `ppx_css`, but will call a view instead.

Limiting the presentation logic to views makes it easy to inspect and
test them independently. It also keeps components focused on the
incremental and stateful parts of the application.

> Confusingly, the combined group of both views and components is called
> "UI components". We recommend always specifying "**UI** components"
> when referring to the superset of views and components.

**Rules**:

-   A component needs to be `let%arr`'d to be used. Views don't need to
    be `let%arr`'d.
-   If it has `let%arr`, returns a `Bonsai.t` or takes in `graph`, it's
    a component
-   If it returns a `Vdom.Node.t` (not wrapped in `Bonsai.t`), it's a
    view
-   Views can only call other views. Components can call both views and
    components

Modules should export a `view` or a `component` function for views and
components respectively. Modules can export both in cases where a UI
component can be declared as both a view or as a component.

> **Exercise:** Look at the example below. Which are components and
> which are views?

``` ocaml
module Increment_button = struct
  let view ~increment () =
    {%html|
     <button
       on_click_js_of_ocaml=%{fun _ -> increment}
       %{increment_button_style}
     >
       #{" + "}
     </button>
    |}
  ;;
end

module Counter = struct
  let view ~count ~increment () =
    {%html|
     <div %{counter_container_style}>
       <Increment_button.view ~increment />
       <div %{count_style}>
         #{" Count: "}
         <span %{count_number_style}>%{count#Int}</span>
       </div>
     </div>
    |}
  ;;

  let component (graph @ local) =
    let count, set_count = Bonsai.state' 0 graph in
    let increment =
      let%arr set_count in
      set_count (fun count -> count + 1)
    in
    let%arr count and increment in
    view ~count ~increment ()
  ;;
end

module Page = struct
  let component (graph @ local) =
    let%arr counter = Counter.component graph in
    {%html|
     <div>
       <strong>Press the button</strong>
       %{counter}
     </div>
    |}
  ;;
end
```

``` ocaml
{|`Counter.component` and `Page.component` are components. `Increment_button.view`
  and `Counter.view` are views.|}
```

## How is a typical Bonsai component structured?

Most Bonsai components have the same broad shape:

1.  Calls to APIs like `Bonsai.state` and other functions that take
    `graph`.
2.  A few relatively simple `let%arr` blocks.
3.  Lifecycle or edge-triggered effects if the component needs them.
4.  A final `let%arr` or `match%sub` that produces the component's main
    output and calls a view function.

Here's a small-ish example of what that looks like:

``` ocaml
module My_component = struct
  let view ~count ~count_message ~increment () =
    {%html|
     <div
       css="
         display: flex;
         flex-direction: column;
         gap: 8px;
         width: 300px;
       "
     >
       <div>
         Count: <strong>%{count#Int}</strong>
       </div>
       <div>#{count_message}</div>
       <button
         css="width: fit-content"
         on_click=%{fun _ -> increment}
       >
         Increment
       </button>
     </div>
    |}
  ;;

  let component (graph @ local) =
    (* Declare state. *)
    let count, set_count = Bonsai.state' 0 graph in
    (* Build intermediate computations. *)
    let count_message =
      let%arr count in
      match count with
      | 0 -> "Click the button to get started."
      | 1 -> "The button has been clicked once."
      | count ->
        [%string "The button has been clicked %{count#Int} times."]
    in
    let increment =
      let%arr set_count in
      set_count (fun count -> count + 1)
    in
    (* Compute the main output. This could also be a [match%sub]. *)
    let%arr count and count_message and increment in
    view ~count ~count_message ~increment ()
  ;;
end
```

We also have a more comprehensive example below with all the potential
pieces that a component can contain. This is more complicated than most
components, so don't worry if it feels overwhelming.

``` ocaml
module My_component = struct
  let view ~log_current_magic_number ~magic_number ~logs () =
    {%html|
      <div>
        <h1 css="font-size: 14px">
          Today's Magic Number: %{magic_number#Int}
        </h1>
        <button
          css="margin: 12px 0"
          on_click=%{fun _ -> log_current_magic_number}
        >
          Save it!
        </button>
        <div>
          Saved Magic Numbers:
          <pre
            css="
              height: 150px;
              width: 500px;
              overflow: auto;
              margin: 4px 0 0;
              padding: 8px;
              background-color: #e9e9e9;
            "
          >
            #{logs}
          </pre>
        </div>
      </div>
    |}
  ;;

  let component (input : int Bonsai.t) (graph @ local) =
    (* Declare state. *)
    let num_input_changes, incr_num_input_changes =
      Bonsai.state_machine
        ~default_model:0
        ~apply_action:(fun _context model () -> model + 1)
        graph
    in
    let logs, write_log_line =
      Bonsai.state_machine
        ~default_model:""
        ~apply_action:(fun _context logs new_log_line ->
          match logs with
          | "" -> new_log_line
          | _ -> logs ^ "\n" ^ new_log_line)
        graph
    in
    (* Build intermediate computations. *)
    let magic_number =
      let%arr input and num_input_changes in
      compute_magic_number input num_input_changes
    in
    let log_current_magic_number =
      let%arr magic_number
      and write_log_line
      and now = Bonsai.Clock.get_current_time graph in
      let%bind.Effect now in
      let timestamp =
        Time_ns.to_sec_string now ~zone:(Lazy.force Time_ns.Zone.local)
      in
      write_log_line
        [%string
          "[%{timestamp}] The magic number is %{magic_number#Int}"]
    in
    (* Declare edge-triggered effects. Most components won't need these. *)
    Bonsai.Edge.on_change
      ~trigger:`Before_display
      ~equal:[%equal: int]
      input
      ~callback:
        (let%arr incr_num_input_changes in
         fun _new_input -> incr_num_input_changes ())
      graph;
    (* Compute the main output. This could also be a [match%sub]. *)
    let%arr logs and magic_number and log_current_magic_number in
    view ~log_current_magic_number ~magic_number ~logs ()
  ;;
end
```

