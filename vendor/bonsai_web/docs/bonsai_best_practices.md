# Bonsai Best Practices

These are general best practices for Bonsai and web development.

## Always use `let%arr` over `let%map` or `Bonsai.map`

`let%arr` is equivalent to `let%map` or `Bonsai.map`, but it adds an
incremental cutoff optimization that ensures a `let%arr` block with a
destructured tuple or record only re-runs when the destructured fields
change.

**Bad**: Don't use `let%map`

``` ocaml
let%map { foo; _ } = my_computation
```

**Good**: Do use `let%arr`

``` ocaml
let%arr { foo; _ } = my_computation
```

## Always destructure in a `let%arr`

Destructuring a record in a `let%arr` adds an incremental cutoff, which
tells the Bonsai node to recompute only if the values from the
destructured fields change. Without destructuring, changes to any field
in the record, as well as the record container itself, will cause the
block to re-run.

**Bad**: Don't `let%arr` a record without destructuring the fields you
need

``` ocaml
let%arr my_thing in
expensive_function my_thing.foo
```

**Good**: Do destructure the record

``` ocaml
let%arr { foo; _ } = my_thing in
expensive_function foo
```

## Prefer using `ppx_html` whenever possible

`ppx_html` is more ergonomic, similar to HTML/JSX, and makes code
shorter and easier to read.

**Bad**: Don't use `Vdom.Node` constructors

``` ocaml
Vdom.Node.div
  ~attrs:[ Vdom.Attr.class_ "container" ]
  [ Vdom.Node.h1 [ Vdom.Node.text "Title" ]
    ; Vdom.Node.p [ Vdom.Node.text "Content" ]
  ]
```

**Good**: Do use `ppx_html` for cleaner syntax

``` ocaml
{%html|
  <div class="container">
    <h1>Title</h1>
    <p>Content</p>
  </div>
|}
```

## Avoid duplicate state

If one state value is always derived from a different state value,
consider refactoring to use a single `Bonsai.state` and derive the
dependent value using `let%arr`. Otherwise, you'll need to manually keep
states synchronized, which is error-prone.

**Bad**: Don't manually sync multiple states

``` ocaml
let email, set_email = Bonsai.state "" graph in
let is_valid, set_is_valid = Bonsai.state false graph in
let update_email =
  let%arr set_email and set_is_valid in
  fun new_email ->
    (* Must manually keep in sync! *)
    Effect.Many
      [ set_email new_email
      ; set_is_valid (String.contains new_email '@')
      ]
in
...
```

**Good**: Do use a single state with derived values

``` ocaml
let email, set_email = Bonsai.state "" graph in
let is_valid =
  let%arr email in
  String.contains email '@'
in
...
```

## Avoid syncing states with `Bonsai.Edge.on_change`

Using `Bonsai.Edge.on_change` to sync states introduces frame delays and
complexity. If states need to be in sync, use a single state and derive
dependent values instead. If you must sync with external state (like URL
or `localStorage`), use `Bonsai_kernel_mirror`.

**Bad**: Don't use `on_change` to sync states

``` ocaml
let user, _ =
  Bonsai.state { User.username = "bbob"; age = 30 } graph
in
let is_adult, set_is_adult = Bonsai.state true graph in
(* Trying to keep [is_adult] in sync with [user] *)
Bonsai.Edge.on_change
  ~equal:[%equal: User.t]
  user
  ~callback:
    (let%arr set_is_adult in
    fun new_user -> set_is_adult (User.age new_user > 18))
  graph;
...
```

**Good**: Do derive values from single state

``` ocaml
let user, _ =
  Bonsai.state { User.username = "bbob"; age = 30 } graph
in
let is_adult =
  let%arr user in
  user.age >= 18
in
...
```

## Be careful about time sources in Bonsai

Time-related methods can have wildly varying performance
characteristics. At the extreme end, `Bonsai.Clock.Expert.now` will run
on every frame, i.e. 60 times per second.

This section outlines several time-related tools that you can use to
efficiently solve the relevant problem.

### Use `Vdom_time_ago` to display relative times efficiently

`Vdom_time_ago` is a helpful library for displaying human readable
relative times like "5 minutes ago".

The widget automatically schedules updates at optimal intervals (e.g.,
every minute when showing "5 minutes ago", every hour when showing "3
hours ago"), making it more efficient than manually computing the text.

**Good**: Do use `Vdom_time_ago.view` to display human readable relative
times

``` ocaml
let%arr reference_time in
{%html|
  <div>
    Last update: %{Vdom_time_ago.view ~format:Time_ago reference_time}
  </div>
|}
```

### Use `Bonsai.Clock.at` to react when a specific time passes

`Bonsai.Clock.at` returns `Before_or_after.t` which transitions from
`Before` to `After` at the specified time. This is useful for showing
different UI before and after deadlines or for time-based state
transitions.

**Good**: Do use `Bonsai.Clock.at` to react when a specific time passes

``` ocaml
let staleness_threshold =
  let%arr deadline in
  Time_ns.add deadline (Time_ns.Span.of_sec 5.)
in
let before_or_after = Bonsai.Clock.at staleness_threshold graph in
match%sub before_or_after with
| Before ->
  Bonsai.return {%html|<div class="good">Data is fresh</div>|}
| After ->
  let%arr deadline in
  let stale_time =
    Vdom_time_ago.view ~format:Short_string_ago deadline
  in
  {%html|
    <div class="stale">
      Data is stale by %{stale_time}
    </div>
  |}
```

### Use `Bonsai.Clock.get_current_time` to get the time in Effects

Use `Bonsai.Clock.get_current_time` to get the current time inside
Effects. It returns an Effect that produces the time when executed, not
when created. This ensures you capture the actual time when the effect
runs (e.g., when a button is clicked), not when the effect was
constructed.

**Good**: Do use `Bonsai.Clock.get_current_time` to get the current time
when an effect executes

``` ocaml
let get_current_time = Bonsai.Clock.get_current_time graph in
let on_click =
  let%arr get_current_time and data in
  fun () ->
    let%bind.Effect now = get_current_time in
    (* Gets the actual time when the button was clicked *)
    Effect.of_thunk (fun () ->
      create_entry_with_timestamp ~timestamp:now data)
in
...
```

### Use the time source in `Apply_action_context.t` while in an `apply_action` function

If you only need the current time inside a `Bonsai.state_machine`'s
`apply_action` function, the `Apply_action_context.t` argument contains
a time source that can be cheaply accessed.

**Good**: Do use the `apply_action` context to read time inside a state
machine

``` ocaml
let state, inject =
  Bonsai.state_machine
    ~default_model:{ todos = Int.Map.empty; next_id = 0 }
    ~apply_action:(fun context model -> function
      | Add_todo text ->
        let created_at =
          Bonsai.Apply_action_context.time_source context
          |> Bonsai.Time_source.now
        in
        { todos =
            Map.set
              model.todos
              ~key:model.next_id
              ~data:{ text; created_at }
        ; next_id = model.next_id + 1
        })
    graph
in
...
```

### Use `Bonsai.Clock.approx_now` with a reasonable tick interval to get approximately accurate time

If you do need the current time, and are ok with the returned
`Time_ns.t` being slightly out of date, you can use
`Bonsai.Clock.approx_now` and specify the degree of accuracy that you
care about.

**Good**: Do use `Bonsai.Clock.approx_now` to get time with controlled
update frequency

``` ocaml
let now =
  Bonsai.Clock.approx_now
    ~tick_every:(Time_ns.Span.of_sec 1.0)
    graph
in
let%arr now in
{%html|<div>Current time: %{now#Time_ns}</div>|}
```

## Avoid mutable values in `Bonsai.t` nodes

Bonsai's core logic consists of tracking values and recomputing
dependent computations when these values change. Mutable values can
change without Bonsai realizing, which undermines this process and can
lead to bugs. Prefer immutable types inside `Bonsai.t` values and Bonsai
models.

**Bad**: Don't store mutable containers in Bonsai state

``` ocaml
let selected_ids, inject =
  Bonsai.state_machine
    ~default_model:(Hash_set.create (module Int))
    ~apply_action:(fun _context selected_ids id ->
      Hash_set.add selected_ids id;
      selected_ids)
    graph
in
...
```

**Good**: Do use immutable values

``` ocaml
let selected_ids, inject =
  Bonsai.state_machine
    ~default_model:Int.Set.empty
    ~apply_action:(fun _context selected_ids id ->
      Set.add selected_ids id)
    graph
in
...
```

## Never have side-effects in `let%arr` and `Bonsai.map` bodies

Side effects in `let%arr` can run multiple times per frame and may even
run when the `Bonsai.t` is inactive. Use `Bonsai.Edge.on_change` to run
side effects exactly once when values change.

**Bad**: Don't put side effects in `let%arr`

``` ocaml
let count, _ = Bonsai.state 0 graph in
let%arr count in
(* Side effect can run at undefined times, such as when the
   Bonsai.t is inactive. *)
print_endline ("Count changed to: " ^ Int.to_string count);
{%html|<div>Count: %{count#Int}</div>|}
```

**Good**: Do use `Bonsai.Edge.on_change` for side effects

``` ocaml
let count, _ = Bonsai.state 0 graph in
Bonsai.Edge.on_change
  ~equal:[%equal: int]
  count
  ~callback:
    (Bonsai.return (fun count ->
       Effect.print_s [%message "Count changed" (count : int)]))
  graph;
let%arr count in
{%html|<div>Count: %{count#Int}</div>|}
```

## Avoid renaming bare identifiers when binding in a `let%arr`

Renaming makes code harder to read. Instead, use let-punning to keep
names consistent with their source.

**Bad**: Don't rename variables in let%arr

``` ocaml
let%arr file = current_file
and dir = current_directory in
process file dir
```

**Good**: Do use let-punning

``` ocaml
let%arr current_file and current_directory in
process current_file current_directory
```

## Avoid CSS resets

CSS resets are global styles that "reset" the CSS to opinionated
defaults. They can cause unexpected styling issues with your components
and component libraries. Work with existing styles instead of resetting
them globally.

## Prefer `Bonsai_web.Effect.t` over `Ui_effect.t`

`Effect.t` is a superset of `Ui_effect.t` and preferred in Bonsai
applications.

**Bad**: Don't use `Ui_effect.t`

``` ocaml
let my_effect = Ui_effect.return "hello" in
my_effect
```

**Good**: Do use `Bonsai_web.Effect.t`

``` ocaml
open! Bonsai_web
let my_effect = Effect.return "hello" in
my_effect
```

## Avoid `>>|`

Prefer `let%arr` over the `>>|` infix operator for mapping over a
`Bonsai.t`. `>>|` is equivalent to `let%map`, which we also discourage
using. It's also less readable and not idiomatic.

**Bad**: Don't use the `>>|` infix operator

``` ocaml
let count, set_count = Bonsai.state 0 graph in
count >>| fun c -> c * 2
```

**Good**: Do use `let%arr` for readability and performance

``` ocaml
let count, set_count = Bonsai.state 0 graph in
let%arr count in
count * 2
```

## Always call your graph param `graph`

Using a consistent name `graph` for the graph parameter makes code more
readable and easier to follow across the codebase. Also,
`match%sub [%lazy]` expects your graph parameter to be named `graph`.

**Bad**: Don't use inconsistent graph parameter names

``` ocaml
let component (g @ local) =
  ...
```

**Good**: Do use 'graph' as the parameter name

``` ocaml
let component (graph @ local) =
  ...
```

## Avoid doing expensive work to compute an `Effect.t`

Effect constructors run immediately when the `let%arr` block executes,
but the effect itself runs later. Defer expensive work until the effect
actually runs.

**Bad**: Don't do expensive work in effect constructor

``` ocaml
let on_click =
  let%arr data in
  fun () ->
    (* Expensive computation happens when creating the effect *)
    let processed = expensive_computation data in
    Effect.print_s [%message (processed : string)]
in
...
```

**Good**: Do defer expensive work until the effect runs

``` ocaml
let on_click =
  let%arr data in
  fun () ->
    (* Expensive computation deferred until the effect runs *)
    let%bind.Effect processed =
      Effect.of_sync_fun (fun () -> expensive_computation data) ()
    in
    Effect.print_s [%message (processed : string)]
in
...
```

## Consider using `[%lazy]` with `match%sub` for application-level routing

`[%lazy]` delays constructing each page until the user navigates to it,
making initial load times faster and avoiding unnecessary computation.
Only use `[%lazy]` for components that are computationally expensive,
such as entire pages, as it comes with its own overhead.

**Good**: Consider using `[%lazy]` for page routing

``` ocaml
match%sub [%lazy] current_page with
| Home -> Home_page.component graph
| About -> About_page.component graph
| Contact -> Contact_page.component graph
```

## Always label graph params as `@ local`

The `@ local` annotation makes error messages more explicit, and avoids
bugs with accidentally storing `graph`.

**Bad**: Don't use `graph` without an `@ local` annotation

``` ocaml
let component graph = ...
```

**Good**: Do use `graph` with an `@ local` annotation

``` ocaml
let component (graph @ local) = ...
```

## Prefer passing `(graph @ local)` as an explicit argument to your components.

Explicitly passing a graph argument clarifies that your value is a
Bonsai component. It also avoids some issues with currying, like
confusing error messages.

**Bad**: Don't implicitly pass a graph argument

``` ocaml
fun my_thing ~arg =
  Some_lib.component ~arg "value we want to prefill"
```

**Good**: Do pass an explicit `graph` argument to components

``` ocaml
fun my_thing ~arg (graph @ local) =
  Some_lib.component ~arg "value we want to prefill" graph
```

## Put reusable views and components in modules

Define reusable UI in a module with either a `component` function that
returns a `Bonsai.t` or a `view` function that returns a non-`Bonsai.t`
(usually a `Vdom.Node.t`). This also makes the component easier to call
in `ppx_html`:

``` ocaml
{%html| <Button.view ~label:%{"hello"} /> |}
```

**Bad**: Don't use bare component functions

``` ocaml
let render_button ~label () : Vdom.Node.t =
  ...
;;

let make_header_component (graph @ local) : Vdom.Node.t Bonsai.t =
  ...
;;

let component (graph @ local) =
  let header = make_header_component graph in
  let%arr user_profile and header in
  {%html|
    <div>
      %{header}
      <%{render_button} ~label:%{"Click me"} />
      %{user_profile}
    </div>
  |}
```

**Good**: Do wrap components in modules

``` ocaml
module Button = struct
  let view ~label () : Vdom.Node.t =
    ...
end

module Header = struct
  let component (graph @ local) : Vdom.Node.t Bonsai.t =
    ...
end

let component (graph @ local) =
  let header = Header.component graph in
  let%arr header in
  {%html|
    <div>
      %{header}
      <Button.view ~label:%{"Click me"} />
    </div>
  |}
```

## Never use exceptions

While exceptions are pretty common in server-side OCaml, they have
really expensive performance characteristics in the browser (both in
JavaScript and, to a lesser extent, in WASM). Avoid using exceptions as
a form of control flow whenever possible, and avoid using libraries that
use them when possible. If you discover that a dependency uses
exceptions, speak proactively to the maintainers about adopting an
alternative.

