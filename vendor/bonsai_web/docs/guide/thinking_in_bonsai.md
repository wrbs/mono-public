# Thinking in Bonsai

## When should I use `Bonsai.state` or `Bonsai.state'`?

Only use `Bonsai.state` when state updates have no dependency on the
previous state. For example, don't use `Bonsai.state` when setting a
field on a record. The updated record has a dependency on the previous
state, since the other fields on the record come from the previous
state.

Here's a demonstration of how updating a field on a record with
`Bonsai.state` can create bugs. Two functions, `fetch_username` and
`fetch_email`, fetch their respective data and set it in their state.

> **Exercise:** Click `start`. What happens? Why does it happen? Explain
> what about `Bonsai.state` creates this problem.

``` ocaml
module User_profile = struct
  type t =
    { username : string option
    ; email : string option
    }

  (* PROBLEMATIC: Two setters can race and overwrite each other *)
  let component (graph @ local) ~fetch_username ~fetch_email =
    let profile, set_profile =
      Bonsai.state { username = None; email = None } graph
    in
    let%arr profile
    and set_profile
    and reset_logs
    and fetch_username
    and fetch_email in
    let update_username_from_api =
      (* PROBLEM: Overwrites concurrent email updates with stale value *)
      let%bind.Effect new_username = fetch_username in
      set_profile { profile with username = Some new_username }
    in
    let update_email_from_api =
      let%bind.Effect new_email = fetch_email in
      (* PROBLEM: Overwrites concurrent username updates with stale value *)
      set_profile { profile with email = Some new_email }
    in
    let reset =
      let%bind.Effect () = reset_logs in
      set_profile { username = None; email = None }
    in
    let username = Option.value profile.username ~default:"<none>" in
    let email = Option.value profile.email ~default:"<none>" in
    {%html|
     <div
       css="
         display: flex;
         flex-direction: column;
       "
     >
       <button
         css="
           width: 200px;
           margin: 10px;
         "
         on_click_js_of_ocaml=%{fun _ ->
           Effect.all_parallel_unit
             [ update_username_from_api; update_email_from_api ]}
       >
         #{" Start "}
       </button>
       <button
         css="
           width: 200px;
           margin: 10px;
         "
         on_click_js_of_ocaml=%{fun _ -> reset}
       >
         #{" Reset "}
       </button>
       <div>
         #{" Username: "}
         #{username}
         <br />
         #{" Email: "}
         #{email}
       </div>
     </div>
    |}
  ;;
end
```

``` ocaml
{|The email field is set, then once the username field is set, the email field
  is reset. This happens because the setter updates the username from
  the stale `profile` value that existed before the email field was set|}
```

We can solve this problem by using `Bonsai.state'`. Instead of taking a
new state value, the setter takes an update function
`(old_state -> new_state)`. Bonsai will always pass the setter the most
recent state with all the previous changes applied.

``` ocaml
module User_profile = struct
  type t =
    { username : string option
    ; email : string option
    }

  let component (graph @ local) ~fetch_username ~fetch_email =
    let profile, set_profile =
      Bonsai.state' { username = None; email = None } graph
    in
    let%arr profile
    and set_profile
    and reset_logs
    and fetch_username
    and fetch_email in
    let update_username_from_api =
      let%bind.Effect new_username = fetch_username in
      set_profile (fun profile ->
        { profile with username = Some new_username })
    in
    let update_email_from_api =
      let%bind.Effect new_email = fetch_email in
      set_profile (fun profile -> { profile with email = Some new_email })
    in
    let reset =
      let%bind.Effect () = reset_logs in
      set_profile (fun _ -> { username = None; email = None })
    in
    let username = Option.value profile.username ~default:"<none>" in
    let email = Option.value profile.email ~default:"<none>" in
    {%html|
     <div
       css="
         display: flex;
         flex-direction: column;
       "
     >
       <button
         css="
           width: 200px;
           margin: 10px;
         "
         on_click_js_of_ocaml=%{fun _ ->
           Effect.all_parallel_unit
             [ update_username_from_api; update_email_from_api ]}
       >
         #{" Start "}
       </button>
       <button
         css="
           width: 200px;
           margin: 10px;
         "
         on_click_js_of_ocaml=%{fun _ -> reset}
       >
         #{" Reset "}
       </button>
       <div>
         #{" Username: "}
         #{username}
         <br />
         #{" Email: "}
         #{email}
       </div>
     </div>
    |}
  ;;
end
```

## Why can't I embed a `Vdom.Node.t Bonsai.t` in `ppx_html`?

`Vdom.Node.t Bonsai.t` is **reactive** HTML in the Bonsai graph, while
`ppx_html` produces a `Vdom.Node.t`, which is a single snapshot of HTML.

The mismatch:

-   `Vdom.Node.t Bonsai.t` is a reactive value that produces different
    HTML on each stabilization
-   `Vdom.Node.t` is a single snapshot of HTML - an immutable value
    representing the DOM at one moment

`let%arr` extracts the current Vdom.Node.t snapshot from the
`Vdom.Node.t Bonsai.t` reactive value, making it available for use in
`ppx_html`. Whenever the snapshot changes, `let%arr` re-evaluates the
`ppx_html` expression with the new snapshot.

## Why does `Bonsai.t` not have a `bind` function?

A `bind` function would make `Bonsai.t` a monad instead of an arrow.
This would allow Bonsai nodes to conditionally create other Bonsai
nodes, effectively making the graph structure modifiable at runtime.
This would prevent features like:

-   Optimizing and condensing the Bonsai graph. We're able to run an
    optimization pass on initialization that significantly condenses the
    graph, which saves a lot of memory. If an app were to dynamically
    generate Bonsai values, we would have to do the condensation at
    runtime every time the graph changes, which would be much slower.
    Also, dynamism is fairly slow in Incremental, the underlying library
    that Bonsai uses.
-   Attaching instrumentation for debugging to nodes in the computation
    graph, or even adding specialized debugging nodes.

In practice, the
[`match%sub`](/docs/quick_start.md#pattern-matching-matcharr-vs-matchsub)
and
[`Bonsai.assoc`](/docs/quick_start.md#create-a-dynamic-number-of-bonsai-nodes-with-bonsaiassoc)
primitives allow you to do similar things to what you'd do with bind,
such as conditional rendering or rendering an arbitrary amount of nodes.

## Why can't I use `let%arr` inside a `let%arr`?

When using two `Bonsai.t` values, it's tempting to write:

    let%arr name in
    let%arr age in
    {%html| <div>#{name} is %{age#Int} years old </div>|}

This will give you an error saying that nested let%arr blocks are not
allowed. Instead, you should write:

    let%arr name and age in
    {%html| <div>#{name} is %{age#Int} years old </div>|}

Each let%arr block evaluates to a `Bonsai.t` value. So in the first
example `let%arr age in...` returns a `Vdom.Node.t Bonsai.t`, but then
the `let%arr name in...` block wraps that in another `Bonsai.t` to
produce a `Vdom.Node.t Bonsai.t Bonsai.t`. This is not allowed as a type
for the same reason that we don't allow a bind function; it permits
Bonsai nodes to be constructed at runtime. By using `let%arr...and`, we
get a `Vdom.Node.t Bonsai.t` with no nesting.

Why does a `'a Bonsai.t Bonsai.t` permit Bonsai nodes to be constructed
at runtime? We can think of a `Bonsai.t` as a value that changes over
time. Therefore, a `'a Bonsai.t Bonsai.t` is a value that changes a
Bonsai node over time, which in turn would permit it to initialize or
destroy nodes.

## What is `Bonsai.graph`?

Bonsai programs construct a *static* graph that cannot be mutated after
it's constructed. The `Bonsai.graph` type enforces this at compile time
through `local` types, which prevent `graph` from being stored in
closures or memory.

Without the `graph` parameter, restricting dynamic graph construction
would require runtime checks instead of compile-time guarantees. (Note:
`let%arr` accesses `graph` under the hood, despite not taking it as an
explicit input, but this is solely for ergonomic reasons)

## How do I use components that take `Bonsai.graph` in `ppx_html`?

Let's say we have a component `Counter` that takes in `graph` as a
parameter. You may be tempted to write:

``` ocaml
{%html| <%{Counter.component graph} /> |}
```

However, this doesn't work because any component that takes in `graph`
will return a `Bonsai.t` which, [as mentioned
above](#why-cant-i-embed-a-vdomnodet-bonsait-in-ppx_html), you can't
embed in `ppx_html`. Instead, call the component first, use `let%arr` on
the result, and interpolate that result in `ppx_html`:

``` ocaml
let component (local_ graph) =
  let%arr shuffle_component = Shuffle.component graph in
  {%html|<div>%{shuffle_component}</div>|}
;;
```

