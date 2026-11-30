# Bonsai's Lifecycle

## When is my code run?

Bonsai code runs at two distinct times:

1.  **Initialization**: The Bonsai graph is first created (runs once).

    *You're in this phase when:* calling functions that take `graph` as
    an argument, or writing code outside of `let%arr` blocks.

2.  **Stabilization**: The graph executes as inputs and state change
    (runs repeatedly).

    *You're in this phase when:* inside the body of a `let%arr`.

The key mechanism for writing code that runs during stabilization is
`let%arr`. Here's an example:

``` ocaml
let state, set_state = Bonsai.state' 0 graph in
let%arr state and set_state in
{%html|<div>%{state#Int}</div>|}
```

In this code:

-   `Bonsai.state' 0 graph` runs **once** during initialization (creates
    the state)
-   `{%html|<div>%{state#Int}</div>|}` runs **once initially, then on
    every update** during stabilization

Let's go over the different times using a demo:

``` ocaml
module Counter = struct
  let component ~counter ~set_counter =
    let ( (* Outside the [let%arr] block *) ) =
      print_s [%message "outside"]
    in
    let%arr counter and set_counter in
    let ( (* Inside the [let%arr] block *) ) =
      print_s [%message "inside"]
    in
    {%html|
     <div %{counter_style}>
       <button
         on_click_js_of_ocaml=%{fun _ ->
           set_counter (fun counter -> counter - 1)}
       >
         -
       </button>
       <span>%{counter#Int}</span>
       <button
         on_click_js_of_ocaml=%{fun _ ->
           set_counter (fun counter -> counter + 1)}
       >
         +
       </button>
     </div>
    |}
  ;;
end
```

> **Exercise:** Open your browser's developer tools pane. How many
> "outside" and "inside"'s do you see? Now click one of buttons. What
> gets printed?

``` ocaml
{|You should see "outside" printed exactly once, but "inside" printed every
    time a button is pressed. This is because
    `print_s [%message "outside"]`
    runs during initialization and
    `print_s [%message "inside"]`
    runs during graph stabilization.|}
```

## What are lifecycle events?

Even though a Bonsai program's graph structure is fixed at
initialization, individual nodes can be *active* (involved in the
current computation) or *inactive* (skipped). `match%sub` and
`Bonsai.assoc` are primitives that control activation of different
branches. Neither primitive changes the graph's structure, but instead
can be thought of as "toggling" which part of the graph is active.

Bonsai has lifecycle events that fire when a node transitions between
these states:

-   `on_activate` - when a node becomes active
-   `on_deactivate` - when a node becomes inactive

These events can be subscribed to using `Bonsai.Edge.lifecycle`.

**Note:** Most nodes are active for the entire lifetime of the app. For
those nodes, `on_activate` runs once at startup and `on_deactivate`
never runs. The exceptions are nodes underneath `match%sub` or
`Bonsai.assoc`, whose activation tracks the matched branch or the keys
present in the input map.

> There's also the `before_display` and `after_display` events which run
> on **every** frame while a `Bonsai.t` is active. They are almost never
> what you want to use.

In this example, we use `match%sub` to conditionally show a node if
`show` is `true`. We log `on_activate` and `on_deactivate` for the node.

``` ocaml
let component ~log (graph @ local) =
  let show, toggle_show = Bonsai.toggle ~default_model:false graph in
  let match_sub_view =
    match%sub show with
    | true ->
      Bonsai.Edge.lifecycle
        ~on_activate:
          (let%arr log in
           log "Activated")
        ~on_deactivate:
          (let%arr log in
           log "Deactivated")
        graph;
      let color, set_color = Bonsai.state (random_color ()) graph in
      let%arr color and set_color in
      {%html|
       <div
         css="
           width: 100%;
           height: 100px;
           background-color: #{color#Css_gen.Color};
           display: flex;
           justify-content: center;
           align-items: center;
         "
       >
         <button
           on_click_js_of_ocaml=%{fun _ -> set_color (random_color ())}
         >
           #{" Shuffle color "}
         </button>
       </div>
      |}
    | false -> Bonsai.return Vdom.Node.none
  in
  let%arr toggle_show and match_sub_view in
  {%html|
   <div
     css="
       width: 384px;
       display: flex;
       flex-direction: column;
     "
   >
     <div
       css="
         margin-bottom: 16px;
         height: 100px;
       "
     >
       %{match_sub_view}
     </div>
     <button on_click_js_of_ocaml=%{fun _ -> toggle_show}>
       Toggle show
     </button>
   </div>
  |}
;;
```

## How do I run code when a `Bonsai.t` changes?

`Bonsai.Edge.on_change'` runs a dynamically computed `Effect.t` when the
`Bonsai.t` value provided is first calculated and whenever it changes.
The `~equal` argument defines what counts as a change, and the callback
receives both the previous and new values.

Edge-triggered effects make programs less declarative, so use them
sparingly and [avoid using them to synchronize Bonsai
state](/docs/how_to/organizing_state.md).

``` ocaml
let component ~log (graph @ local) =
  let count, change_count = Bonsai.state' 0 graph in
  Bonsai.Edge.on_change'
    ~trigger:`Before_display
    ~equal:Int.equal
    ~callback:
      (let%arr log in
       fun previous count ->
         let previous =
           match previous with
           | None -> "initial"
           | Some previous -> Int.to_string previous
         in
         log [%string "%{previous} -> %{count#Int}"])
    count
    graph;
  let%arr count and change_count in
  {%html|
   <div
     css="
       display: flex;
       align-items: center;
       gap: 8px;
     "
   >
     <button
       on_click=%{fun _ -> change_count (fun count -> count - 1)}
     >
       -1
     </button>
     <span
       css="
         min-width: 10ch;
         text-align: center;
       "
     >
       Count: %{count#Int}
     </span>
     <button
       on_click=%{fun _ -> change_count (fun count -> count + 1)}
     >
       +1
     </button>
   </div>
  |}
;;
```

## How does state interact with a node's lifecycle?

Bonsai keeps a node's state even while the node is inactive. Increment
the counter, then toggle it. The counter's state persists even after the
counter is deactivated and later reactivated.

> If you wish to reset a node's state when it becomes inactive, check
> out either
> [`Bonsai.with_model_resetter`](/docs/how_to/resetting_state.md) or
> [`Bonsai.scope_model`](/docs/quick_start.md#per-key-state-bonsaiscope_model).

``` ocaml
module Counter = struct
  let component (graph @ local) =
    let counter, set_counter = Bonsai.state' 0 graph in
    let%arr counter and set_counter in
    {%html|
     <div
       css="
         display: flex;
         gap: 8px;
         justify-content: space-between;
       "
     >
       <button
         on_click_js_of_ocaml=%{fun _ -> set_counter (fun c -> c - 1)}
       >
         -
       </button>
       <div
         css="
           width: 4ch;
           text-align: center;
         "
       >
         %{counter#Int}
       </div>
       <button
         on_click_js_of_ocaml=%{fun _ -> set_counter (fun c -> c + 1)}
       >
         +
       </button>
     </div>
    |}
  ;;
end

let component (graph @ local) =
  let show, toggle_show = Bonsai.toggle ~default_model:true graph in
  let counter =
    match%sub show with
    | true -> Counter.component graph
    | false -> Bonsai.return Vdom.Node.none
  in
  let%arr toggle_show and counter in
  {%html|
   <div>
     <div
       css="
         padding: 8px 0;
         height: 36px;
       "
     >
       %{counter}
     </div>
     <button on_click_js_of_ocaml=%{fun _ -> toggle_show}>
       Toggle counter
     </button>
   </div>
  |}
;;
```

## What are incremental cutoffs?

When a Bonsai node recomputes, Bonsai only propagates the result through
the graph if the result has actually changed. This is called an
**incremental cutoff**. Incremental cutoffs are especially useful when a
cheap equality check can prevent running a substantially more expensive
computation.

By default, Bonsai uses `phys_equal` to decide whether two results are
the same. This is usually the right default, but physical equality won't
consider two structurally identical but separately allocated values as
equal. For example, a search box might normalize its query into a fresh
list of lowercase terms on every keystroke. Adding a space to a query
input that contains `"bonsai"` produces a new `[ "bonsai" ]` list value,
which is not physically equal to the previous list value. Without a
custom cutoff, the expensive search computation would run again, even
though the two queries are structurally identical.

`Bonsai.cutoff` lets us provide a more appropriate equality function at
that boundary. In the demo below, use the buttons to change the raw
query without changing its normalized form. Note how the number of
filter runs stay the same.

``` ocaml
let normalize_query query =
  query
  |> String.lowercase
  |> String.split ~on:' '
  |> List.filter ~f:(fun s -> not (String.is_empty s))
;;

let search_tickets ~tickets ~query =
  let normalized_query =
    Bonsai.cutoff
      ~equal:[%equal: string list]
      (let%arr query in
       normalize_query query)
  in
  let visible_tickets =
    let%arr tickets and normalized_query in
    List.filter tickets ~f:(fun ticket ->
      let ticket = String.lowercase ticket in
      (* Return only the tickets which include every query term *)
      List.for_all normalized_query ~f:(fun term ->
        String.is_substring ticket ~substring:term))
  in
  normalized_query, visible_tickets
;;
```

## Why are state setters `Bonsai.t` values?

A Bonsai app's state and queue of pending state updates don't get
instantiated until after graph initialization. Therefore we can't call
setters before the graph is done being initialized. By wrapping the
setter in a `Bonsai.t`, we can ensure it is only used during the
stabilization phase.

