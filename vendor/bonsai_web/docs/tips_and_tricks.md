# Bonsai Tips and Tricks

Here are some miscellaneous tips and tricks for writing Bonsai apps.

## Use cool types for actions and models

A common pattern is declaring a module with
`type t = A | Variant | Type` for the `'action` and/or `'model` types in
a `Bonsai.state_machine` or `Bonsai.state_machine_with_dep`. But
`'action` and `'model` can be anything, including:

-   Polymorphic variants, which are often more lightweight and ergonomic
    than full variant types.
-   `unit`, if your state machine doesn't actually store state, or only
    has one action. The former is another pattern, since you can use a
    `Bonsai.state_machine_with_dep` as a way to centralize logic for
    dispatching effects.
-   A function type, although this is generally an anti-pattern, because
    decentralizing your state machine transition logic out of
    `apply_action` will probably make your code more complicated and
    less maintainable.

## `Bonsai.assoc` can be expensive

`Bonsai.assoc` can be fairly expensive. Most of the cost comes from
maintaining separate state and instances of Bonsai primitives for each
key, and persisting that state even if the key is removed. This cost
grows exponentially for nested assocs.

Bonsai does include an optimization if the body of an `assoc` doesn't
construct any graph nodes, e.g. state, lifecycle events, model
resetters, `match%sub`, etc. In those cases, Bonsai will replace the
`assoc` with an `Incr_map.mapi`, which uses a constant number of
incremental nodes regardless of the size of the input map. This will
generally be pretty efficient.

As a rule of thumb, for input maps with thousands of keys try to avoid
instantiating anything with `graph` inside of your `Bonsai.assoc`s,
except for `Bonsai.path`.

## Be mindful of virtual DOM list performance

Vdom's algorithm for [diffing lists is
naive](/docs/quick_start.md#create-a-dynamic-number-of-bonsai-nodes-with-bonsaiassoc):
it just compares elements at corresponding indices. If an element gets
inserted into, or removed from, a list, this can cause subsequent DOM
nodes to be destroyed / recreated unnecessarily.

Concretely, we recommend the following:

### Avoid Variable Length / Order Lists

When possible, avoid variable length lists of Vdom nodes, or lists that
may reorder. Some examples of how this might happen:

-   `List.filter_opt`-ing a list of `Vdom.Node.t option`s
-   Concatting multiple `Vdom.Node.t list`s, each of which might change
    from frame to frame
-   Using `Vdom.Node.none_deprecated`, if you conditionally want to show
    a dom node

For DOM elements that are conditionally displayed, consider using
`Vdom.Node.none` when the element is not shown; this will render an
empty comment node, keeping the length of the list constant.

### Use `Vdom.Node.Map_children` for key-able lists

What if you want to display a list of data, whose order might change? If
your list elements can be uniquely identified, using
`Vdom.Node.Map_children.div map` is much better than
`Vdom.Node.div (Map.data map)` because it can diff your list elements in
a smarter way.

