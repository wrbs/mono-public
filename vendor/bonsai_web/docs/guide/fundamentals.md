# Fundamentals

## What is `Bonsai.t` and `let%arr`?

Bonsai defines an incremental computation graph that produces a view
(e.g. a `Vdom.Node.t` for `bonsai_web` and a `View.t` for
`bonsai_term`). In this graph, `Bonsai.t` values are the nodes. We
create new nodes that depend on existing nodes using `let%arr`.

For example, here we're taking some text from a user's input and
returning a string based on its value:

``` ocaml
let%arr text in
if String.is_empty text
then "Type something above!"
else
  [%string
    "Uppercased: %{String.uppercase text} (length: %{String.length \
     text#Int})"]
```

The `let%arr` is creating a new Bonsai node that depends on `text`. When
the value of `text` changes, this new node recomputes its value.

## What's the relationship between `bonsai`, `bonsai_web`, and `bonsai_term`?

Bonsai is "just" a library for building incremental computations.
There's nothing specific to web development in Bonsai. This core
functionality lives in `bonsai`, while the web-specific APIs on top live
in `bonsai_web`.

In addition to building web apps in Bonsai, we also build terminal user
interfaces (TUIs) in Bonsai using
[`bonsai_term`](https://github.com/janestreet/bonsai_term). Like
`bonsai_web`, this contains the terminal-specific functionality on top
of `bonsai`. We recommend that you give both Bonsai Term and Bonsai Web
a try!

