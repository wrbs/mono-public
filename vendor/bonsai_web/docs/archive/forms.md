# Forms

Bonsai has an entire library dedicated to building and combining forms
called `Bonsai_web_form`.

## Should you use this library?

For most forms, **hand-rolling with plain Bonsai primitives**
(`Bonsai.state`, `let%arr`, etc.) is simpler and more flexible than
using `Bonsai_web_form`. The `Form.t` type bundles value, view, and
setter together and wraps all values in `Or_error.t`, which adds
constraints and boilerplate that often aren't needed.

Consider this library primarily when you have a **form that
significantly benefits from automatic type-driven generation** (e.g.,
large records or variants), and you care less about precisely
controlling the form's layout.

Here's what a hand-rolled form can look like:

``` ocaml
let order_form (graph @ local) =
  let price, set_price = Bonsai.state_opt graph in
  let size, set_size = Bonsai.state_opt graph in
  let value =
    let%arr price and size in
    { Order.price = Option.value price ~default:0.
    ; size = Option.value size ~default:0
    }
  in
  let view =
    let%arr price and set_price and size and set_size in
    {%html|
      <Skyline_field_v2.view
        ~label:(<Skyline_field_v2.Label.content> Price </>)>
        <Skyline_text_input_v2.Numeric.content
          ~stringable:%{(module Float)}
          ~state:%{(price, set_price)} />
      </>
      <Skyline_field_v2.view
        ~label:(<Skyline_field_v2.Label.content> Size </>)>
        <Skyline_text_input_v2.Numeric.content
          ~stringable:%{(module Int)}
          ~state:%{(size, set_size)} />
      </>
    |}
  in
  value, view
;;
```

## Using Bonsai_web_form

If you do decide to use this library, read on.

There are two submodules within `Bonsai_web_form`:

1.  `Bonsai_web_form.With_manual_view` is the newer, recommended way to
    build forms and gives you full control over the composition of the
    views of your form.
2.  `Bonsai_web_form.With_automatic_view` is a legacy implementation and
    composes the views of your form automatically, but in a highly
    opinionated and not-so-customizable way.

Both modules share an underlying type, which makes it easy to convert
back and forth, to assist in [migration of legacy
forms](#migrating-from-legacy-forms) to the new recommendation. For the
rest of this doc, we'll focus on manual view forms and this module alias
will be in effect:

``` ocaml
module Form = Bonsai_web_form.With_manual_view
```

# Form.t

The primary type in the forms library is `('a, 'view) Form.t`:

``` ocaml
type ('a, 'view) Form.t =
  { value : 'a Or_error.t
  ; view : 'view
  ; set : 'a -> unit Ui_effect.t
  }
```

A value of type `('a, 'view) Form.t` represents the state of a form at
one particular instant in time, where the form in question can edit
values of type `'a` and whose view is represented by a `'view`.

Because of the inherently stateful nature of form UIs, form building
functions take `(graph @ local)`. For example, a Vdom-based textbox form
element that produces strings has type:

``` ocaml
val Form.Elements.Textbox.string
  :  ?placeholder:string Bonsai.t
  -> ?extra_attrs:Vdom.Attr.t list Value.t
  -> unit
  -> Bonsai.graph @ local
  -> (string, Vdom.Node.t) Form.t Bonsai.t
```

And the type for a checkbox that produces bools has this type:

``` ocaml
val Form.Elements.Checkbox.bool
  :  ?extra_attrs:Vdom.Attr.t list Value.t
  -> default:bool
  -> unit
  -> Bonsai.graph @ local
  -> (bool, Vdom.Node.t) Form.t Bonsai.t
```

As we saw above, a form has three pieces. Let's go into more depth on
what each of them are useful for.

## Form.value

The `value` of a `('a, 'view) Form.t` is a `'a Or_error.t` representing
the current output of the form as filled in by the user. For a simple
textbox, `'a` might be `string`. Bonsai Forms provides facilities for
building larger, more complex forms out of smaller pieces, so the `'a`
could be any OCaml type.

In the following example, the value of a textbox is extracted and
printed as a sexp:

``` ocaml
let textbox_value (graph @ local) =
  let textbox =
    Form.Elements.Textbox.string
      ~allow_updates_when_focused:`Always
      ()
      graph
  in
  let%arr textbox in
  let view = Form.view textbox in
  let value = Form.value textbox in
  {%html|
   <div
     css="
       display: flex;
       flex-direction: column;
       gap: 12px;
     "
   >
     <div
       css="
         display: flex;
         gap: 5px;
         align-items: center;
       "
     >
       my textbox %{view}
     </div>
     <pre css="margin: 0">
       #{Sexp.to_string_hum ([%sexp_of: string Or_error.t] value)}
     </pre>
   </div>
  |}
;;
```

Forms returning their values inside of an `Or_error.t` may be surprising
at first, but in practice, many kinds of forms are fallible, either
because validation has failed, or because a large form is only partially
filled out. By making the assumption that *all* forms are fallible, the
rest of the API is simpler.

## Form.view

The `view` of a form is an arbitrary value representing how the form
should look. Leaf input elements generally have `Vdom.Node.t` as their
`view`, while a form that produces a tuple might have a `view` with a
tuple of `Vdom.Node.t`. Eventually, you'll use the `view` to construct
the `Vdom.Node.t` you display in your app.

Forms provides `Form.map_view` for modifying the view of a form. For
example, we can use it to add a label to a textbox:

``` ocaml
let labelled_textbox (label : string Bonsai.t) (graph @ local)
  : (string, Vdom.Node.t) Form.t Bonsai.t
  =
  let textbox =
    Form.Elements.Textbox.string
      ~allow_updates_when_focused:`Always
      ()
      graph
  in
  let%arr textbox and label in
  Form.map_view textbox ~f:(fun view ->
    {%html|
     <div
       css="
         display: flex;
         gap: 5px;
         align-items: center;
       "
     >
       #{label} %{view}
     </div>
    |})
;;
```

Some other common uses of `Form.map_view` include:

### Displaying an error to the user

It's good practice to let users know when the form is in a bad state.
Suppose you write a view function that renders a warning sign and shows
the error text to the user.

It's easy to incorporate this function into the forms code! Suppose we
want to augment an `int` textbox with its error message:

### Submit Controls

Many forms are explicitly submitted by the user by clicking a button, as
opposed to automatic submissions whenever values change. We can write a
general function which adds a submit button underneath a form: Now, look
how easy it is to add a submit button to our textbox with error messages
above:

``` ocaml
let textbox_with_submit (graph @ local) =
  let textbox = Int_with_error_display.component graph in
  let%arr textbox in
  With_submit_button.view textbox ~on_submit:(fun value ->
    Effect.alert (Int.to_string value))
;;
```

## Form.set

Setting the contents of a form is a rarer requirement. Most forms are
read-only (the user is the only one filling it out), but sometimes, a
form should be modified by the program, perhaps to initialize the form
in a specific state.

``` ocaml
let form_set (graph @ local) =
  let textbox =
    Form.Elements.Textbox.string
      ~allow_updates_when_focused:`Always
      ()
      graph
  in
  let%arr textbox in
  let set_button =
    {%html|
     <Skyline_button_v2.view
       ~variant:%{Outlined}
       ~on_click:%{Form.set textbox "hello world"}
       ~type_attr:%{Button}
       ~size:%{`Md}
     >
       click me
     </>
    |}
  in
  {%html|
   <div
     css="
       display: flex;
       flex-direction: column;
       gap: 8px;
     "
   >
     <div
       css="
         display: flex;
         gap: 5px;
         align-items: center;
       "
     >
       my textbox %{Form.view textbox}
     </div>
     %{set_button}
   </div>
  |}
;;
```

# Projection

Notably missing in the Forms API is a "map" function. In its place is
`Form.project`, which has this type signature:

``` ocaml
val project
  : ?extend_view_with_error:('view -> Error.t -> 'view)
  -> ('a, 'view) t
  -> parse_exn:('a -> 'b)
  -> unparse:('b -> 'a)
  -> ('b, 'view) t
```

`project` is a way to move from a form producing values of type `'a` to
a form producing values of type `'b`, but it requires two "mapping"
functions, `parse_exn`, which moves from `'a` to `'b` as you'd expect,
but the other, `unparse`, goes in the opposite direction!

`unparse` is required because `Form.set` needs to be able to accept
values of type `'b` and turn them back into `'a`s to be set into the
form being projected.

In practice, `project` is used to build forms for types that can be
parsed from other types. For example, `Form.Elements.Textbox.int` is
implemented like so:

``` ocaml
let int (graph @ local) : (int, Vdom.Node.t) Form.t Bonsai.t =
  let form =
    Form.Elements.Textbox.string
      ~allow_updates_when_focused:`Always
      ()
      graph
  in
  let%arr form in
  Form.project form ~parse_exn:Int.of_string ~unparse:Int.to_string
;;
```

You'll notice that non-integers are reported as an error. `Form.project`
captures the exception thrown by `Int.of_string` and the `Form.value`
returned by the `project`ed form is an `Error`. The optional
`extend_view_with_error` method gives you an easy way to incorporate
this error into the form's view.

## Validation is just projection!

You may have observed that `Form.project` can also be used for
validation. If we take `'b = 'a` in the type signature for
`Form.project` and provide the identity function for `unparse`, then the
`parse_exn` function can signal an invalid or valid state by raising or
not raising, respectively.

Because this is a common pattern, Bonsai Forms provides the following
function, built on top of `Form.project` to help reduce boilerplate:

``` ocaml
val validate : 'a t -> f:('a -> unit Or_error.t) -> 'a t
```

# Combinators

Most forms contain many input elements, and Bonsai Forms comes with a
set of combinators for combining smaller subforms into a larger form.

## Form.both

The simplest combinator is `Form.both`:

``` ocaml
val both
  :  ('a, 'view_a) Form.t
  -> ('b, 'view_b) Form.t
  -> ('a * 'b, 'view_a * 'view_b) Form.t
```

We can use `Form.both` to combine many individual forms into a single
one, and then construct a view with `ppx_html`:

``` ocaml
let big_tuple_form (graph @ local)
  : ((int * float) * (string * bool), Vdom.Node.t) Form.t Bonsai.t
  =
  let int_and_float =
    let%arr int =
      Form.Elements.Textbox.int
        ~allow_updates_when_focused:`Always
        ()
        graph
    and float =
      Form.Elements.Textbox.float
        ~allow_updates_when_focused:`Always
        ()
        graph
    in
    Form.both int float
  in
  let string_and_bool =
    let%arr string =
      Form.Elements.Textbox.string
        ~allow_updates_when_focused:`Always
        ()
        graph
    and bool = Form.Elements.Checkbox.bool ~default:false () graph in
    Form.both string bool
  in
  let%arr int_and_float and string_and_bool in
  Form.both int_and_float string_and_bool
  |> Form.map_view
       ~f:(fun ((int_view, float_view), (string_view, bool_view)) ->
         {%html|
           <div
             css="
               display: flex;
               flex-direction: column;
               gap: 4px;
             "
           >
             <div
               css="
                 display: flex;
                 gap: 5px;
                 align-items: center;
               "
             >
               an int: %{int_view} a float: %{float_view}
             </div>
             <div
               css="
                 display: flex;
                 gap: 5px;
                 align-items: center;
               "
             >
               a string: %{string_view} a bool: %{bool_view}
             </div>
           </div>
         |})
;;
```

## Form.Typed module

### Records

For this example, we'll build a form for a record type.

Building a form that produces values of the record type requires the use
of [`ppx_typed_fields`](https://github.com/janestreet/ppx_typed_fields),
which you'll need to add to your jbuild. Deriving `typed_fields` will
make a module named `Typed_field` containing a type with a constructor
representing each field in the record it was derived on.

### Variants

We can also do the same for variants with `[@@deriving typed_variants]`:

## Putting it all together

Combining the record and variant forms from before using `Form.both`, we
can create one final form and print the results:

``` ocaml
let view_record_and_variant_form
  : Bonsai.graph @ local -> Vdom.Node.t Bonsai.t
  =
  fun (graph @ local) ->
  let form =
    let%arr record_form = Record.form graph
    and variant_form = Variant.form graph in
    Form.both record_form variant_form
  in
  let%arr form in
  let record_view, variant_view = Form.view form in
  let value = Form.value form in
  let module Output = struct
    type t = Record.t * Variant.t [@@deriving sexp]
  end
  in
  let value_view =
    Output_block.view ~sexp_of:(module Output) ~output:value ()
  in
  Combined_form_demo_layout.view ~record_view ~variant_view ~value_view
;;
```

# Migrating from legacy forms

`Bonsai_web_form.With_automatic_view` used to be the default kind of
forms. However, they were extremely hard to customize. Thankfully,
conversion between the two is easy and can be done with the following
functions:

``` ocaml
val to_manual_form
  :  'a Form.With_automatic_view.t
  -> ('a, Vdom.Node.t) Form.With_manual_view.t

val to_manual_form'
  :  'a Form.With_automatic_view.t Bonsai.t
  -> Bonsai.graph @ local
  -> ('a, Vdom.Node.t) Form.With_manual_view.t

val of_manual_form
  :  ('a, Vdom.Node.t) Form.With_manual_view.t Bonsai.t
  -> Bonsai.graph @ local
  -> 'a Form.With_automatic_view.t Bonsai.t
```

These conversion methods make it easy to start replacing legacy forms
from the bottom-up, the top-down, or a combination of both!

