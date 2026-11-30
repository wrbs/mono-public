# Partial Render Table

`bonsai_web_partial_render_table` implements a reusable table component
that can render a lot of data performantly.

It comes with:

-   Focusable rows and cells, with support for keyboard navigation
-   Stateful cells and a dynamic set of columns
-   Sorting by one or multiple columns
-   Customizable initial column width
-   Reorderable columns

## Why PRT?

For tables that have tens or even hundreds of entries, a simple HTML
table will likely work fine. But with thousands of entries, the sheer
amount of DOM nodes rendered can overwhelm the browser and lead to
stuttering or lag. Partial Render Tables solve this by rendering only
the rows that are visible.

## Client-side PRT vs Server-side PRT

Client-side PRT receives the entire dataset from the server and renders
only the visible range. This saves the cost of rendering the entire
dataset in the DOM, but it still requires fetching and deserializing a
potentially large payload from the server.

Server-side PRT only fetches the data necessary to render the visible
rows. This reduces the amount of data transferred from the server, but
requires significantly more implementation effort and boilerplate.

> If only a small portion of your data changes at a time, you can use
> [`polling_state_rpc`](/docs/how_to/rpcs.md) to fetch only the updated
> data. You will still have to fetch the entire dataset at the
> beginning, but subsequent requests should be relatively small. For
> many apps, polling_state_rpc plus client-side PRT works well.

## Setting up a client-side PRT

### Row Key and Data

Define a `Row_key` module that implements `Comparator`. Each row key
must uniquely and stably identify one logical row across updates,
sorting, and filtering. If a row's key changes, PRT treats the change as
removing one row and adding a new one, which can reset row-local state
and focus.

The row data type (`'data`) can be anything. Most tables use a record
type for `'data`. For example:

``` ocaml
(* Our "row key" type is [Symbol.t], which we implement as a string. *)
module Symbol = String

module Row = struct
  type t =
    { symbol : Symbol.t
    ; price : float
    ; num_owned : int
    ; last_updated : Time_ns.t
    }
  [@@deriving sexp, compare, equal, bin_io, typed_fields]
end
```

Often the row key is stored in the row data.

Next, get a `(Row_key.t, 'data, 'cmp) Map.t Bonsai.t`, which is the data
that powers the PRT. In most real apps, you'll get this data from your
server with a
[`Rpc_effect.Polling_state_rpc.poll`](/docs/how_to/rpcs.md).

### Column IDs and Structure

Define a `Col_id` type. Typically (but not always) this is a variant:

``` ocaml
module Col_id = struct
  module T = struct
    type t =
      | Symbol
      | Price
      | Num_owned
      | Last_updated
    [@@deriving sexp, compare, enumerate]
  end

  include T
  include Comparator.Make (T)
end
```

Create a `Column_structure.t` value that specifies the order and
grouping of columns.

``` ocaml
module Structure = Bonsai_web_partial_render_table.Column_structure

let structure =
  Structure.Group.(
    [ leaf Col_id.Symbol
    ; group
        ~label:(return {%html|Position|})
        [ leaf Col_id.Price; leaf Col_id.Num_owned ]
    ; leaf Col_id.Last_updated
    ]
    |> lift)
;;
```

This can be a flat column structure:

``` ocaml
let structure = Structure.flat Col_id.all
```

Use `Column_structure.flat_dynamic` or `Column_structure.Group_dynamic`
when the structure itself must be a `Bonsai.t`, for example to reorder,
add, remove, or regroup columns with `bonsai_web_reorderable_list`.
However, this creates additional incremental nodes and therefore has
some overhead.

You can also specify initial widths for your columns, and whether they
can be resized by dragging:

``` ocaml
let structure =
  structure
  |> Structure.with_initial_widths
       ~f:
         (Bonsai.return (function
           | Col_id.Symbol -> `Px 75
           | Price -> `Px 100
           | Last_updated -> `Px 150
           | _ -> Structure.default_initial_width))
  |> Structure.with_is_resizable
       ~f:
         (Bonsai.return (function
           | Col_id.Symbol | Price -> true
           | Num_owned | Last_updated -> false))
;;
```

### Rendering Cells and Headers

Specify how the cells and headers should be rendered:

``` ocaml
module Table = Bonsai_web_partial_render_table.Basic

let columns : (Symbol.t, Row.t, Col_id.t) Table.Columns.t =
  Table.Columns.build
    (module Col_id)
    ~columns:structure
    ~render_header:(fun col (_graph @ local) ->
      match%arr col with
      | Symbol -> {%html|Symbol|}
      | Price -> {%html|Price|}
      | Num_owned -> {%html|Num_owned|}
      | Last_updated -> {%html|Last Updated|})
    ~render_cell:
      (Stateful_rows
         (fun _key data (_graph @ local) ->
           let%arr { Row.symbol; price; num_owned; last_updated } = data in
           fun col ->
             match col with
             | Col_id.Symbol -> {%html|#{symbol}|}
             | Price -> {%html|#{sprintf "%.2f" price}|}
             | Num_owned -> {%html|%{num_owned#Int}|}
             | Last_updated -> {%html|%{last_updated#Time_ns}|}))
;;
```

`render_cell` has three modes with different [performance
characteristics](https://github.com/janestreet/bonsai_web_components/blob/oxcaml/partial_render_table/bench/bin/main.ml).

1.  `Pure` uses one renderer for the whole table. It has the lowest
    fixed cost, but any change to state recomputes every cell.
2.  `Stateful_rows` creates one Bonsai computation per row. It costs
    more up front, but lets rows update independently and supports
    row-local state.
3.  `Stateful_cells` creates one computation per cell. It has the
    highest fixed cost, but isolates updates to individual cells.

The right choice depends on update granularity. For example, a table of
counters can use `Pure` with one `Bonsai.state` keyed by
`(Row_key.t * Col_id.t)`. This will use relatively few incremental
nodes, but changing one counter recomputes every cell. Instead, the
table could use `Stateful_rows` and store counters in one `Bonsai.state`
per row that is keyed by `Col_id.t`. This will use more incremental
nodes, but will also limit recomputations.

In the previous section we used `Stateful_rows`, but `Pure` would have
been a better choice. We'll proceed to use `Pure` in later examples.

#### Popovers + Modals

Table cells often open popovers or modals. For popovers, rather than
creating a `Skyline.Popover` for every row or cell, create one popover
and store the corresponding row key in `Bonsai.state` when it opens.
Attach `Skyline.Popover.anchor` to the cell whose `Row_key.t` matches
that state.

### Initializing the Table

With the data and columns defined, construct the table:

``` ocaml
let component ~data (graph @ local) =
  let table =
    Table.component
      (module Symbol)
      ~focus:None
      ~row_height:(Bonsai.return (`Px 30))
      ~columns
      data
      graph
  in
  let%arr { view; _ } = table in
  view
;;
```

### Sorting

`Table.Columns.build` accepts an optional `sorts` function that returns
a `Sort_kind.t option` for each column. A sort kind defines `forward`
and `reverse` comparisons for ascending and descending order
respectively. For reversible comparisons, `Sort_kind.reversible`
generates the descending comparison from the ascending one.

The following example makes every column except `num_owned` sortable.
Passing the function as `~sorts` lets users click a column header to
sort by that column, or Shift-click to sort by multiple columns:

``` ocaml
module Sort_kind = Bonsai_web_partial_render_table.Sort_kind

let sorts (col_id : Col_id.t Bonsai.t) (_graph @ local) =
  let%arr col_id in
  match col_id with
  | Symbol ->
    Some
      (Sort_kind.reversible ~forward:(fun (_a_key, a) (_b_key, b) ->
         [%compare: string] a.Row.symbol b.Row.symbol))
  | Price ->
    Some
      (Sort_kind.reversible ~forward:(fun (_a_key, a) (_b_key, b) ->
         [%compare: float] a.Row.price b.Row.price))
  | Num_owned -> None
  | Last_updated ->
    Some
      (Sort_kind.reversible ~forward:(fun (_a_key, a) (_b_key, b) ->
         [%compare: Time_ns.t] a.Row.last_updated b.Row.last_updated))
;;
```

### Focus

PRT supports row and cell focus. The table returns a focus handle that
you can use to implement keyboard navigation by listening to keyboard
events:

``` ocaml
let component ~data (graph @ local) =
  let table =
    Table.component
      (module Symbol)
      ~focus:
        (Table.Focus.By_cell
           { on_change =
               Bonsai.return (fun (_ : (Symbol.t * Col_id.t) option) ->
                 Effect.Ignore)
           })
      ~row_height:(Bonsai.return (`Px 30))
      ~columns
      data
      graph
  in
  let%arr { view; focus; _ } = table in
  {%html|
   <div
     on_keydown=%{fun kbc ->
       let binding =
         match Browser.Keyboard_code.of_event kbc with
         | ArrowDown | KeyJ -> Some (Table.Focus.By_cell.focus_down focus)
         | ArrowUp | KeyK -> Some (Table.Focus.By_cell.focus_up focus)
         | ArrowLeft | KeyH -> Some (Table.Focus.By_cell.focus_left focus)
         | ArrowRight | KeyL ->
           Some (Table.Focus.By_cell.focus_right focus)
         | PageDown -> Some (Table.Focus.By_cell.page_down focus)
         | PageUp -> Some (Table.Focus.By_cell.page_up focus)
         | Escape -> Some (Table.Focus.By_cell.unfocus focus)
         | Home -> Some (Table.Focus.By_cell.focus_top focus)
         | End -> Some (Table.Focus.By_cell.focus_bottom focus)
         | _ -> None
       in
       match binding with
       | Some b ->
         Browser.Event.prevent_default kbc;
         b
       | None -> Effect.Ignore}
     tabindex=%{
       (* [tabindex=0] allows the wrapper to receive browser focus. *)
       0}
   >
     %{view}
   </div>
  |}
;;
```

In practice, you may want to attach the event-listener attribute higher
in the DOM or use `Vdom.Attr.Global_listeners`.

### Styling

The PRT accepts a `~styling` argument that controls its appearance.

You can configure colors, borders, and fonts explicitly:

``` ocaml
let component ~data (graph @ local) =
  let table =
    Table.component
      (module Symbol)
      ~styling:
        (This_one
           (Bonsai.return
              Bonsai_web_partial_render_table_styling.(
                create
                  { colors =
                      { page_bg = `Hex "#f0f4f8"
                      ; page_fg = `Hex "#333333"
                      ; header_bg = `Hex "#2c3e50"
                      ; header_fg = `Hex "#ecf0f1"
                      ; header_cell_focused_bg = `Hex "#2c3e50"
                      ; header_cell_focused_fg = `Hex "#2980b9"
                      ; row_even_bg = `Hex "#ffffff"
                      ; row_even_fg = `Hex "#333333"
                      ; row_odd_bg = `Hex "#e8eef2"
                      ; row_odd_fg = `Hex "#333333"
                      ; cell_focused_bg = `Hex "#3498db"
                      ; cell_focused_fg = `Hex "#ffffff"
                      ; cell_focused_outline = Some (`Hex "#2980b9")
                      ; row_focused_bg = `Hex "#d6eaf8"
                      ; row_focused_fg = `Hex "#2980b9"
                      ; row_focused_border = `Hex "#2980b9"
                      ; row_of_focused_cell_fg = None
                      ; row_of_focused_cell_bg = None
                      ; header_header_border = `Hex "#34495e"
                      ; body_body_border = `Hex "#bdc3c7"
                      ; header_body_border = `Hex "#7f8c8d"
                      }
                  ; lengths = Params.Lengths.default
                  ; fonts = Params.Fonts.default
                  })))
      ~focus:
        (Table.Focus.By_cell
           { on_change =
               Bonsai.return (fun (_ : (Symbol.t * Col_id.t) option) ->
                 Effect.Ignore)
           })
      ~row_height:(Bonsai.return (`Px 30))
      ~columns
      data
      graph
  in
  let%arr { view; _ } = table in
  view
;;
```

By default, PRT inherits styling from the current
[theme](/docs/archive/theming.md). We recommend passing a `Styling.t`
explicitly because dynamically scoped theming can be difficult to trace.

## Typed Fields

If `Row.t` is a record, derive
[`typed_fields`](https://github.com/janestreet/ppx_typed_fields) and use
the generated packed fields to define a `Col_id.t` that stays in sync
with the record's fields:

``` ocaml
module Col_id = struct
  include Row.Typed_field.Packed
  include Comparator.Make (Row.Typed_field.Packed)
end
```

Use the generated fields to implement `sorts`:

``` ocaml
module Sort_kind = Bonsai_web_partial_render_table.Sort_kind

let sort
  (type a)
  (module S : Comparable with type t = a)
  (field : a Row.Typed_field.t)
  =
  Some
    (Sort_kind.reversible ~forward:(fun (_a_key, a) (_b_key, b) ->
       S.compare (Row.Typed_field.get field a) (Row.Typed_field.get field b)))
;;

let sorts (col_id : Col_id.t Bonsai.t) (_graph @ local) =
  let%arr { f = T field } = col_id in
  match field with
  | Symbol -> sort (module String) field
  | Price -> sort (module Float) field
  | Num_owned -> None
  | Last_updated -> sort (module Time_ns) field
;;
```

The same fields simplify the cell rendering logic:

``` ocaml
module Table = Bonsai_web_partial_render_table.Basic

let columns : (Symbol.t, Row.t, Col_id.t) Table.Columns.t =
  Table.Columns.build
    (module Col_id)
    ~sorts
    ~columns:structure
    ~render_header:(fun col (_graph @ local) ->
      let%arr { f = T field } = col in
      {%html|#{Row.Typed_field.name field}|})
    ~render_cell:
      (Pure
         (return (fun { Col_id.f = T field } _key data ->
            let value = Row.Typed_field.get field data in
            match field with
            | Symbol -> {%html|#{value}|}
            | Price -> {%html|#{sprintf "%.2f" value}|}
            | Num_owned -> {%html|%{value#Int}|}
            | Last_updated -> {%html|%{value#Time_ns}|})))
;;
```

The main drawback is that adding columns that aren't fields in `Row.t`
requires wrapping `Row.Typed_field.Packed.t` and the additional column
IDs in a variant.

## Server-side PRT

Client-side PRTs work well for up to a thousand rows. Past that,
transferring the full dataset can become a performance bottleneck,
especially on initial load.

A server-side PRT sends only the currently viewed range, so its input
type changes from `(Row_key.t, Data.t, 'cmp) Map.t` to
`(Row_key.t, Data.t) Incr_map_collate.Collated.t`. Collation consists of
filtering, sorting, and range-restricting data. `Collated.t` contains
the currently viewed range along with metadata describing the total row
counts before and after filtering and range restriction.

> A server-side table requires a non-trivial amount of additional setup
> and boilerplate. We hope to improve this in the future.

### Protocol Changes

With a client-side PRT, we collate on the client. Our RPC to get data
from the server might just use `unit` for its query type, since we're
fetching everything.

With server-side collation, the RPC will need to provide:

-   Filtering params, if filtering is supported. The type you'll use
    here depends on how you implement filtering. For example, you might
    use a string for matching against one of the fields, a collection of
    rules for how to filter each column, or some other arbitrary
    `Filter_params.t` type.
-   Sorting params, if sorting is supported. If your columns support
    `Asc | Desc | None` sorting, consider using
    `Bonsai_web_partial_render_table_protocol.Stable.Order.V1.t`
-   The currently viewed range of rows. This should probably be a
    `start:int * end:int` tuple or record.

For an RPC query, `Collate_protocol.Collate_params.Stable.V3.t` provides
these parameters and the stable `bin_io` serialization required by the
RPC.

### Client-side Changes

#### Columns

The process of creating columns is mostly the same, except that you need
to use the `Expert` module, and instantiate column sorting state
yourself:

``` ocaml
module Table = Bonsai_web_partial_render_table.Expert

module Col_id = struct
  include Row.Typed_field.Packed
  include Comparator.Make (Row.Typed_field.Packed)
end

module Structure = Bonsai_web_partial_render_table.Column_structure

let component (graph @ local) =
  (* We need to create the sortable state outside of the table. *)
  let sortable_state =
    Table.Columns.Sortable.state ~equal:[%equal: Col_id.t] () graph
  in
  let columns : (Symbol.t, Row.t, Col_id.t) Table.Columns.t =
    Table.Columns.build
      (module Col_id)
      ~columns:(Structure.flat Col_id.all)
      ~render_header:(fun col (_graph @ local) ->
        let%arr ({ f = T field } as col) = col
        and sortable_state in
        Table.Columns.Sortable.Header.Expert.default_click_handler
          ~sortable:true
          ~column_id:col
          sortable_state
          (Table.Columns.Sortable.Header.with_icon
             {%html|#{Row.Typed_field.name field}|}))
      ~render_cell:
        (Pure
           (return (fun { Col_id.f = T field } _key data ->
              let value = Row.Typed_field.get field data in
              match field with
              | Symbol -> {%html|#{value}|}
              | Price -> {%html|#{sprintf "%.2f" value}|}
              | Num_owned -> {%html|%{value#Int}|}
              | Last_updated -> {%html|%{value#Time_ns}|})))
  in
  columns, sortable_state
;;
```

This is because you'll need to send the sort order to the server as part
of your query, so it can collate.

#### Focus

The `~focus` configuration records for `By_row` and `By_cell` have
additional arguments. Because the server owns the full row set, the
client cannot determine whether an off-screen focused row still exists
or what its rank is.

Supply a `key_rank : ('key -> int option Effect.t) Bonsai.t` that
queries the server for the rank of a key, if it exists.
`compute_presence` controls whether `Focus.By_row/cell.focused` returns
`None` for a deleted off-screen row. With `Fn.id`, the `presence` type
is `'key option` for `By_row` and `('key * 'column_id) option` for
`By_cell`. `compute_presence` does not affect the visually focused row
or cell.

#### Query + Table Instantiation

Creating the table is a bit tricky. We need to know how many rows fit on
the screen to build our query, and we need our query to get data, and
render the table. But the table itself reports how many rows fit on the
screen.

Here's how we might get around this:

``` ocaml
    let copied_range, set_copied_range = Bonsai.state (0, 0) graph in
    let query =
      let%arr copied_range and sortable_state and filter_params in
      { Query.filter_params
      ; sort_order = Table.Columns.Sortable.order sortable_state
      ; visible_range = copied_range
      }
    in
    (* In practice, this would probably need some kind of error handling. *)
    let data = fetch_data_polling_rpc query in
    let table =
      Table.component
        (module Symbol)
        ~focus
        ~row_height:(Bonsai.return (`Px 30))
        ~columns
        data
        graph
    in
    let%sub { range = table_range; _ } = table in
    Bonsai.Edge.on_change
      ~trigger:`Before_display
      ~equal:[%equal: int * int]
      table_range
      ~callback:
        (let%arr set_copied_range in
         fun table_range -> set_copied_range table_range)
```

It's unfortunate that syncing state like this is necessary. We are
hoping to improve this in the future.

## Your Table Might Start Empty

The data displayed in your table is probably loaded via an RPC. If you
try to run some side effect (e.g. focusing the first row) via a
`Bonsai.Edge.lifecycle ~on_activate`, this will likely run before the
server has responded with data. Instead, use an `on_change` that detects
the transition from no data to non-empty data, and only focus the first
row if nothing is already focused. Running the effect after every data
update would override the user's current focus.

## Beware Buttons in Tables

A common design pattern is putting an "Actions" column with a bunch of
buttons at the end of your table. This can be dangerous if your table is
dynamic, because content might shift unexpectedly, and you might [click
on the wrong thing](https://web.dev/articles/cls).

Some best practices:

-   Place buttons in a separate "details" pane, which shows up when you
    focus a row.
-   Require a confirmation modal / dialog for important buttons, that
    states which row will be affected.
-   Keyboard-controlled forms that submit on enter are often preferable
    if you **need** to do something dangerous in a table.

