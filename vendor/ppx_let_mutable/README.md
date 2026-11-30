# ppx_let_mutable

ppx_let_mutable
===============

`let%mutable` binds a mutable variable that works both with and without the
`let mutable` compiler extension:

```ocaml skip
let%mutable x = "foo" in
print_endline [%mutable x];
[%mutable x <- "bar"];
[%mutable x]
```

Within the body of the binding, reads of the mutable variable are written
`[%mutable x]` and writes `[%mutable x <- e]`. Each extension point expands in
place: when JS compiler extensions are available, to a `let mutable` binding, a
variable reference, and a variable assignment; otherwise, to a `ref` binding,
`!x`, and `x := e`.

The variable is not renamed, so in OxCaml a bare `x` also compiles; portable code should
still use `[%mutable x]` so it compiles when the binding expands to a `ref` cell.
