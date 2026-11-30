# ppx_fuelproof

```ocaml
open Base
```

TL;DR: Write `type%fuelproof` to get better error messages around mode-crossing: the error message will point at the field that doesn't cross enough.

Its name is path-dependent and no longer describes what it's best used for.

## Example of better error message

Confusing message without `fuelproof`:

```ocaml
module Confusing = struct
  type t : value mod portable =
    { field1 : int -> int @@ portable
    ; field2 : int -> int
    }
end
```
```mdx-error
Lines 2-5, characters 5-8:
Error: This type definition does not satisfy its kind annotation
         value mod portable,
       because functions are not mod portable.
```

Better error message with `fuelproof`:

```ocaml
module Fuelproof = struct
  type%fuelproof t : value mod portable =
    { field1 : int -> int @@ portable
    ; field2 : int -> int
    }
end
```
```mdx-error
Line 4, characters 18-28:
Error: Bad layout annotation:
         The kind of Base.int -> Base.int is
             value non_float mod aliased immutable
           because it's a function type.
         But the kind of Base.int -> Base.int must be a subkind of
             any mod portable
           because of the annotation on the wildcard _ at line 4, characters 18-28.
```
