# Small_numbers_shim

A shim to use `int8`, `int16`, `float32`, and their unboxed versions in public-release
libraries.

This library reexports the predef types `int8`, `int16`, `float32`, and `float32_u`. When
extensions are disabled, all the types are exposed abstract instead.
