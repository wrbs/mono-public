(* We don't want to depend on [Base] in any of our tests because [Base] depends on
   ppx-template. This means any ppx-template changes that break [Base] prevent us from
   viewing tests before things in that library are resolved.

   We mock out all the stubs, functions, and modules we need in tests that we'd typically
   get from libraries like [Float_u], [Int_32], [Base], etc.
*)

include Stdppx
include Ppx_compare_lib.Builtin
include Ppx_sexp_conv_lib.Conv
include Core_stub
