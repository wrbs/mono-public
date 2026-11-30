open! Base
open Io

type t =
  #{ concurrent : Io.t Concurrent_kernel.t
   ; io : Io.t
   }

type 'scope_ctx spawn =
  #{ spawn : ('scope_ctx, Io.t) Concurrent_kernel.Spawn.t
   ; io : Io.t
   }
