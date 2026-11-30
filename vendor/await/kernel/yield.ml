open! Base
open! Portable_kernel

type t = Sync.t

let of_sync sync = sync
let yield = Sync.yield

let%template create ~yield arg =
  (let sync =
     (Sync.create [@alloc a]) ~yield ~sync:(fun _ -> failwith "Impossible to call") arg
   in
   sync)
  [@exclave_if_stack a]
[@@alloc a = (stack, heap)]
;;

let no_op = create ~yield:Null ()

type yield_every =
  { mutable count_until_yield : int [@atomic]
  ; n : int
  ; sync : Sync.t
  }

let yield_every_step t =
  let counter_value = Atomic.Loc.fetch_and_add [%atomic.loc t.count_until_yield] (-1) in
  if 0 < counter_value
  then
    ( (* This is the expected branch and is intentionally placed first as the compiler
         tends to put it first in the generated code. This way there are likely fewer
         instruction cache misses. *) )
  else (
    Atomic.Loc.add [%atomic.loc t.count_until_yield] t.n;
    yield t.sync)
;;

let yield_every y ~n = exclave_
  if n <= 0
  then raise_s [%message "yield_every got nonpositive count" (n : int)]
  else if n = 1
  then y
  else
    (create [@alloc stack])
      ~yield:(This yield_every_step)
      (stack_ { count_until_yield = n - 1; n; sync = y })
;;
