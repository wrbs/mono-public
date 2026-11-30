open! Core
open! Import
open! Bonsai_test
open! Bonsai.Let_syntax
module Effect = Bonsai.Effect

let%expect_test "REGRESSION: a stale stitch action whose key has no multi-model entry is \
                 dropped"
  =
  (* [gather_bind.ml]'s [apply_action] drops a stale action -- one injected by a previous,
     no-longer-active incarnation of [f key] -- when its type-ids don't match the
     multi-model entry for [key]. When the key has _no_ entry (every sub-model is at its
     default), the type-ids are compared against the live incarnation's [Computation.info]
     (smuggled through the computation's input) instead. This test used to crash: the
     stale action was applied, its model was stored under the stale incarnation's
     type-ids, and the next stabilization raised [Meta.Model.Type_id.Fail]. *)
  let bound = Bonsai.Expert.Var.create 0 in
  let component graph =
    Bonsai.stitch (module Int) (Bonsai.Expert.Var.value bound) graph ~f:(fun key graph ->
      let model, inject =
        Bonsai.state_machine
          ~sexp_of_model:[%sexp_of: Int.t]
          ~sexp_of_action:[%sexp_of: Int.t]
          ~default_model:0
          ~apply_action:(fun _context model increment ->
            print_s [%message "apply_action ran" (key : int) (increment : int)];
            model + increment)
          graph
      in
      let%arr model and inject in
      key, model, inject)
  in
  let module H = struct
    type t = int * int * (int -> unit Effect.t)
    type incoming = Nothing.t

    let view (key, model, _) = [%string "%{key#Int}: %{model#Int}"]
    let incoming _ = Nothing.unreachable_code
  end
  in
  let handle = Handle.create (module H) component in
  Handle.show handle;
  [%expect {| 0: 0 |}];
  (* Capture an inject from the first incarnation of [f 0]. The state machine is still at
     its default model, so key 0 has no multi-model entry. *)
  let _, _, stale_inject = Handle.last_result handle in
  (* Move [bound] away from 0 and back. The intervening [Handle.show] stabilizes, so [f 0]
     is re-gathered with fresh type-ids, making [stale_inject]'s actions stale. *)
  Bonsai.Expert.Var.set bound 1;
  Handle.show handle;
  [%expect {| 1: 0 |}];
  Bonsai.Expert.Var.set bound 0;
  Handle.show handle;
  [%expect {| 0: 0 |}];
  (* The stale action is dropped ([apply_action] never runs) and the app keeps working. *)
  Effect.Expert.handle (stale_inject 1) ~on_exn:Base.raise;
  Handle.show handle;
  [%expect
    {|
    ("an action inside of Bonsai.stitch has been dropped because the computation is no longer active"
     (bound 0) (action (Leaf_static 1)))
    0: 0
    |}];
  let _, _, live_inject = Handle.last_result handle in
  Effect.Expert.handle (live_inject 5) ~on_exn:Base.raise;
  Handle.show handle;
  [%expect
    {|
    ("apply_action ran"
      (key       0)
      (increment 5))
    0: 5
    |}]
;;
