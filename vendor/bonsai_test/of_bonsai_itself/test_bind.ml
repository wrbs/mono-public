open! Core
open! Import
open! Bonsai_test
open! Bonsai.Let_syntax
module Effect = Bonsai.Effect
module Private = Bonsai.Private

let computation_skeleton computation =
  computation
  |> Private.Skeleton.Computation.of_computation
  |> Private.Skeleton.Computation.sanitize_for_testing
;;

let print_computation computation =
  computation
  |> computation_skeleton
  |> Private.Skeleton.Computation.minimal_sexp_of_t
  |> print_s
;;

let print_computation_inputs computation =
  computation
  |> computation_skeleton
  |> Private.Skeleton.Computation.inputs
  |> List.iter ~f:(fun input ->
    input |> Private.Skeleton.Value.minimal_sexp_of_t |> print_s)
;;

let%expect_test "bind to select a Bonsai.t" =
  let module T = struct
    type t =
      { which : int
      ; result : string
      ; set_which : int -> unit Effect.t
      ; set_state : string -> unit Effect.t
      }
    [@@deriving sexp_of]
  end
  in
  let component graph =
    let which, set_which = Bonsai.state 0 graph in
    let%sub result, set_state =
      Bonsai.stitch (module Int) which graph ~f:(fun x graph ->
        let default_model = "state:" ^ Int.to_string (x * 2) in
        let value, inject = Bonsai.state default_model graph in
        Bonsai.both value inject)
    in
    let%arr which and result and set_state and set_which in
    { T.which; result; set_state; set_which }
  in
  let module H = struct
    type t = T.t

    type incoming =
      | Set_which of int
      | Set_state of string

    let view { T.which; result; _ } = [%string {|%{which#Int}: %{result}|}]

    let incoming { T.set_which; set_state; _ } = function
      | Set_which i -> set_which i
      | Set_state s -> set_state s
    ;;
  end
  in
  let handle = Handle.create (module H) component in
  Handle.show handle;
  [%expect {| 0: state:0 |}];
  Handle.do_actions handle [ Set_which 2 ];
  Handle.show handle;
  [%expect {| 2: state:4 |}];
  Handle.do_actions handle [ Set_state "hello world" ];
  Handle.show handle;
  [%expect {| 2: hello world |}];
  Handle.do_actions handle [ Set_which 0 ];
  Handle.show handle;
  [%expect {| 0: state:0 |}];
  Handle.do_actions handle [ Set_which 2 ];
  Handle.show handle;
  [%expect {| 2: hello world |}]
;;

(* Without the [set_cutoff] call in [gather_bind.ml]'s [run] function, changing the model
   of a computation built inside of [bind] would cause [f] to re-run. *)
let%expect_test "model changes do not rebuild the selected computation" =
  let opaque_unit = Bonsai.Expert.Var.create () in
  let component graph =
    Bonsai.stitch
      (module Unit)
      (Bonsai.Expert.Var.value opaque_unit)
      graph
      ~f:(fun () graph ->
        print_endline "running bind body";
        let _count, increment = Bonsai.state' 0 graph in
        let%arr increment in
        increment (fun x -> x + 1))
  in
  let module Result_spec = struct
    type t = unit Effect.t
    type incoming = unit

    let view (_ : t) = ""
    let incoming effect () = effect
  end
  in
  let handle = Handle.create (module Result_spec) component in
  Handle.recompute_view_until_stable handle;
  [%expect {| running bind body |}];
  Handle.do_actions handle [ () ];
  Handle.recompute_view_until_stable handle;
  [%expect {| |}]
;;

let%expect_test "Mutation Test: pollute stabilization tracker" =
  (* A bug in the action stabilization tracker could cause an action from one bind
     component to be applied to another component, causing a crash in a type_equal check. *)
  let branch = Bonsai.Expert.Var.create false in
  let component graph =
    Bonsai.stitch
      (module Bool)
      (Bonsai.Expert.Var.value branch)
      graph
      ~f:(fun branch graph ->
        if branch
        then (
          let _state, set_state = Bonsai.state 0 graph in
          let%arr set_state in
          set_state 1)
        else (
          let _state, set_state = Bonsai.state 0 graph in
          let%arr set_state in
          set_state 2))
  in
  let module Result_spec = struct
    type t = unit Effect.t
    type incoming = unit

    let view (_ : t) = ""
    let incoming effect () = effect
  end
  in
  let handle = Handle.create (module Result_spec) component in
  Handle.do_actions handle [ () ];
  Bonsai.Expert.Var.set branch true;
  Handle.show handle;
  Handle.do_actions handle [ () ];
  Handle.show handle
;;

let%expect_test "Bonsai.map in bind callback preserves sharing" =
  let input = Bonsai.Expert.Var.create 1 in
  let component graph =
    Bonsai.stitch (module Unit) (Bonsai.return ()) graph ~f:(fun () _graph ->
      let mapped =
        Bonsai.map (Bonsai.Expert.Var.value input) ~f:(fun value ->
          print_endline "mapping input";
          value)
      in
      Bonsai.map2 mapped mapped ~f:( + ))
  in
  let handle = Handle.create (Result_spec.sexp (module Int)) component in
  [%expect {| mapping input |}];
  Handle.show handle;
  [%expect {| 2 |}];
  Bonsai.Expert.Var.set input 2;
  Handle.show handle;
  [%expect
    {|
    mapping input
    4
    |}]
;;

let%expect_test "bind actions retain their branch and inner sexp" =
  let selected = Bonsai.Expert.Var.create "a" in
  let component graph =
    Bonsai.stitch
      (module String)
      (Bonsai.Expert.Var.value selected)
      graph
      ~f:(fun (_ : string) graph ->
        let model, inject =
          Bonsai.state_machine
            ~sexp_of_action:Int.sexp_of_t
            ~default_model:0
            ~apply_action:(fun _ model action -> model + action)
            graph
        in
        Bonsai.both model inject)
  in
  let module Result_spec = struct
    type t = int * (int -> unit Effect.t)
    type incoming = int

    let view (model, _) = Int.to_string model
    let incoming (_, inject) action = inject action
  end
  in
  let handle = Handle.create (module Result_spec) component in
  Handle.print_actions handle;
  Handle.show handle;
  [%expect {| 0 |}];
  let _, inject_a = Handle.last_result handle in
  Bonsai.Expert.Var.set selected "b";
  Handle.show handle;
  [%expect {| 0 |}];
  Ui_effect.Expert.handle (inject_a 5) ~on_exn:Base.raise;
  Handle.show handle;
  [%expect
    {|
    ("Processed action" (action (Bind (Leaf_static 5))))
    0
    |}];
  Handle.do_actions handle [ 7 ];
  Handle.show handle;
  [%expect
    {|
    ("Processed action" (action (Bind (Leaf_static 7))))
    7
    |}];
  Bonsai.Expert.Var.set selected "a";
  Handle.show handle;
  [%expect {| 5 |}]
;;

let%expect_test "bind keeps typed state per key and resets inactive keys" =
  let module T = struct
    type t =
      { key : string
      ; value : string
      ; set_key : string -> unit Effect.t
      ; update : unit Effect.t
      ; reset : unit Effect.t
      }

    type incoming =
      | Set_key of string
      | Update
      | Reset

    let view { key; value; _ } = [%string "%{key}: %{value}"]

    let incoming { set_key; update; reset; _ } = function
      | Set_key key -> set_key key
      | Update -> update
      | Reset -> reset
    ;;
  end
  in
  let component graph =
    let key, set_key = Bonsai.state "numbers" graph in
    let result, reset =
      Bonsai.with_model_resetter graph ~f:(fun graph ->
        Bonsai.stitch (module String) key graph ~f:(fun key graph ->
          match key with
          | "numbers" ->
            let value, update = Bonsai.state' 0 graph in
            let%arr value and update in
            Int.to_string value, update Int.succ
          | key ->
            let value, update = Bonsai.state' [%string "%{key}-default"] graph in
            let%arr value and update in
            value, update (fun value -> value ^ "!")))
    in
    let%sub value, update = result in
    let%arr key and value and set_key and update and reset in
    { T.key; value; set_key; update; reset }
  in
  let handle = Handle.create (module T) component in
  Handle.show handle;
  [%expect {| numbers: 0 |}];
  Handle.do_actions handle [ Update ];
  Handle.show handle;
  [%expect {| numbers: 1 |}];
  Handle.do_actions handle [ Set_key "letters" ];
  Handle.show handle;
  [%expect {| letters: letters-default |}];
  Handle.do_actions handle [ Update ];
  Handle.show handle;
  [%expect {| letters: letters-default! |}];
  Handle.do_actions handle [ Set_key "numbers" ];
  Handle.show handle;
  [%expect {| numbers: 1 |}];
  Handle.do_actions handle [ Reset ];
  Handle.show handle;
  [%expect {| numbers: 0 |}];
  Handle.do_actions handle [ Set_key "letters" ];
  Handle.show handle;
  [%expect {| letters: letters-default |}]
;;

let%expect_test "constant folding selects and recursively folds a constant bind" =
  let computation graph =
    Bonsai.stitch (module Int) (Bonsai.return 41) graph ~f:(fun bound _graph ->
      let%arr one = Bonsai.return 1 in
      bound + one)
  in
  Private.top_level_handle computation
  |> Private.Constant_fold.constant_fold
  |> print_computation;
  [%expect {| (Return (value Constant)) |}]
;;

let%expect_test "constant folding propagates an exception from a bind's bound value" =
  let bound =
    Private.Value.return_exn (Failure "bound failed") |> Private.conceal_value
  in
  let computation graph =
    Bonsai.stitch (module Int) bound graph ~f:(fun (_ : int) _graph ->
      failwith "bind body should not be built")
  in
  Private.top_level_handle computation
  |> Private.Constant_fold.constant_fold
  |> print_computation;
  [%expect {| (Return (value Exception)) |}]
;;

module%test Profiling = struct
  let profile_bind_branches () =
    let branch = Bonsai.Expert.Var.create false in
    let branch_position branch =
      { Source_code_position.pos_fname = Bool.to_string branch
      ; pos_lnum = 0
      ; pos_bol = 0
      ; pos_cnum = 0
      }
    in
    let component graph =
      Bonsai.stitch
        (module Bool)
        (Bonsai.Expert.Var.value branch)
        graph
        ~f:(fun branch graph ->
          let _state, set_state = Bonsai.state ~here:(branch_position branch) 0 graph in
          let%arr set_state in
          branch, set_state)
    in
    let events = Queue.create () in
    let component =
      let computation =
        Bonsai.Private.top_level_handle component
        |> Bonsai.Private.Instrumentation.For_testing.instrument_for_profiling
             ~start_timer:(fun event -> Queue.enqueue events event)
             ~stop_timer:ignore
      in
      fun graph -> Bonsai.Private.perform graph computation
    in
    let module Result_spec = struct
      type t = bool * (int -> unit Effect.t)
      type incoming = int

      let view (branch, _) = Bool.to_string branch
      let incoming (_, set_state) state = set_state state
    end
    in
    let handle = Handle.create (module Result_spec) component in
    Handle.do_actions handle [ 1 ];
    Bonsai.Expert.Var.set branch true;
    Handle.recompute_view handle;
    Handle.do_actions handle [ 2 ];
    Handle.recompute_view handle;
    Queue.to_list events
    |> List.filter_map ~f:(fun { node_id; metadata; here } ->
      match metadata with
      | Apply_action _ ->
        Some
          ( here.Source_code_position.pos_fname
          , Bonsai.Private.Instrumentation.Profiled_event.Node_id.to_string node_id )
      | Map _ | Assoc_by | Incr_compute -> None)
  ;;

  let%expect_test "profiling transforms every selected computation" =
    profile_bind_branches () |> List.iter ~f:(fun (branch, _) -> print_endline branch);
    [%expect
      {|
      false
      true
      |}]
  ;;

  let%expect_test "REGRESSION: profiling uses distinct node paths for bind branches" =
    let has_distinct_node_ids =
      match profile_bind_branches () with
      | [ (_, first); (_, second) ] -> not (String.equal first second)
      | _ -> false
    in
    print_s [%sexp (has_distinct_node_ids : bool)];
    [%expect {| true |}]
  ;;
end

let%expect_test "stabilization tracker refreshes and prunes bind branches" =
  let branch = Bonsai.Expert.Var.create 1 in
  let dynamic_input = Bonsai.Expert.Var.create () in
  let component graph =
    Bonsai.stitch
      (module Int)
      (Bonsai.Expert.Var.value branch)
      graph
      ~f:(fun _branch graph ->
        let _model, inject_static =
          Bonsai.state_machine
            ~default_model:0
            ~apply_action:(fun _context model () -> model + 1)
            graph
        in
        let _model, inject_dynamic =
          Bonsai.state_machine_with_input
            ~default_model:0
            ~apply_action:(fun _context _input model () -> model + 1)
            (Bonsai.Expert.Var.value dynamic_input)
            graph
        in
        let%arr inject_static and inject_dynamic in
        Effect.Many [ inject_static (); inject_dynamic () ])
  in
  let module Result_spec = struct
    type t = unit Effect.t
    type incoming = unit

    let view (_ : t) = ""
    let incoming effect () = effect
  end
  in
  let handle = Handle.create (module Result_spec) component in
  Handle.recompute_view handle;
  Handle.do_actions handle [ () ];
  Handle.recompute_view handle;
  Bonsai.Expert.Var.set branch 2;
  Handle.recompute_view handle;
  let stale_branch_injection = Handle.last_result handle in
  Handle.do_actions handle [ () ];
  Handle.recompute_view handle;
  Bonsai.Expert.Var.set branch 1;
  Handle.recompute_view handle;
  let num_generations_for_pruning =
    Bonsai.Private.Stabilization_tracker.For_testing.num_generations_for_pruning
  in
  Handle.do_actions handle (List.init (2 * num_generations_for_pruning) ~f:(fun _ -> ()));
  Handle.recompute_view handle;
  print_endline "After pruning:";
  Handle.print_stabilization_tracker_stats handle;
  [%expect
    {|
    After pruning:
    ((stabilizations_before_actions 5402)
     (stabilizations_caused_by_var_changes 0) (stabilizations_skipped 5402)
     (prunes_run 2) (branches_pruned 1))
    |}];
  Effect.Expert.handle stale_branch_injection ~on_exn:Base.raise;
  Handle.recompute_view handle;
  print_endline "After stale action delivery:";
  Handle.print_stabilization_tracker_stats handle;
  [%expect
    {|
    After stale action delivery:
    ((stabilizations_before_actions 5403)
     (stabilizations_caused_by_var_changes 0) (stabilizations_skipped 5403)
     (prunes_run 2) (branches_pruned 1))
    |}]
;;

(* Previously, a live action hitting a stale trie entry logged a spurious drop and left
   the subtree permanently untracked. *)
let%expect_test "REGRESSION: live stitch action hits a stale stabilization tracker entry" =
  let module T = struct
    type t =
      { which : int
      ; state : int
      ; set_which : int -> unit Effect.t
      ; set_state : int -> unit Effect.t
      ; inject_dynamic : unit Effect.t
      }
  end
  in
  let component graph =
    let which, set_which = Bonsai.state 0 graph in
    let%sub state, set_state, inject_dynamic =
      Bonsai.stitch (module Int) which graph ~f:(fun _ graph ->
        let value, inject = Bonsai.state ~equal:[%equal: int] 0 graph in
        let _model, inject_dynamic =
          Bonsai.state_machine_with_input
            ~default_model:0
            ~apply_action:(fun _context _input model () -> model + 1)
            value
            graph
        in
        let%arr value and inject and inject_dynamic in
        value, inject, inject_dynamic ())
    in
    let%arr which and state and set_state and set_which and inject_dynamic in
    { T.which; state; set_state; set_which; inject_dynamic }
  in
  let module H = struct
    type t = T.t

    type incoming =
      | Set_which of int
      | Set_state of int
      | Dynamic

    let view { T.which; state; _ } = [%string {|%{which#Int}: %{state#Int}|}]

    let incoming { T.set_which; set_state; inject_dynamic; _ } = function
      | Set_which i -> set_which i
      | Set_state i -> set_state i
      | Dynamic -> inject_dynamic
    ;;
  end
  in
  let handle = Handle.create (module H) component in
  Handle.print_stabilizations handle;
  Handle.show handle;
  [%expect {| 0: 0 |}];
  Handle.do_actions handle [ Set_state 1; Dynamic ];
  Handle.show handle;
  [%expect
    {|
    skipped stabilization
    stabilized
    0: 1
    |}];
  Handle.do_actions handle [ Set_which 2 ];
  Handle.show handle;
  [%expect
    {|
    skipped stabilization
    2: 0
    |}];
  Handle.do_actions handle [ Set_state 5 ];
  Handle.show handle;
  [%expect
    {|
    skipped stabilization
    2: 5
    |}];
  (* Returning to default evicts the multi-model entry and its gathered-info cache, but
     leaves the trie entry. *)
  Handle.do_actions handle [ Set_state 0 ];
  Handle.show handle;
  [%expect
    {|
    skipped stabilization
    2: 0
    |}];
  (* The intervening [Handle.show] forces key 2 to leave and re-gather with fresh
     type-ids, making the trie entry stale. *)
  Handle.do_actions handle [ Set_which 0 ];
  Handle.show handle;
  [%expect
    {|
    skipped stabilization
    0: 1
    |}];
  Handle.do_actions handle [ Set_which 2 ];
  Handle.show handle;
  [%expect
    {|
    skipped stabilization
    2: 0
    |}];
  Handle.do_actions handle [ Set_state 3 ];
  Handle.show handle;
  [%expect
    {|
    skipped stabilization
    2: 3
    |}];
  Handle.do_actions handle [ Set_state 7; Dynamic ];
  Handle.show handle;
  [%expect
    {|
    skipped stabilization
    stabilized
    2: 7
    |}]
;;

let%expect_test "REGRESSION: stale stitch action between live actions must not erase \
                 live generation marks"
  =
  let module T = struct
    type t =
      { which : int
      ; a : int
      ; c : int
      ; set_which : int -> unit Effect.t
      ; set_a : int -> unit Effect.t
      ; set_c : int -> unit Effect.t
      ; inject_dynamic : unit Effect.t
      }
  end
  in
  let component graph =
    let which, set_which = Bonsai.state 0 graph in
    let%sub a, set_a, c, set_c, inject_dynamic =
      Bonsai.stitch (module Int) which graph ~f:(fun _ graph ->
        let a, set_a = Bonsai.state ~equal:[%equal: int] 0 graph in
        let _model, inject_dynamic =
          Bonsai.state_machine_with_input
            ~default_model:0
            ~apply_action:(fun _context input model () ->
              print_s
                [%message
                  "dynamic action applied" (input : int Bonsai.Computation_status.t)];
              model + 1)
            a
            graph
        in
        let c, set_c = Bonsai.state ~equal:[%equal: int] 0 graph in
        let%arr a and set_a and c and set_c and inject_dynamic in
        a, set_a, c, set_c, inject_dynamic ())
    in
    let%arr which and a and c and set_which and set_a and set_c and inject_dynamic in
    { T.which; a; c; set_which; set_a; set_c; inject_dynamic }
  in
  let stale_result = ref None in
  let module H = struct
    type t = T.t

    type incoming =
      | Set_which of int
      | Set_a of int
      | Set_c of int
      | Stale_set_c of int
      | Dynamic

    let view { T.which; a; c; _ } = [%string {|%{which#Int}: a=%{a#Int} c=%{c#Int}|}]

    let incoming { T.set_which; set_a; set_c; inject_dynamic; _ } = function
      | Set_which i -> set_which i
      | Set_a i -> set_a i
      | Set_c i -> set_c i
      | Stale_set_c i -> (Option.value_exn !stale_result).T.set_c i
      | Dynamic -> inject_dynamic
    ;;
  end
  in
  let handle = Handle.create (module H) component in
  Handle.print_stabilizations handle;
  Handle.show handle;
  [%expect {| 0: a=0 c=0 |}];
  Handle.do_actions handle [ Set_which 2 ];
  Handle.show handle;
  [%expect
    {|
    skipped stabilization
    2: a=0 c=0
    |}];
  stale_result := Some (Handle.last_result handle);
  (* All models are at default, so no gathered info is cached. The intervening
     [Handle.show] forces key 2 to leave and re-gather, invalidating [stale_result]. *)
  Handle.do_actions handle [ Set_which 0 ];
  Handle.show handle;
  [%expect
    {|
    skipped stabilization
    0: a=0 c=0
    |}];
  Handle.do_actions handle [ Set_which 2 ];
  Handle.show handle;
  [%expect
    {|
    skipped stabilization
    2: a=0 c=0
    |}];
  (* The first three actions are static, with no intervening stabilization. [Set_c] is
     unrelated to [Dynamic]: naive replacement on both mismatches would restore the live
     type-id but lose [Set_a]'s mark, hiding the conflict. *)
  Handle.do_actions handle [ Set_a 9; Stale_set_c 5; Set_c 1; Dynamic ];
  Handle.show handle;
  [%expect
    {|
    skipped stabilization
    skipped stabilization
    ("an action inside of Bonsai.stitch has been dropped because the computation is no longer active"
     (bound 2) (action (Sub_into (Leaf_static <opaque>))))
    skipped stabilization
    stabilized
    ("dynamic action applied" (input (Active 9)))
    2: a=9 c=1
    |}]
;;

let%expect_test "switching keys updates lifecycles and paths" =
  let bound = Bonsai.Expert.Var.create 0 in
  let component graph =
    Bonsai.stitch (module Int) (Bonsai.Expert.Var.value bound) graph ~f:(fun key graph ->
      let path = Bonsai.path_id graph in
      Bonsai.Edge.lifecycle
        ~on_activate:
          (let%arr path in
           Effect.print_s [%message "activate" (key : int) (path : string)])
        ~on_deactivate:
          (let%arr path in
           Effect.print_s [%message "deactivate" (key : int) (path : string)])
        graph;
      let%arr path in
      key, path)
  in
  let handle =
    Handle.create
      (Result_spec.sexp
         (module struct
           type t = int * string [@@deriving sexp_of]
         end))
      component
  in
  Handle.show handle;
  [%expect
    {|
    (activate (key 0) (path bonsai_path_da_x))
    (0 bonsai_path_da_x)
    |}];
  Bonsai.Expert.Var.set bound 1;
  Handle.show handle;
  [%expect
    {|
    (deactivate (key 0) (path bonsai_path_da_x))
    (activate (key 1) (path bonsai_path_db_x))
    (1 bonsai_path_db_x)
    |}];
  Bonsai.Expert.Var.set bound 0;
  Handle.show handle;
  [%expect
    {|
    (deactivate (key 1) (path bonsai_path_db_x))
    (activate (key 0) (path bonsai_path_da_x))
    (0 bonsai_path_da_x)
    |}]
;;

let%expect_test "the comparator determines bind key identity" =
  let module By_absolute_value = struct
    module T = struct
      type t = int [@@deriving sexp_of]

      let compare a b = Int.compare (Int.abs a) (Int.abs b)
    end

    include T
    include Comparator.Make (T)
  end
  in
  let bound = Bonsai.Expert.Var.create 1 in
  let calls = ref 0 in
  let component graph =
    Bonsai.stitch
      (module By_absolute_value)
      (Bonsai.Expert.Var.value bound)
      graph
      ~f:(fun key _graph ->
        Int.incr calls;
        Bonsai.return key)
  in
  let handle = Handle.create (Result_spec.sexp (module Int)) component in
  Handle.show handle;
  print_s [%message (!calls : int)];
  [%expect
    {|
    1
    (!calls 1)
    |}];
  Bonsai.Expert.Var.set bound (-1);
  Handle.show handle;
  print_s [%message (!calls : int)];
  [%expect
    {|
    1
    (!calls 1)
    |}]
;;

let%expect_test "static actions to an inactive bind key receive active input" =
  (* In a previous version of [gather_bind.ml] a faulty cutoff on the gathered model could
     cause the inactive action to be sent to the [apply_action] for a different key. *)
  let module Action = struct
    type t = int [@@deriving sexp_of]
  end
  in
  let bound = Bonsai.Expert.Var.create 0 in
  let component graph =
    Bonsai.stitch (module Int) (Bonsai.Expert.Var.value bound) graph ~f:(fun key graph ->
      let model, inject =
        Bonsai.state_machine_with_input
          ~sexp_of_model:[%sexp_of: Int.t]
          ~equal:[%equal: Int.t]
          ~sexp_of_action:[%sexp_of: Action.t]
          ~default_model:0
          ~apply_action:(fun context input model remaining ->
            print_s [%message (key : int) (input : int Bonsai.Computation_status.t)];
            if remaining > 1
            then
              Bonsai.Apply_action_context.schedule_event
                context
                (Bonsai.Apply_action_context.inject context (remaining - 1));
            model + 1)
          (Bonsai.return key)
          graph
      in
      let%arr model and inject in
      key, model, inject)
  in
  let module H = struct
    type t = int * int * (Action.t -> unit Effect.t)
    type incoming = Nothing.t

    let view (key, model, _) = [%string "%{key#Int}: %{model#Int}"]
    let incoming _ = Nothing.unreachable_code
  end
  in
  let handle = Handle.create (module H) component in
  Handle.show handle;
  [%expect {| 0: 0 |}];
  (let _, _, inject_zero = Handle.last_result handle in
   Bonsai.Expert.Var.set bound 1;
   Handle.show handle;
   [%expect {| 1: 0 |}];
   Ui_effect.Expert.handle (inject_zero 2) ~on_exn:Base.raise;
   Handle.show handle;
   [%expect
     {|
     ((key 0) (input (Active 0)))
     ((key 0) (input (Active 0)))
     1: 0
     |}]);
  Bonsai.Expert.Var.set bound 0;
  Handle.show handle;
  [%expect {| 0: 2 |}]
;;

let%expect_test "REGRESSION: constant folding uses simplified bound input even when the \
                 body can't be simplified"
  =
  (* in a previous version of the constant folding code, if the body couldn't be
     simplified, then the [bound] value wasn't simplified either. This has been fixed. *)
  let dynamic = Bonsai.Expert.Var.create 1 in
  let bound =
    (let%map dynamic = Bonsai.Expert.Var.value dynamic
     and constant = Bonsai.return 2 in
     dynamic + constant)
    [@alert "-for_ppx_bonsai"]
  in
  let computation graph =
    Bonsai.stitch (module Int) bound graph ~f:(fun bound _graph -> Bonsai.return bound)
  in
  Private.top_level_handle computation
  |> Private.Constant_fold.constant_fold
  |> print_computation_inputs;
  [%expect {| (Mapn (inputs ((Mapn (inputs (Incr Constant)))))) |}]
;;

module%test Model_resetting = struct
  [@@@alert "-rampantly_nondeterministic"]

  let%expect_test "reset resets every previously visited key" =
    let bound = Bonsai.Expert.Var.create 0 in
    let component graph =
      let result, reset =
        Bonsai.with_model_resetter
          ~f:(fun graph ->
            Bonsai.stitch
              (module Int)
              (Bonsai.Expert.Var.value bound)
              graph
              ~f:(fun key graph ->
                let model, set_model =
                  Bonsai.state ~sexp_of_model:[%sexp_of: int] 0 graph
                in
                let%arr model and set_model in
                key, model, set_model))
          graph
      in
      let%sub key, model, set_model = result in
      let%arr key and model and set_model and reset in
      key, model, set_model, reset
    in
    let module H = struct
      type t = int * int * (int -> unit Effect.t) * unit Effect.t

      type incoming =
        | Set of int
        | Reset

      let view (key, model, _, _) = [%string "%{key#Int}: %{model#Int}"]

      let incoming (_, _, set_model, reset) = function
        | Set model -> set_model model
        | Reset -> reset
      ;;
    end
    in
    let handle = Handle.create (module H) component in
    Handle.show handle;
    Handle.show_model handle;
    [%expect
      {|
      0: 0
      ()
      |}];
    Handle.do_actions handle [ Set 10 ];
    Bonsai.Expert.Var.set bound 1;
    Handle.show handle;
    Handle.show_model handle;
    [%expect
      {|
      1: 0
      ((0 10))
      |}];
    Handle.do_actions handle [ Set 20; Reset ];
    Handle.show handle;
    Handle.show_model handle;
    [%expect
      {|
      1: 0
      ()
      |}];
    Bonsai.Expert.Var.set bound 0;
    Handle.show handle;
    Handle.show_model handle;
    [%expect
      {|
      0: 0
      ()
      |}]
  ;;

  let%expect_test "reset doesn't do anything when custom resetter function doesn't reset \
                   to default"
    =
    let bound = Bonsai.Expert.Var.create 0 in
    let component graph =
      let result, reset =
        Bonsai.with_model_resetter
          ~f:(fun graph ->
            Bonsai.stitch
              (module Int)
              (Bonsai.Expert.Var.value bound)
              graph
              ~f:(fun _ graph ->
                let _, set_model =
                  Bonsai.state ~reset:Fn.id ~sexp_of_model:[%sexp_of: int] 0 graph
                in
                set_model))
          graph
      in
      let%sub set_model = result in
      let%arr set_model and reset in
      set_model, reset
    in
    let module H = struct
      type t = (int -> unit Effect.t) * unit Effect.t

      type incoming =
        | Set of int
        | Reset

      let view _ = ""

      let incoming (set_model, reset) = function
        | Set model -> set_model model
        | Reset -> reset
      ;;
    end
    in
    let handle = Handle.create (module H) component in
    Handle.show_model handle;
    [%expect {| () |}];
    Handle.do_actions handle [ Set 10 ];
    Bonsai.Expert.Var.set bound 1;
    Handle.show_model handle;
    [%expect {| ((0 10)) |}];
    Handle.do_actions handle [ Set 20; Reset ];
    Handle.show_model handle;
    [%expect
      {|
      ((0 10)
       (1 20))
      |}];
    Bonsai.Expert.Var.set bound 0;
    Handle.show_model handle;
    [%expect
      {|
      ((0 10)
       (1 20))
      |}]
  ;;

  let%expect_test "the cached [Computation.packed_info] doesn't interfere with [assoc] \
                   cleaning up its models"
    =
    let bound = Bonsai.Expert.Var.create 0 in
    let component graph =
      Bonsai.assoc
        (module Int)
        (opaque_const_value (Int.Map.of_alist_exn [ 0, (); 1, (); 2, () ]))
        graph
        ~f:(fun _key _data graph ->
          Bonsai.stitch
            (module Int)
            (Bonsai.Expert.Var.value bound)
            graph
            ~f:(fun _ graph ->
              let _, set_model =
                Bonsai.state
                  ~equal:[%equal: string]
                  ~sexp_of_model:[%sexp_of: string]
                  ""
                  graph
              in
              set_model))
    in
    let module H = struct
      type t = (string -> unit Effect.t) Int.Map.t
      type incoming = Set of int * string

      let view _ = ""
      let incoming map_of_setters (Set (i, s)) = (Map.find_exn map_of_setters i) s
    end
    in
    let handle = Handle.create (module H) component in
    Handle.show_model handle;
    [%expect {| () |}];
    Handle.do_actions handle [ Set (1, "hello") ];
    Bonsai.Expert.Var.set bound 1;
    Handle.show_model handle;
    [%expect {| ((1 ((0 hello)))) |}];
    Handle.do_actions handle [ Set (1, "world") ];
    Handle.show_model handle;
    [%expect
      {|
      ((
        1 (
          (0 hello)
          (1 world))))
      |}];
    Handle.do_actions handle [ Set (1, "") ];
    Bonsai.Expert.Var.set bound 0;
    Handle.show_model handle;
    [%expect {| ((1 ((0 hello)))) |}];
    Handle.do_actions handle [ Set (1, "") ];
    Bonsai.Expert.Var.set bound 0;
    Handle.show_model handle;
    [%expect {| () |}]
  ;;
end

let%expect_test "REGRESSION: [Transform.map] visits a bind's bound value and keeps the \
                 mapped result"
  =
  (* A previous version of [Transform.For_computation.map] did not call [map_value] on a
     [Bind] node's [bound] value, so transform-based instrumentation passes never visited
     the bound value or anything inside it. *)
  let var = Bonsai.Expert.Var.create 0 in
  let component graph =
    let bound =
      let%arr x = Bonsai.Expert.Var.value var in
      x + 1
    in
    Bonsai.stitch (module Int) bound graph ~f:(fun x _graph -> Bonsai.return x)
  in
  let computation = Private.top_level_handle component in
  Handle.Private.assert_node_paths_identical_between_transform_and_skeleton_nodepaths
    computation;
  [%expect {| |}];
  (* Visiting the bound value is not enough: the mapped [bound] must also be stored back
     into the returned [Bind] node, so check that wrapping every value in an [Fn.id] map
     node adds a [Mapn] to the bind's bound value. *)
  let bound_values_of_binds computation =
    let collect_binds =
      object
        inherit [Private.Skeleton.Value.t list] Private.Skeleton.Traverse.fold as super

        method! computation computation acc =
          let acc =
            match computation.kind with
            | Bind { bound } -> bound :: acc
            | _ -> acc
          in
          super#computation computation acc
      end
    in
    collect_binds#computation (computation_skeleton computation) [] |> List.rev
  in
  let print_bound_values bounds =
    List.iter bounds ~f:(fun bound ->
      print_s (Private.Skeleton.Value.minimal_sexp_of_t bound))
  in
  let wrap_all_values computation =
    let value_mapper
      (type a)
      (context : _ Private.Transform.For_value.context)
      state
      (value : a Private.Value.t)
      =
      let%map.Private.Trampoline value = context.recurse state value in
      Private.Value.map value ~f:Fn.id
    in
    Private.Transform.map
      ~init:()
      ~computation_mapper:Private.Transform.For_computation.id
      ~value_mapper:{ f = value_mapper }
      computation
  in
  print_bound_values (bound_values_of_binds computation);
  [%expect {| (Named (uid (Test 0))) |}];
  print_bound_values (bound_values_of_binds (wrap_all_values computation));
  [%expect {| (Mapn (inputs ((Named (uid (Test 0)))))) |}]
;;
