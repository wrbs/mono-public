open! Core
open! Import

let%expect_test "incremental re-parse of a quoted atom with newlines matches batch parse" =
  let input =
    (* Nothing special, just a string that the AI discovered will trigger the bug. *)
    let items = List.init 16 ~f:(const "                x") in
    Sexp.to_string_hum [%sexp (items : string list)]
  in
  let at_every_position s ~f = List.map (List.range 0 (String.length s)) ~f in
  let incremental =
    let state = Automaton.create Many Sexp_with_positions in
    let stack = ref Automaton.Stack.empty in
    at_every_position input ~f:(fun i ->
      stack := Automaton.feed state input.[i] !stack;
      Or_error.try_with (fun () -> Sexp_prefix.create state !stack))
  in
  let batch =
    at_every_position input ~f:(fun i ->
      Ok (Sexp_prefix.of_substring input ~pos:0 ~len:(i + 1)))
  in
  let module Sexp_prefix = struct
    include Sexp_prefix

    let compare = Comparable.lift Sexp.compare ~f:sexp_of_t
  end
  in
  Expect_test_helpers_core.require
    ~cr:CR_soon
    ([%compare.equal: Sexp_prefix.t option Or_error.t list] incremental batch);
  [%expect {| |}]
;;
