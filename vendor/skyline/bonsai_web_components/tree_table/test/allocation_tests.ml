open! Core
open! Util
open Expect_test_helpers_core
module Tree_table = Bonsai_web_contrib_tree_table

(* This test pins down the per-comparison allocation of the row comparator that table UIs
   built on top of tree-table use to sort their rows. When a new client connects, its
   collation sorts every row from scratch, so the comparator runs O(n log n) times and any
   per-path-element allocation gets multiplied by both the row count and the tree depth.
   We want to minimize that cost because it's on the critical path to getting data in the
   table for the first render. *)

let depth = 20
let iterations = 1_000

(* A chain [a0], [a0; a1], ..., of [depth] internal nodes, with two sibling leaves
   underneath. Comparing the two leaves has to walk the entire shared prefix, which makes
   any per-path-element allocation visible. *)
let deep_sibling_leaves =
  let prefix = List.init depth ~f:(fun i -> [%string "a%{i#Int}"]) in
  let leaf_x = Nonempty_list.of_list_exn (prefix @ [ "x" ]) in
  let leaf_y = Nonempty_list.of_list_exn (prefix @ [ "y" ]) in
  let chain =
    List.init depth ~f:(fun i -> Nonempty_list.of_list_exn (List.take prefix (i + 1)))
  in
  let rows =
    chain @ [ leaf_x; leaf_y ]
    |> List.map ~f:(fun path -> path, 0)
    |> Map.of_alist_exn (module Nonempty_string_list)
    |> Quickcheck_isolated.incrementally (module Incr)
  in
  Map.find_exn rows leaf_x, Map.find_exn rows leaf_y
;;

let compare_rows =
  Tree_table.Row.compare_by_path
    ~compare_key:[%compare: Nonempty_string_list.t]
    ~compare_element:(fun (_key1, data1) (_key2, data2) -> Int.compare data1 data2)
;;

(* Allocation budget per iteration of the measurement loop below. Each iteration makes two
   comparisons: the sibling leaves ([x] vs [y], unequal at the last path element) and a
   self-comparison ([x] vs [x], ties all the way down); both walk all 21 path elements.

   The comparator machinery itself does not allocate: the only steady-state allocation is
   a few words from the derived [Nonempty_list.compare] used as the key tiebreak (measured
   at 5 minor words per iteration); the budget leaves some headroom on top of that. *)
let budget_per_iteration = 10

let%expect_test "comparing two deep sibling rows allocates almost nothing" =
  let x, y = deep_sibling_leaves in
  (* The first comparison forces the lazy reversed-path representation inside each row,
     which allocates. Force it before measuring: we care about the steady-state cost,
     where each row is compared many times. *)
  print_s [%sexp (compare_rows x y : int), (compare_rows y x : int)];
  [%expect {| (-1 1) |}];
  ignore
    (require_allocation_does_not_exceed
       (Minor_words (iterations * budget_per_iteration))
       (fun () ->
         let acc = ref 0 in
         for _ = 1 to iterations do
           acc := !acc + compare_rows x y + compare_rows x x
         done;
         !acc)
     : int);
  [%expect {| |}]
;;
