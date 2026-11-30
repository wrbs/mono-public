open! Core
open Async
open Graph_utils
open Directed_acyclic_graph

let%expect_test "create linear graph" =
  (*=
     | Graph Diagram
     |
     |     [ A ]
     |       |
     |       V
     |     [ B ]
     |       |
     |       V
     |     [ C ]
  *)
  let nodes = [ "A"; "B"; "C" ] in
  let edges = [ "A" => "B"; "B" => "C" ] in
  let graph = create_graph ~nodes ~edges in
  print_graph graph;
  [%expect
    {|
    ((nodes
      ((A
        ((contents 1) (node_id A) (parents ())
         (children ((B ((contents "A -> B") (parent A) (child B)))))))
       (B
        ((contents 1) (node_id B)
         (parents ((A ((contents "A -> B") (parent A) (child B)))))
         (children ((C ((contents "B -> C") (parent B) (child C)))))))
       (C
        ((contents 1) (node_id C)
         (parents ((B ((contents "B -> C") (parent B) (child C)))))
         (children ()))))))
    |}];
  return ()
;;

let%expect_test "create multi child graph" =
  (*=
     |  Graph Diagram
     |
     |      [ A ]
     |        |
     |   @----@----@
     |   |         |
     |   V         V
     | [ B ]     [ C ]
  *)
  let nodes = [ "A"; "B"; "C" ] in
  let edges = [ "A" => "B"; "A" => "C" ] in
  let graph = create_graph ~nodes ~edges in
  print_graph graph;
  [%expect
    {|
    ((nodes
      ((A
        ((contents 1) (node_id A) (parents ())
         (children
          ((B ((contents "A -> B") (parent A) (child B)))
           (C ((contents "A -> C") (parent A) (child C)))))))
       (B
        ((contents 1) (node_id B)
         (parents ((A ((contents "A -> B") (parent A) (child B)))))
         (children ())))
       (C
        ((contents 1) (node_id C)
         (parents ((A ((contents "A -> C") (parent A) (child C)))))
         (children ()))))))
    |}];
  return ()
;;

let%expect_test "create multi parent graph" =
  (*=
     |  Graph Diagram
     |
     | [ A ]     [ B ]
     |   |         |
     |   @---@ @---@
     |       | |
     |       V V
     |      [ C ]
  *)
  let nodes = [ "A"; "B"; "C" ] in
  let edges = [ "A" => "C"; "B" => "C" ] in
  let graph = create_graph ~nodes ~edges in
  print_graph graph;
  [%expect
    {|
    ((nodes
      ((A
        ((contents 1) (node_id A) (parents ())
         (children ((C ((contents "A -> C") (parent A) (child C)))))))
       (B
        ((contents 1) (node_id B) (parents ())
         (children ((C ((contents "B -> C") (parent B) (child C)))))))
       (C
        ((contents 1) (node_id C)
         (parents
          ((A ((contents "A -> C") (parent A) (child C)))
           (B ((contents "B -> C") (parent B) (child C)))))
         (children ()))))))
    |}];
  return ()
;;

let%expect_test "create branching and merging graph" =
  (*=
     |  Graph Diagram
     |
     |      [ A ]
     |        |
     |   @----@----@
     |   |         |
     |   V         V
     | [ B ]     [ C ]
     |   |         |
     |   @---@ @---@
     |       | |
     |       V V
     |      [ D ]
  *)
  let nodes = [ "A"; "B"; "C"; "D" ] in
  let edges = [ "A" => "B"; "A" => "C"; "B" => "D"; "C" => "D" ] in
  let graph = create_graph ~nodes ~edges in
  print_graph graph;
  [%expect
    {|
    ((nodes
      ((A
        ((contents 1) (node_id A) (parents ())
         (children
          ((B ((contents "A -> B") (parent A) (child B)))
           (C ((contents "A -> C") (parent A) (child C)))))))
       (B
        ((contents 1) (node_id B)
         (parents ((A ((contents "A -> B") (parent A) (child B)))))
         (children ((D ((contents "B -> D") (parent B) (child D)))))))
       (C
        ((contents 1) (node_id C)
         (parents ((A ((contents "A -> C") (parent A) (child C)))))
         (children ((D ((contents "C -> D") (parent C) (child D)))))))
       (D
        ((contents 1) (node_id D)
         (parents
          ((B ((contents "B -> D") (parent B) (child D)))
           (C ((contents "C -> D") (parent C) (child D)))))
         (children ()))))))
    |}];
  return ()
;;

let%expect_test "fail to create cyclic graph" =
  (*=
     | Cyclic Graph Diagram
     |
     |      [ A ]
     |        |
     |   @----@----@
     |   |         |
     |   V         V
     | [ B ]<----[ C ]
     |   |         ^
     |   @---@     |
     |       | @---@
     |       V |
     |      [ D ]
  *)
  let nodes = [ "A"; "B"; "C"; "D" ] in
  let edges = [ "A" => "B"; "A" => "C"; "B" => "D"; "D" => "C"; "C" => "B" ] in
  let graph_error =
    match Or_error.try_with (fun () -> create_graph ~nodes ~edges) with
    | Ok _graph ->
      raise_s [%message "This graph creation was expected to fail due to invalid input."]
    | Error err -> err
  in
  print_s [%message "Failed with the following expected error" (graph_error : Error.t)];
  [%expect
    {|
    ("Failed with the following expected error"
     (graph_error
      ("Attempted to create [Directed_acyclic_graph] but there was a cycle"
       (cycle (B D C B))
       (graph
        ((nodes
          ((A
            ((contents _) (node_id A) (parents ())
             (children
              ((B ((contents _) (parent A) (child B)))
               (C ((contents _) (parent A) (child C)))))))
           (B
            ((contents _) (node_id B)
             (parents
              ((A ((contents _) (parent A) (child B)))
               (C ((contents _) (parent C) (child B)))))
             (children ((D ((contents _) (parent B) (child D)))))))
           (C
            ((contents _) (node_id C)
             (parents
              ((A ((contents _) (parent A) (child C)))
               (D ((contents _) (parent D) (child C)))))
             (children ((B ((contents _) (parent C) (child B)))))))
           (D
            ((contents _) (node_id D)
             (parents ((B ((contents _) (parent B) (child D)))))
             (children ((C ((contents _) (parent D) (child C))))))))))))))
    |}];
  return ()
;;

let%expect_test "fail to create cycle graph" =
  (*=
     | Cycle Graph Diagram
     |
     | [ C ]<----[ B ]
     |   |         ^
     |   @---@     |
     |       | @---@
     |       V |
     |      [ A ]
  *)
  let nodes = [ "A"; "B"; "C" ] in
  let edges = [ "A" => "B"; "B" => "C"; "C" => "A" ] in
  let graph_error =
    match Or_error.try_with (fun () -> create_graph ~nodes ~edges) with
    | Ok _graph ->
      raise_s [%message "This graph creation was expected to fail due to invalid input."]
    | Error err -> err
  in
  print_s [%message "Failed with the following expected error" (graph_error : Error.t)];
  [%expect
    {|
    ("Failed with the following expected error"
     (graph_error
      ("Attempted to create [Directed_acyclic_graph] but there was a cycle"
       (cycle (A B C A))
       (graph
        ((nodes
          ((A
            ((contents _) (node_id A)
             (parents ((C ((contents _) (parent C) (child A)))))
             (children ((B ((contents _) (parent A) (child B)))))))
           (B
            ((contents _) (node_id B)
             (parents ((A ((contents _) (parent A) (child B)))))
             (children ((C ((contents _) (parent B) (child C)))))))
           (C
            ((contents _) (node_id C)
             (parents ((B ((contents _) (parent B) (child C)))))
             (children ((A ((contents _) (parent C) (child A))))))))))))))
    |}];
  return ()
;;

let%expect_test "demonstrate get_sources behavior" =
  (*=
     |  Graph Diagram
     |
     | [ A ]     [ B ]
     |   |         |
     |   |         |
     |   |         |
     |   V         V
     | [ C ] --> [ D ]
     |             |
     |             |
     |             |
     |             V
     |           [ E ]
  *)
  let nodes = [ "A"; "B"; "C"; "D"; "E" ] in
  let edges = [ "A" => "C"; "B" => "D"; "C" => "D"; "D" => "E" ] in
  let graph = create_graph ~nodes ~edges in
  graph |> get_sources |> print_nodes;
  [%expect {| (A B) |}];
  return ()
;;

let%expect_test "demonstrate get_sinks behavior" =
  (*=
     |       Graph Diagram
     |
     |           [ A ]
     |             |
     |        @----@----@
     |        |         |
     |        V         V
     |      [ B ] --> [ C ]
     |        |
     |   @----@----@
     |   |         |
     |   V         V
     | [ D ]     [ E ]
  *)
  let nodes = [ "A"; "B"; "C"; "D"; "E" ] in
  let edges = [ "A" => "B"; "A" => "C"; "B" => "C"; "B" => "D"; "B" => "E" ] in
  let graph = create_graph ~nodes ~edges in
  graph |> get_sinks |> print_nodes;
  [%expect {| (C D E) |}];
  return ()
;;

let%expect_test "demonstrate map behavior" =
  (*=
     |       Graph Diagram
     |
     |           [ A ]
     |             |
     |        @----@----@
     |        |         |
     |        V         V
     |      [ B ] --> [ C ]
     |        |
     |   @----@----@
     |   |         |
     |   V         V
     | [ D ]     [ E ]
  *)
  let nodes = [ "A"; "B"; "C"; "D"; "E" ] in
  let edges = [ "A" => "B"; "A" => "C"; "B" => "C"; "B" => "D"; "B" => "E" ] in
  let graph = create_graph ~nodes ~edges in
  let mapped_graph =
    map
      graph
      ~f_node:(fun node -> node |> Node.contents |> Int.succ)
      ~f_edge:(fun edge -> edge |> Edge.contents |> ( ^ ) "Mapped: ")
  in
  print_graph mapped_graph;
  [%expect
    {|
    ((nodes
      ((A
        ((contents 2) (node_id A) (parents ())
         (children
          ((B ((contents "Mapped: A -> B") (parent A) (child B)))
           (C ((contents "Mapped: A -> C") (parent A) (child C)))))))
       (B
        ((contents 2) (node_id B)
         (parents ((A ((contents "Mapped: A -> B") (parent A) (child B)))))
         (children
          ((C ((contents "Mapped: B -> C") (parent B) (child C)))
           (D ((contents "Mapped: B -> D") (parent B) (child D)))
           (E ((contents "Mapped: B -> E") (parent B) (child E)))))))
       (C
        ((contents 2) (node_id C)
         (parents
          ((A ((contents "Mapped: A -> C") (parent A) (child C)))
           (B ((contents "Mapped: B -> C") (parent B) (child C)))))
         (children ())))
       (D
        ((contents 2) (node_id D)
         (parents ((B ((contents "Mapped: B -> D") (parent B) (child D)))))
         (children ())))
       (E
        ((contents 2) (node_id E)
         (parents ((B ((contents "Mapped: B -> E") (parent B) (child E)))))
         (children ()))))))
    |}];
  return ()
;;

(** {v  ===============[Traversal Tests]=============== v} *)

let%expect_test "get_nodes" =
  let nodes = [ "A"; "B"; "C"; "D"; "E" ] in
  let edges = [ "A" => "B"; "A" => "C"; "C" => "D"; "B" => "D"; "B" => "E" ] in
  let graph = create_graph ~nodes ~edges in
  let all_nodes = get_nodes ~sort:`In_order graph in
  print_s [%message (all_nodes : (int, string) Node.t list)];
  [%expect
    {|
    (all_nodes
     (((contents 1) (node_id A) (parents ())
       (children
        ((B ((contents "A -> B") (parent A) (child B)))
         (C ((contents "A -> C") (parent A) (child C))))))
      ((contents 1) (node_id C)
       (parents ((A ((contents "A -> C") (parent A) (child C)))))
       (children ((D ((contents "C -> D") (parent C) (child D))))))
      ((contents 1) (node_id B)
       (parents ((A ((contents "A -> B") (parent A) (child B)))))
       (children
        ((D ((contents "B -> D") (parent B) (child D)))
         (E ((contents "B -> E") (parent B) (child E))))))
      ((contents 1) (node_id E)
       (parents ((B ((contents "B -> E") (parent B) (child E))))) (children ()))
      ((contents 1) (node_id D)
       (parents
        ((B ((contents "B -> D") (parent B) (child D)))
         (C ((contents "C -> D") (parent C) (child D)))))
       (children ()))))
    |}]
  |> return
;;

let%expect_test "demonstrate Traversal.iter behavior" =
  (*=
     |       Graph Diagram
     |
     |           [ A ]
     |             |
     |        @----@----@
     |        |         |
     |        V         V
     |      [ B ] --> [ C ]
     |        |
     |   @----@----@
     |   |         |
     |   V         V
     | [ D ]     [ E ]
  *)
  let nodes = [ "A"; "B"; "C"; "D"; "E" ] in
  let edges = [ "A" => "B"; "A" => "C"; "B" => "C"; "B" => "D"; "B" => "E" ] in
  let graph = create_graph ~nodes ~edges in
  let f node = node |> Node.node_id |> Node_id.to_string |> print_endline in
  print_endline "In_order:";
  Traversal.iter graph ~order:`In_order ~f;
  [%expect
    {|
    In_order:
    A
    B
    E
    D
    C
    |}];
  print_endline "Reverse:";
  Traversal.iter graph ~order:`Reverse ~f;
  [%expect
    {|
    Reverse:
    C
    D
    E
    B
    A
    |}];
  return ()
;;

let%expect_test "demonstrate Traversal.iter behavior 2" =
  let nodes = [ "A"; "B"; "C"; "D"; "E" ] in
  let edges = [ "A" => "B"; "A" => "C"; "C" => "D"; "B" => "D"; "B" => "E" ] in
  let graph = create_graph ~nodes ~edges in
  let f node = node |> Node.node_id |> Node_id.to_string |> print_endline in
  print_endline "In_order:";
  Traversal.iter graph ~order:`In_order ~f;
  [%expect
    {|
    In_order:
    A
    C
    B
    E
    D
    |}];
  print_endline "Reverse:";
  Traversal.iter graph ~order:`Reverse ~f;
  [%expect
    {|
    Reverse:
    D
    E
    B
    C
    A
    |}];
  return ()
;;

let%expect_test "demonstrate Traversal.Deferred.iter behavior" =
  (*=
     |       Graph Diagram
     |
     |           [ A ]
     |             |
     |        @----@------@
     |        |           |
     |        V           V
     |      [ AB ] --> [ ABC ]
     |        |
     |    @---@------@
     |    |          |
     |    V          V
     | [ ABCD ]  [ ABCDE ]
  *)
  let nodes = [ "A"; "AB"; "ABC"; "ABCD"; "ABCDE" ] in
  let edges =
    [ "A" => "AB"; "A" => "ABC"; "AB" => "ABC"; "AB" => "ABCD"; "AB" => "ABCDE" ]
  in
  let graph = create_graph ~nodes ~edges in
  let f node =
    let node_id = Node.node_id node in
    print_endline [%string "%{node_id#Node_id}: Running"];
    (* Keep the callback pending to check that sequential traversal waits for it. *)
    let%map () = Scheduler.yield () in
    print_endline [%string "%{node_id#Node_id}: Finished"]
  in
  print_endline "In_order:";
  let%bind () = Traversal.Deferred.iter ~how:`Sequential graph ~order:`In_order ~f in
  [%expect
    {|
    In_order:
    A: Running
    A: Finished
    AB: Running
    AB: Finished
    ABCDE: Running
    ABCDE: Finished
    ABCD: Running
    ABCD: Finished
    ABC: Running
    ABC: Finished
    |}];
  print_endline "Reverse:";
  let%bind () = Traversal.Deferred.iter ~how:`Sequential graph ~order:`Reverse ~f in
  [%expect
    {|
    Reverse:
    ABC: Running
    ABC: Finished
    ABCD: Running
    ABCD: Finished
    ABCDE: Running
    ABCDE: Finished
    AB: Running
    AB: Finished
    A: Running
    A: Finished
    |}];
  return ()
;;

let%expect_test "demonstrate Traversal.Deferred.Or_error.iter behavior" =
  (*=
     |        Graph Diagram
     |
     |            [ A ]
     |              |
     |         @----@-----@
     |         |          |
     |         V          V
     |       [ B ]      [ C ]
     |         |          |
     |   @-----@-----@----@
     |   |           |
     |   V           V
     | [ D ]       [ E ]
     |               |
     |               V
     |             [ F ]
  *)
  let nodes = [ "A"; "B"; "C"; "D"; "E"; "F" ] in
  let edges =
    [ "A" => "B"; "A" => "C"; "B" => "D"; "B" => "E"; "C" => "E"; "E" => "F" ]
  in
  let failure_nodes = [ "F"; "C" ] |> String.Set.of_list in
  let graph = create_graph ~nodes ~edges in
  let f node =
    let node_id = node |> Node.node_id |> Node_id.to_string in
    match Set.mem failure_nodes node_id with
    | true ->
      print_s [%message "Error" (node_id : string)];
      Deferred.Or_error.fail (Error.of_string [%string "Error on node %{node_id}"])
    | false ->
      print_s [%message "Success" (node_id : string)];
      Deferred.Or_error.ok_unit
  in
  print_endline "In_order:";
  let%bind result =
    Traversal.Deferred.Or_error.iter
      ~how:`Sequential
      ~tag_error_with_node_id:true
      ~order:`In_order
      ~f
      graph
  in
  print_s [%message (result : unit Or_error.t list)];
  [%expect
    {|
    In_order:
    (Success (node_id A))
    (Error (node_id C))
    (Success (node_id B))
    (Success (node_id D))
    (result ((Error (F (E (C "Error on node C")))) (Ok ())))
    |}];
  print_endline "Reverse:";
  let%bind result =
    Traversal.Deferred.Or_error.iter
      ~how:`Sequential
      ~tag_error_with_node_id:true
      ~order:`Reverse
      ~f
      graph
  in
  print_s [%message (result : unit Or_error.t list)];
  [%expect
    {|
    Reverse:
    (Success (node_id D))
    (Error (node_id F))
    (result
     ((Error (A (C (E (F "Error on node F"))) (B (E (F "Error on node F")))))))
    |}];
  return ()
;;

let%expect_test "demonstrate Deferred iter ~how:`Parallel" =
  let nodes = [ "A"; "B"; "C"; "D" ] in
  let edges = [ "A" => "B"; "A" => "C"; "A" => "D" ] in
  let graph = create_graph ~nodes ~edges in
  let create_assert_init () =
    nodes |> List.map ~f:(fun node -> node, Ivar.create ()) |> String.Map.of_alist_exn
  in
  let f ~is_root ~assert_init node =
    let node_id = node |> Node.node_id |> Node_id.to_string in
    node_id |> Map.find_exn assert_init |> Ivar.fill_exn _ ();
    match is_root node_id with
    | true -> return ()
    | _ -> assert_init |> Map.data |> Deferred.List.iter ~how:`Sequential ~f:Ivar.read
  in
  let%bind () =
    Traversal.Deferred.iter
      graph
      ~how:`Parallel
      ~order:`In_order
      ~f:(f ~is_root:(String.equal "A") ~assert_init:(create_assert_init ()))
  in
  Traversal.Deferred.iter
    graph
    ~how:`Parallel
    ~order:`Reverse
    ~f:(f ~is_root:(Fn.non (String.equal "A")) ~assert_init:(create_assert_init ()))
;;

(** {v  ===============[Cluster Tests]=============== v} *)

let ok_exn (result : _ Cluster_result.t) =
  match result with
  | Ok graph -> graph
  | Invalid_grouping_function error ->
    raise_s [%message "Invalid grouping function" (error : Error.t)]
  | Graph_is_cyclic_after_clustering error ->
    raise_s [%message "Graph is cyclic after clustering" (error : Error.t)]
;;

let%expect_test "linear Cluster.group_adjacent_nodes" =
  (*=
     | Original Graph Diagram             Final Graph Diagram
     |
     |     [ A ]                       @---------@    @---------@
     |       |                         | Group 1 |    | Group 2 |
     |       V                         |         |    |         |
     |     [ B ]                       |  [ A ]  |    |  [ C ]  |
     |       |                         |    |    | -> |    |    |
     |       V                         |    V    |    |    V    |
     |     [ C ]                       |  [ B ]  |    |  [ D ]  |
     |       |                         @---------@    @---------@
     |       V
     |     [ D ]
  *)
  let nodes = [ "A"; "B"; "C"; "D" ] in
  let edges = [ "A" => "B", true; "B" => "C", false; "C" => "D", true ] in
  let graph = create_graph' ~nodes ~edges in
  let clustered_graph =
    Cluster.group_adjacent_nodes
      ~group_nodes:(fun ~parent:_ ~child:_ ~edge -> Edge.contents edge)
      graph
    |> ok_exn
  in
  print_clustered_graph clustered_graph;
  [%expect
    {|
    ((nodes
      (("Cluster 0"
        ((contents
          ((nodes
            ((A
              ((contents 1) (node_id A) (parents ())
               (children ((B ((contents true) (parent A) (child B)))))))
             (B
              ((contents 1) (node_id B)
               (parents ((A ((contents true) (parent A) (child B)))))
               (children ())))))))
         (node_id "Cluster 0") (parents ())
         (children
          (("Cluster 1"
            ((contents (((contents false) (parent B) (child C))))
             (parent "Cluster 0") (child "Cluster 1")))))))
       ("Cluster 1"
        ((contents
          ((nodes
            ((C
              ((contents 1) (node_id C) (parents ())
               (children ((D ((contents true) (parent C) (child D)))))))
             (D
              ((contents 1) (node_id D)
               (parents ((C ((contents true) (parent C) (child D)))))
               (children ())))))))
         (node_id "Cluster 1")
         (parents
          (("Cluster 0"
            ((contents (((contents false) (parent B) (child C))))
             (parent "Cluster 0") (child "Cluster 1")))))
         (children ()))))))
    |}];
  return ()
;;

let%expect_test "clustering weakly disconnected graph" =
  (*=
     | Original Graph Diagram             Final Graph Diagram
     |
     |     [ A ]                       @---------@    @---------@
     |       |                         | Group 1 |    | Group 2 |
     |       V                         |         |    |         |
     |     [ B ]                       |  [ A ]  |    |  [ C ]  |
     |                                 |    |    |    |    |    |
     |                                 |    V    |    |    V    |
     |     [ C ]                       |  [ B ]  |    |  [ D ]  |
     |       |                         @---------@    @---------@
     |       V
     |     [ D ]
  *)
  let nodes = [ "A"; "B"; "C"; "D" ] in
  let edges = [ "A" => "B", true; "C" => "D", true ] in
  let graph = create_graph' ~nodes ~edges in
  let clustered_graph =
    Cluster.group_adjacent_nodes
      ~group_nodes:(fun ~parent:_ ~child:_ ~edge -> Edge.contents edge)
      graph
    |> ok_exn
  in
  print_clustered_graph clustered_graph;
  [%expect
    {|
    ((nodes
      (("Cluster 0"
        ((contents
          ((nodes
            ((A
              ((contents 1) (node_id A) (parents ())
               (children ((B ((contents true) (parent A) (child B)))))))
             (B
              ((contents 1) (node_id B)
               (parents ((A ((contents true) (parent A) (child B)))))
               (children ())))))))
         (node_id "Cluster 0") (parents ()) (children ())))
       ("Cluster 1"
        ((contents
          ((nodes
            ((C
              ((contents 1) (node_id C) (parents ())
               (children ((D ((contents true) (parent C) (child D)))))))
             (D
              ((contents 1) (node_id D)
               (parents ((C ((contents true) (parent C) (child D)))))
               (children ())))))))
         (node_id "Cluster 1") (parents ()) (children ()))))))
    |}];
  return ()
;;

let%expect_test "branching and merging Cluster.group_adjacent_nodes" =
  (*=
     | Original Graph Diagram            Final Graph Diagram
     |
     |      [ A ]                  @---------------@    @---------@
     |        |                    |    Group 1    |    | Group 2 |
     |   @----@----@               |               | -> |         |
     |   |         |               |     [ A ]     |    |  [ D ]  |
     |   V         V               |       |       |    @---------@
     | [ B ]     [ C ]             |   @---@---@   |
     |   |         |               |   |       |   |
     |   @---@ @---@               |   V       V   |
     |       | |                   | [ B ]   [ C ] |
     |       V V                   @---------------@
     |      [ D ]
  *)
  let nodes = [ "A"; "B"; "C"; "D" ] in
  let edges =
    [ "A" => "B", true; "A" => "C", true; "B" => "D", false; "C" => "D", false ]
  in
  let graph = create_graph' ~nodes ~edges in
  let clustered_graph =
    Cluster.group_adjacent_nodes
      ~group_nodes:(fun ~parent:_ ~child:_ ~edge -> Edge.contents edge)
      graph
    |> ok_exn
  in
  print_clustered_graph clustered_graph;
  [%expect
    {|
    ((nodes
      (("Cluster 0"
        ((contents
          ((nodes
            ((A
              ((contents 1) (node_id A) (parents ())
               (children
                ((B ((contents true) (parent A) (child B)))
                 (C ((contents true) (parent A) (child C)))))))
             (B
              ((contents 1) (node_id B)
               (parents ((A ((contents true) (parent A) (child B)))))
               (children ())))
             (C
              ((contents 1) (node_id C)
               (parents ((A ((contents true) (parent A) (child C)))))
               (children ())))))))
         (node_id "Cluster 0") (parents ())
         (children
          (("Cluster 1"
            ((contents
              (((contents false) (parent C) (child D))
               ((contents false) (parent B) (child D))))
             (parent "Cluster 0") (child "Cluster 1")))))))
       ("Cluster 1"
        ((contents
          ((nodes ((D ((contents 1) (node_id D) (parents ()) (children ())))))))
         (node_id "Cluster 1")
         (parents
          (("Cluster 0"
            ((contents
              (((contents false) (parent C) (child D))
               ((contents false) (parent B) (child D))))
             (parent "Cluster 0") (child "Cluster 1")))))
         (children ()))))))
    |}];
  return ()
;;

let%expect_test "invalid input Cluster.group_adjacent_nodes" =
  (*=
     | Original Graph Diagram
     |
     |      [ A ]             This example is invalid because it requires two
     |        |               opposing rules be applied:
     |   @----@----@
     |   |         |          1) A, B, and D all belong in the same group
     |   V         V          2) C and D belong in the same group
     | [ B ]     [ C ]
     |   |         |          This is invalid as A and C can't be in the same group.
     |   @---@ @---@
     |       | |
     |       V V
     |      [ D ]
  *)
  let nodes = [ "A"; "B"; "C"; "D" ] in
  let edges =
    [ "A" => "B", true; "A" => "C", false; "B" => "D", true; "C" => "D", true ]
  in
  let graph = create_graph' ~nodes ~edges in
  Expect_test_helpers_core.require_does_raise (fun () ->
    Cluster.group_adjacent_nodes
      ~group_nodes:(fun ~parent:_ ~child:_ ~edge -> Edge.contents edge)
      graph
    |> ok_exn);
  [%expect
    {|
    ("Invalid grouping function" (
      error (
        "No valid clustering exists: current node was already assigned a group id that was the same as the group_id of a node that it should not be grouped with"
        (assigned_group_id 0)
        (current_node (
          (contents _)
          (node_id  C)
          (parents ((
            A (
              (contents _)
              (parent   A)
              (child    C)))))
          (children ((
            D (
              (contents _)
              (parent   C)
              (child    D))))))))))
    |}];
  return ()
;;

let%expect_test "valid clustering but resulting graph is cyclic" =
  (*=
     | Original Graph Diagram
     |
     |      [ A ]             This example does have a valid clustering:
     |        |
     |        V               { A }
     |      [ B ]             { B, C, E }
     |        |               { D }
     |   @----@----@
     |   |         |          However, in the clustered graph, there is a cycle
     |   V         V          between the second and third cluster listed so
     | [ C ]     [ D ]        an acyclic traversal would fail.
     |   |         |
     |   @---@ @---@
     |       | |
     |       V V
     |      [ E ]
  *)
  let nodes = [ "A"; "B"; "C"; "D"; "E" ] in
  let edges =
    [ "A" => "B", false
    ; "B" => "C", true
    ; "B" => "D", false
    ; "C" => "E", true
    ; "D" => "E", false
    ]
  in
  let graph = create_graph' ~nodes ~edges in
  Expect_test_helpers_core.require_does_raise (fun () ->
    Cluster.group_adjacent_nodes
      ~group_nodes:(fun ~parent:_ ~child:_ ~edge -> Edge.contents edge)
      graph
    |> ok_exn);
  [%expect
    {|
    ("Graph is cyclic after clustering" (
      error (
        "Attempted to create [Directed_acyclic_graph] but there was a cycle"
        (cycle ("Cluster 1" "Cluster 2" "Cluster 1"))
        (graph ((
          nodes (
            ("Cluster 0" (
              (contents _)
              (node_id  "Cluster 0")
              (parents ())
              (children ((
                "Cluster 1" (
                  (contents _)
                  (parent   "Cluster 0")
                  (child    "Cluster 1")))))))
            ("Cluster 1" (
              (contents _)
              (node_id  "Cluster 1")
              (parents (
                ("Cluster 0" (
                  (contents _)
                  (parent   "Cluster 0")
                  (child    "Cluster 1")))
                ("Cluster 2" (
                  (contents _)
                  (parent   "Cluster 2")
                  (child    "Cluster 1")))))
              (children ((
                "Cluster 2" (
                  (contents _)
                  (parent   "Cluster 1")
                  (child    "Cluster 2")))))))
            ("Cluster 2" (
              (contents _)
              (node_id  "Cluster 2")
              (parents ((
                "Cluster 1" (
                  (contents _)
                  (parent   "Cluster 1")
                  (child    "Cluster 2")))))
              (children ((
                "Cluster 1" (
                  (contents _)
                  (parent   "Cluster 2")
                  (child    "Cluster 1"))))))))))))))
    |}];
  return ()
;;

(** {v  ===============[Pruning Tests]=============== v} *)

let%expect_test "simple prune upstream from edges" =
  (*=
     |  Graph Diagram before pruning
     |
     |           [ A ]
     |             |
     |             x
     |             v
     |           [ B ]
     |
     |  Graph Diagram after pruning
     |
     |           [ B ]
  *)
  let open Prune_edge in
  let nodes = [ "A"; "B" ] in
  let edges = [ "A" =/> "B" ] in
  let%bind graph = create_and_prune_graph ~prune:`Upstream ~nodes ~edges in
  print_graph graph;
  [%expect {| ((nodes ((B ((contents 1) (node_id B) (parents ()) (children ())))))) |}];
  return ()
;;

let%expect_test "simple prune downstream from edges" =
  (*=
     |  Graph Diagram before pruning
     |
     |           [ A ]
     |             |
     |             x
     |             v
     |           [ B ]
     |
     |  Graph Diagram after pruning
     |
     |           [ A ]
  *)
  let open Prune_edge in
  let nodes = [ "A"; "B" ] in
  let edges = [ "A" =/> "B" ] in
  let%bind graph = create_and_prune_graph ~prune:`Downstream ~nodes ~edges in
  print_graph graph;
  [%expect {| ((nodes ((A ((contents 1) (node_id A) (parents ()) (children ())))))) |}];
  return ()
;;

let%expect_test "complex prune upstream from edges" =
  (*=
     |  Graph Diagram before pruning
     |
     |           [ A ]
     |             |
     |   @----x----@---------@
     |   |         |         |
     |   V         V         V
     | [ B ]     [ C ]     [ D ]
     |             |
     |        @-x--@--x-@
     |        |         |
     |        V         V
     |      [ E ]     [ F ]

     |  Graph Diagram after pruning
     |
     |           [ A ]
     |             |
     |             @---------@
     |                       |
     |                       V
     |  [ B ]              [ D ]
     |
     |
     |      [ E ]     [ F ]
  *)
  let open Prune_edge in
  let nodes = [ "A"; "B"; "C"; "D"; "E"; "F" ] in
  let edges = [ "A" =/> "B"; "A" => "C"; "A" => "D"; "C" =/> "E"; "C" =/> "F" ] in
  let%bind graph = create_and_prune_graph ~prune:`Upstream ~nodes ~edges in
  print_graph graph;
  [%expect
    {|
    ((nodes
      ((A
        ((contents 1) (node_id A) (parents ())
         (children ((D ((contents "A -> D") (parent A) (child D)))))))
       (B ((contents 1) (node_id B) (parents ()) (children ())))
       (D
        ((contents 1) (node_id D)
         (parents ((A ((contents "A -> D") (parent A) (child D)))))
         (children ())))
       (E ((contents 1) (node_id E) (parents ()) (children ())))
       (F ((contents 1) (node_id F) (parents ()) (children ()))))))
    |}];
  return ()
;;

let%expect_test "complex prune downstream from edges" =
  (*=
     |  Graph Diagram before pruning
     |
     |           [ A ]
     |             |
     |   @----x----@---------@
     |   |         x         |
     |   V         V         V
     | [ B ]     [ C ]     [ D ]
     |             |         |
     |        @----@----@    |
     |        |         |    |
     |        V         V    |
     |      [ E ]     [ F ]<-@

     |  Graph Diagram after pruning
     |
     |           [ A ]
     |             |
     |             V
     |           [ D ]
     |             |
     |             V
     |           [ F ]
  *)
  let open Prune_edge in
  let nodes = [ "A"; "B"; "C"; "D"; "E"; "F" ] in
  let edges =
    [ "A" =/> "B"; "A" =/> "C"; "A" => "D"; "C" => "E"; "C" => "F"; "D" => "F" ]
  in
  let%bind graph = create_and_prune_graph ~prune:`Downstream ~nodes ~edges in
  print_graph graph;
  [%expect
    {|
    ((nodes
      ((A
        ((contents 1) (node_id A) (parents ())
         (children ((D ((contents "A -> D") (parent A) (child D)))))))
       (D
        ((contents 1) (node_id D)
         (parents ((A ((contents "A -> D") (parent A) (child D)))))
         (children ((F ((contents "D -> F") (parent D) (child F)))))))
       (F
        ((contents 1) (node_id F)
         (parents ((D ((contents "D -> F") (parent D) (child F)))))
         (children ()))))))
    |}];
  return ()
;;

(* Helper function to test both graph and set operations *)
let test_ancestors ~node_id graph =
  let ancestor_graph = ancestors_graph_exn ~node_id:(Node_id.of_string node_id) graph in
  print_graph ancestor_graph;
  let ancestors_no_self =
    ancestors_exn ~include_self:false ~node_id:(Node_id.of_string node_id) graph
  in
  print_s [%message "" (ancestors_no_self : Node_id.Set.t)];
  let ancestors_with_self =
    ancestors_exn ~include_self:true ~node_id:(Node_id.of_string node_id) graph
  in
  print_s [%message "" (ancestors_with_self : Node_id.Set.t)]
;;

let test_descendants ~node_id graph =
  let descendant_graph =
    descendants_graph_exn ~node_id:(Node_id.of_string node_id) graph
  in
  print_graph descendant_graph;
  let descendants_no_self =
    descendants_exn ~include_self:false ~node_id:(Node_id.of_string node_id) graph
  in
  print_s [%message "" (descendants_no_self : Node_id.Set.t)];
  let descendants_with_self =
    descendants_exn ~include_self:true ~node_id:(Node_id.of_string node_id) graph
  in
  print_s [%message "" (descendants_with_self : Node_id.Set.t)]
;;

let%expect_test "ancestors - branching tree" =
  (*=
     | Original Graph:
     |
     |     [ A ]
     |       |
     |   @---@---@
     |   |       |
     |   V       V
     | [ B ]   [ C ]
     |   |       |
     |   V       V
     | [ D ]   [ E ]

     | Ancestors of E:
     |
     |
     |  [ A ]
     |    |
     |    V
     |  [ C ]
     |    |
     |    V
     |  [ E ]
  *)
  let nodes = [ "A"; "B"; "C"; "D"; "E" ] in
  let edges = [ "A" => "B"; "A" => "C"; "B" => "D"; "C" => "E" ] in
  let graph = create_graph ~nodes ~edges in
  test_ancestors ~node_id:"E" graph;
  [%expect
    {|
    ((nodes
      ((A
        ((contents 1) (node_id A) (parents ())
         (children ((C ((contents "A -> C") (parent A) (child C)))))))
       (C
        ((contents 1) (node_id C)
         (parents ((A ((contents "A -> C") (parent A) (child C)))))
         (children ((E ((contents "C -> E") (parent C) (child E)))))))
       (E
        ((contents 1) (node_id E)
         (parents ((C ((contents "C -> E") (parent C) (child E)))))
         (children ()))))))
    (ancestors_no_self (A C))
    (ancestors_with_self (A C E))
    |}];
  return ()
;;

let%expect_test "ancestors - convergent paths" =
  (*=
     | Original Graph:
     |
     |     [ A ]
     |       |
     |   @---@---@
     |   |       |
     |   V       V
     | [ B ]   [ C ]
     |   |       |
     |   @---@---@
     |       |
     |       V
     |     [ D ]
     |       |
     |       V
     |     [ E ]
     |       |
     |       V
     |     [ F ]

     | Ancestors of F:
     |
     |     [ A ]
     |       |
     |   @---@---@
     |   |       |
     |   V       V
     | [ B ]   [ C ]
     |   |       |
     |   @---@---@
     |       |
     |       V
     |     [ D ]
     |       |
     |       V
     |     [ E ]
     |       |
     |       V
     |     [ F ]
  *)
  let nodes = [ "A"; "B"; "C"; "D"; "E"; "F" ] in
  let edges =
    [ "A" => "B"; "A" => "C"; "B" => "D"; "C" => "D"; "D" => "E"; "E" => "F" ]
  in
  let graph = create_graph ~nodes ~edges in
  test_ancestors ~node_id:"F" graph;
  [%expect
    {|
    ((nodes
      ((A
        ((contents 1) (node_id A) (parents ())
         (children
          ((B ((contents "A -> B") (parent A) (child B)))
           (C ((contents "A -> C") (parent A) (child C)))))))
       (B
        ((contents 1) (node_id B)
         (parents ((A ((contents "A -> B") (parent A) (child B)))))
         (children ((D ((contents "B -> D") (parent B) (child D)))))))
       (C
        ((contents 1) (node_id C)
         (parents ((A ((contents "A -> C") (parent A) (child C)))))
         (children ((D ((contents "C -> D") (parent C) (child D)))))))
       (D
        ((contents 1) (node_id D)
         (parents
          ((B ((contents "B -> D") (parent B) (child D)))
           (C ((contents "C -> D") (parent C) (child D)))))
         (children ((E ((contents "D -> E") (parent D) (child E)))))))
       (E
        ((contents 1) (node_id E)
         (parents ((D ((contents "D -> E") (parent D) (child E)))))
         (children ((F ((contents "E -> F") (parent E) (child F)))))))
       (F
        ((contents 1) (node_id F)
         (parents ((E ((contents "E -> F") (parent E) (child F)))))
         (children ()))))))
    (ancestors_no_self (A B C D E))
    (ancestors_with_self (A B C D E F))
    |}];
  return ()
;;

let%expect_test "descendants_graph/descendants - branching tree" =
  (*=
     | Original Graph:
     |
     | [ A ]   [ C ]
     |   |       |
     |   V       V
     | [ B ]   [ D ]
     |   |       |
     |   V       V
     |   @---@---@
     |       |
     |       V
     |     [ E ]

     | Descendants of A:
     |
     | [ A ]
     |   |
     |   V
     | [ B ]
     |   |
     |   V
     | [ E ]
  *)
  let nodes = [ "A"; "B"; "C"; "D"; "E" ] in
  let edges = [ "A" => "B"; "C" => "D"; "B" => "E"; "D" => "E" ] in
  let graph = create_graph ~nodes ~edges in
  test_descendants ~node_id:"A" graph;
  [%expect
    {|
    ((nodes
      ((A
        ((contents 1) (node_id A) (parents ())
         (children ((B ((contents "A -> B") (parent A) (child B)))))))
       (B
        ((contents 1) (node_id B)
         (parents ((A ((contents "A -> B") (parent A) (child B)))))
         (children ((E ((contents "B -> E") (parent B) (child E)))))))
       (E
        ((contents 1) (node_id E)
         (parents ((B ((contents "B -> E") (parent B) (child E)))))
         (children ()))))))
    (descendants_no_self (B E))
    (descendants_with_self (A B E))
    |}];
  return ()
;;

let%expect_test "descendants_graph/descendants - convergent paths" =
  (*=
     | Original Graph:
     |
     |     [ A ]
     |       |
     |   @---@---@
     |   |       |
     |   V       V
     | [ B ]   [ C ]
     |   |       |
     |   @---@---@
     |       |
     |       V
     |     [ D ]
     |       |
     |       V
     |     [ E ]
     |       |
     |       V
     |     [ F ]

     | Descendants of A:
     |
     |     [ A ]
     |       |
     |   @---@---@
     |   |       |
     |   V       V
     | [ B ]   [ C ]
     |   |       |
     |   @---@---@
     |       |
     |       V
     |     [ D ]
     |       |
     |       V
     |     [ E ]
     |       |
     |       V
     |     [ F ]
  *)
  let nodes = [ "A"; "B"; "C"; "D"; "E"; "F" ] in
  let edges =
    [ "A" => "B"; "A" => "C"; "B" => "D"; "C" => "D"; "D" => "E"; "E" => "F" ]
  in
  let graph = create_graph ~nodes ~edges in
  test_descendants ~node_id:"A" graph;
  [%expect
    {|
    ((nodes
      ((A
        ((contents 1) (node_id A) (parents ())
         (children
          ((B ((contents "A -> B") (parent A) (child B)))
           (C ((contents "A -> C") (parent A) (child C)))))))
       (B
        ((contents 1) (node_id B)
         (parents ((A ((contents "A -> B") (parent A) (child B)))))
         (children ((D ((contents "B -> D") (parent B) (child D)))))))
       (C
        ((contents 1) (node_id C)
         (parents ((A ((contents "A -> C") (parent A) (child C)))))
         (children ((D ((contents "C -> D") (parent C) (child D)))))))
       (D
        ((contents 1) (node_id D)
         (parents
          ((B ((contents "B -> D") (parent B) (child D)))
           (C ((contents "C -> D") (parent C) (child D)))))
         (children ((E ((contents "D -> E") (parent D) (child E)))))))
       (E
        ((contents 1) (node_id E)
         (parents ((D ((contents "D -> E") (parent D) (child E)))))
         (children ((F ((contents "E -> F") (parent E) (child F)))))))
       (F
        ((contents 1) (node_id F)
         (parents ((E ((contents "E -> F") (parent E) (child F)))))
         (children ()))))))
    (descendants_no_self (B C D E F))
    (descendants_with_self (A B C D E F))
    |}];
  return ()
;;

let%expect_test "ancestors_graph/ancestors - source node (no ancestors)" =
  (*=
     | Original Graph:
     |
     | [ A ]
     |   |
     |   V
     | [ B ]
     |   |
     |   V
     | [ C ]

     | Ancestors of A (source node):
     |
     | [ A ]
  *)
  let nodes = [ "A"; "B"; "C" ] in
  let edges = [ "A" => "B"; "B" => "C" ] in
  let graph = create_graph ~nodes ~edges in
  test_ancestors ~node_id:"A" graph;
  [%expect
    {|
    ((nodes ((A ((contents 1) (node_id A) (parents ()) (children ()))))))
    (ancestors_no_self ())
    (ancestors_with_self (A))
    |}];
  return ()
;;

let%expect_test "descendants_graph/descendants - sink node (no descendants)" =
  (*=
     | Original Graph:
     |
     | [ A ]
     |   |
     |   V
     | [ B ]
     |   |
     |   V
     | [ C ]

     | Descendants of C (sink node):
     |
     | [ C ]
  *)
  let nodes = [ "A"; "B"; "C" ] in
  let edges = [ "A" => "B"; "B" => "C" ] in
  let graph = create_graph ~nodes ~edges in
  test_descendants ~node_id:"C" graph;
  [%expect
    {|
    ((nodes ((C ((contents 1) (node_id C) (parents ()) (children ()))))))
    (descendants_no_self ())
    (descendants_with_self (C))
    |}];
  return ()
;;

let%expect_test "ancestors_graph/ancestors - non-existent node" =
  let nodes = [ "A"; "B"; "C" ] in
  let edges = [ "A" => "B"; "B" => "C" ] in
  let graph = create_graph ~nodes ~edges in
  Expect_test_helpers_core.require_does_raise ~hide_positions:true (fun () ->
    ancestors_graph_exn ~node_id:(Node_id.of_string "Z") graph);
  [%expect
    {|
    (Not_found_s (
      "Map.find_exn: not found"
      Z
      lib/directed_acyclic_graph/src/directed_acyclic_graph.ml:LINE:COL))
    |}];
  Expect_test_helpers_core.require_does_raise ~hide_positions:true (fun () ->
    ancestors_exn ~include_self:false ~node_id:(Node_id.of_string "Z") graph);
  [%expect
    {|
    (Not_found_s (
      "Map.find_exn: not found"
      Z
      lib/directed_acyclic_graph/src/directed_acyclic_graph.ml:LINE:COL))
    |}];
  Expect_test_helpers_core.require_does_raise ~hide_positions:true (fun () ->
    ancestors_exn ~include_self:true ~node_id:(Node_id.of_string "Z") graph);
  [%expect
    {|
    (Not_found_s (
      "Map.find_exn: not found"
      Z
      lib/directed_acyclic_graph/src/directed_acyclic_graph.ml:LINE:COL))
    |}];
  return ()
;;

let%expect_test "descendants_graph/descendants - non-existent node" =
  let nodes = [ "A"; "B"; "C" ] in
  let edges = [ "A" => "B"; "B" => "C" ] in
  let graph = create_graph ~nodes ~edges in
  Expect_test_helpers_core.require_does_raise ~hide_positions:true (fun () ->
    descendants_graph_exn ~node_id:(Node_id.of_string "Z") graph);
  [%expect
    {|
    (Not_found_s (
      "Map.find_exn: not found"
      Z
      lib/directed_acyclic_graph/src/directed_acyclic_graph.ml:LINE:COL))
    |}];
  Expect_test_helpers_core.require_does_raise ~hide_positions:true (fun () ->
    descendants_exn ~include_self:false ~node_id:(Node_id.of_string "Z") graph);
  [%expect
    {|
    (Not_found_s (
      "Map.find_exn: not found"
      Z
      lib/directed_acyclic_graph/src/directed_acyclic_graph.ml:LINE:COL))
    |}];
  Expect_test_helpers_core.require_does_raise ~hide_positions:true (fun () ->
    descendants_exn ~include_self:true ~node_id:(Node_id.of_string "Z") graph);
  [%expect
    {|
    (Not_found_s (
      "Map.find_exn: not found"
      Z
      lib/directed_acyclic_graph/src/directed_acyclic_graph.ml:LINE:COL))
    |}];
  return ()
;;
