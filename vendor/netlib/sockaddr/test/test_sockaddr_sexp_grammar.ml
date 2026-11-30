open! Core
open! Expect_test_helpers_core

let example_addr = Sockaddr.Addr.of_string "239.0.0.1"
let example_sockaddr = Sockaddr.create ~addr:example_addr ~port:1234
let example_bind_to_addr = Sockaddr.Bind_to.Addr.address example_addr
let example_bind_to_port = Sockaddr.Bind_to.Port.static 1234

let%expect_test "Sockaddr.Addr.Stable.V1.t_sexp_grammar" =
  print_s [%sexp (example_addr : Sockaddr.Addr.Stable.V1.t)];
  print_s ([%sexp_of: _ Sexp_grammar.t] Sockaddr.Addr.Stable.V1.t_sexp_grammar);
  [%expect
    {|
    239.0.0.1
    String
    |}]
;;

let%expect_test "Sockaddr.Stable.V2.t_sexp_grammar" =
  print_s [%sexp (example_sockaddr : Sockaddr.Stable.V2.t)];
  print_s ([%sexp_of: _ Sexp_grammar.t] Sockaddr.Stable.V2.t_sexp_grammar);
  [%expect
    {|
    239.0.0.1:1234
    (Union (String (List (Cons String (Cons Integer Empty)))))
    |}]
;;

let%expect_test "Sockaddr.Option.Stable.V1.t_sexp_grammar" =
  print_s [%sexp (Sockaddr.Option.some example_sockaddr : Sockaddr.Option.Stable.V1.t)];
  print_s ([%sexp_of: _ Sexp_grammar.t] Sockaddr.Option.Stable.V1.t_sexp_grammar);
  [%expect
    {|
    (239.0.0.1:1234)
    (Option (Union (String (List (Cons String (Cons Integer Empty))))))
    |}]
;;

let%expect_test "Sockaddr.Mcast.Stable.V1.t_sexp_grammar" =
  let example_mcast = Sockaddr.Mcast.of_sockaddr_exn example_sockaddr in
  print_s [%sexp (example_mcast : Sockaddr.Mcast.Stable.V1.t)];
  print_s ([%sexp_of: _ Sexp_grammar.t] Sockaddr.Mcast.Stable.V1.t_sexp_grammar);
  [%expect
    {|
    239.0.0.1:1234
    (Union (String (List (Cons String (Cons Integer Empty)))))
    |}]
;;

let%expect_test "Sockaddr.Bind_to.Addr.Stable.V1.t_sexp_grammar" =
  print_s [%sexp (example_bind_to_addr : Sockaddr.Bind_to.Addr.Stable.V1.t)];
  print_s ([%sexp_of: _ Sexp_grammar.t] Sockaddr.Bind_to.Addr.Stable.V1.t_sexp_grammar);
  [%expect
    {|
    (Address 239.0.0.1)
    (Variant (
      (case_sensitivity Case_sensitive_except_first_character)
      (clauses (
        (No_tag (
          (name        Any)
          (clause_kind Atom_clause)))
        (No_tag (
          (name Address) (clause_kind (List_clause (args (Cons String Empty))))))))))
    |}]
;;

let%expect_test "Sockaddr.Bind_to.Port.Stable.V1.t_sexp_grammar" =
  print_s [%sexp (example_bind_to_port : Sockaddr.Bind_to.Port.Stable.V1.t)];
  print_s ([%sexp_of: _ Sexp_grammar.t] Sockaddr.Bind_to.Port.Stable.V1.t_sexp_grammar);
  [%expect
    {|
    (Static 1234)
    (Variant (
      (case_sensitivity Case_sensitive_except_first_character)
      (clauses (
        (No_tag (
          (name        Ephemeral)
          (clause_kind Atom_clause)))
        (No_tag (
          (name Static) (clause_kind (List_clause (args (Cons Integer Empty))))))))))
    |}]
;;
