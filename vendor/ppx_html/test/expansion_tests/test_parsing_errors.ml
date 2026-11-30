open! Core
open Test_utils

let%expect_test "Misparse - due to mismatch in tags" =
  test_raise {| <h1>cool</h2> |};
  [%expect
    {|
    Expected closing tag </h1>, but got </h2>.
      |
    0 |  <h1>cool</h2>
      |          ^^^^^ invalid closing tag here
      |  ^^^^ opening tag found here
      |
    |}]
;;

let%expect_test "Misparse - due to mismatch in tags" =
  test_raise {| <h1>cool</> |};
  [%expect
    {|
    Expected </h1>, but got an empty closing tag (</>).
      |
    0 |  <h1>cool</>
      |          ^^^ invalid closing tag here
      |  ^^^^ opening tag found here
      |
    |}]
;;

let%expect_test "No closing tag." =
  test_raise {| <div> |};
  [%expect
    {|
    Expected closing tag for 'div', found EOF instead
      |
    0 |  <div>
      |  ^^^^^ opening tag found here
      |
    |}]
;;

let%expect_test "Misparsed OCaml expression" =
  test_raise
    {|

  <div>

       %{

       let x = = = = = = = 1 in
       ()

       }


  </div>


  |};
  [%expect
    {|
    Failed to parse OCaml expression inside of HTML.
    File "_none_", line 6, characters 15-16:
                                                     Error: Syntax error
    |}]
;;

let%expect_test "No interpolation when expected" =
  test_raise
    {|
    <Foo.view>
      <Bar.view ~input:(a, b) />
    </>
    |};
  [%expect
    {|
    Expected the start of an element, but got [a]
      |
    1 |     <Foo.view>
    2 |       <Bar.view ~input:(a, b) />
      |                         ^ expected [<] here
    3 |     </>
      |
      | Hint: If you meant to pass a tuple as an argument, wrap it in [%{...}]
    |}]
;;

module%test [@name "Test string and char consumers"] _ = struct
  open Ppx_html_syntax.Model_parser.For_testing
  open Angstrom.Let_syntax

  let with_loc s ~f =
    let locs = make_loc s in
    match Angstrom.parse_string ~consume:All (f ~locs) s with
    | Ok _ -> ()
    | Error e -> retrieve_error e
  ;;

  let%expect_test "Test simple strings" =
    require_raise (fun () -> with_loc "foobar" ~f:(fun ~locs -> string ~locs "baz"));
    [%expect
      {|
      Expected [baz]
        |
      0 | foobar
        | ^
        |
      |}]
  ;;

  let%expect_test "Test simple strings including success" =
    require_raise (fun () ->
      with_loc "foobar" ~f:(fun ~locs ->
        let%bind () = string ~locs "foo" in
        string ~locs "lorem"));
    [%expect
      {|
      Expected [lorem]
        |
      0 | foobar
        |    ^
        |
      |}]
  ;;

  let%expect_test "Test chars" =
    require_raise (fun () ->
      with_loc "foobar" ~f:(fun ~locs ->
        let%bind () = char ~locs 'f' in
        let%bind () = char ~locs 'o' in
        let%bind () = char ~locs 'o' in
        let%bind () = char ~locs 'b' in
        let%bind () = char ~locs 'a' in
        let%bind () = char ~locs '!' in
        char ~locs 'r'));
    [%expect
      {|
      Expected [!]
        |
      0 | foobar
        |      ^
        |
      |}]
  ;;
end
