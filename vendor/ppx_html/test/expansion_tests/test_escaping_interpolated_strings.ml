open! Core
open Test_utils

let%expect_test "Misparsing closing parens" =
  (* NOTE: This is a regression test against a situation where the "}" ended up closing
     the intepolated Ocaml early... *)
  test {|<div>%{Vdom.Node.text "}"}</div>|};
  [%expect
    {|
    same output between ppx_html and ppx_html_kernel

    Html_syntax.Node.div [(Vdom.Node.text "}" : _)]
    |}]
;;

let%expect_test "Nested ppx_html inside of itself." =
  test {|<div>%{[%html {xx|<div></div>|xx}]}</div>|};
  [%expect
    {|
    same output between ppx_html and ppx_html_kernel

    Html_syntax.Node.div [([%html {xx|<div></div>|xx}] : _)]
    |}]
;;

let%expect_test "script/style stringable option and list interpolation are unescaped" =
  test {|<script>?{OPTIONAL_JS#String}</script>|};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.script
      [((match OPTIONAL_JS with
         | None -> Html_syntax.Node.Primitives.none
         | Some x -> Html_syntax.Node.Primitives.text (String.to_string x)) :
      _)]

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.script
        [((match OPTIONAL_JS with
           | None -> Html_syntax.Node.Primitives.none
    -|     | Some x -> Html_syntax.Node.Primitives.text (String.to_string x)) :
    +|     | Some x -> Html_syntax.Unescaped_html.create (String.to_string x)) :
        _)]
    |}];
  test {|<style>*{CSS_RULES#String}</style>|};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.style
      (Ppx_html_runtime.List.map CSS_RULES
         ~f:(fun x -> Html_syntax.Node.Primitives.text (String.to_string x)))

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.style
        (Ppx_html_runtime.List.map CSS_RULES
    -|     ~f:(fun x -> Html_syntax.Node.Primitives.text (String.to_string x)))
    +|     ~f:(fun x -> Html_syntax.Unescaped_html.create (String.to_string x)))
    |}]
;;
