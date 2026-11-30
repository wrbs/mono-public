open! Core
open Test_utils

let%expect_test "CSS" =
  test
    {|
    <div css="background-color: tomato"> </div>
  |};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.div
      ~attrs:[([%css "background-color: tomato;"] : Virtual_dom.Vdom.Attr.t)]
      [Html_syntax.Node.Primitives.text " "]

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.div
    -|  ~attrs:[([%css "background-color: tomato;"] : Virtual_dom.Vdom.Attr.t)]
    +|  ~attrs:[((Html_syntax.Attr.css)[@merlin.focus ]) "background-color: tomato"]
        [Html_syntax.Node.Primitives.text " "]
    |}]
;;

let%expect_test "Many CSS declarations" =
  test
    {|
    <div css="background-color: tomato; background-color: red"> </div>
  |};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.div
      ~attrs:[([%css "background-color: tomato; background-color: red;"] :
             Virtual_dom.Vdom.Attr.t)] [Html_syntax.Node.Primitives.text " "]

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.div
    -|  ~attrs:[([%css "background-color: tomato; background-color: red;"] :
    -|         Virtual_dom.Vdom.Attr.t)] [Html_syntax.Node.Primitives.text " "]
    +|  ~attrs:[((Html_syntax.Attr.css)[@merlin.focus ])
    +|            "background-color: tomato; background-color: red"]
    +|  [Html_syntax.Node.Primitives.text " "]
    |}]
;;

let%expect_test "Interpolation within CSS" =
  test
    {|
    <div css="background-color: tomato; background-color: %{color}"> </div>
  |};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.div
      ~attrs:[([%css "background-color: tomato; background-color: %{(color)};"] :
             Virtual_dom.Vdom.Attr.t)] [Html_syntax.Node.Primitives.text " "]

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.div
    -|  ~attrs:[([%css "background-color: tomato; background-color: %{(color)};"] :
    -|         Virtual_dom.Vdom.Attr.t)] [Html_syntax.Node.Primitives.text " "]
    +|  ~attrs:[((Html_syntax.Attr.css)[@merlin.focus ])
    +|            ([%string
    +|               "background-color: tomato; background-color: %{(color)}"])]
    +|  [Html_syntax.Node.Primitives.text " "]
    |}]
;;

let%expect_test "Whole-value CSS interpolation is not supported" =
  test_raise
    {|
    <div css=%{Css_gen.foo}> </div>
  |};
  [%expect {| The css attribute does not support whole-value interpolation. |}]
;;

let%expect_test "PPX CSS's interpolation syntax in CSS" =
  test
    {|
    <div css="background-color: %{color#Color}"> </div>
  |};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.div
      ~attrs:[([%css "background-color: %{(color)#Color};"] : Virtual_dom.Vdom.Attr.t)]
      [Html_syntax.Node.Primitives.text " "]

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.div
    -|  ~attrs:[([%css "background-color: %{(color)#Color};"] : Virtual_dom.Vdom.Attr.t)]
    +|  ~attrs:[((Html_syntax.Attr.css)[@merlin.focus ])
    +|            ([%string "background-color: %{(color)#Color}"])]
        [Html_syntax.Node.Primitives.text " "]
    |}]
;;

let%expect_test "[style] attribute is not supported" =
  test_raise {|<div style="background-color: tomato"></div>|};
  [%expect {| The [style] attribute is not supported by ppx_html. Use [css] instead. |}];
  test_raise {|<div style=%{Css_gen.foo}></div>|};
  [%expect {| The [style] attribute is not supported by ppx_html. Use [css] instead. |}]
;;
