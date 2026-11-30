open! Core
open Test_utils

let%expect_test "data-test attribute" =
  test {|<div data-test=foo></div>|};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.div
      ~attrs:[(((Html_syntax.Attr.Primitives.create "data-test")[@merlin.focus ])
                 "foo" : Virtual_dom.Vdom.Attr.t)] []

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.div
    -|  ~attrs:[(((Html_syntax.Attr.Primitives.create "data-test")[@merlin.focus ])
    +|  ~attrs:[((Html_syntax.Attr.Primitives.create "data-test")[@merlin.focus ])
    -|             "foo" : Virtual_dom.Vdom.Attr.t)] []
    +|            "foo"] []
    |}]
;;

let%expect_test "data-test attribute with interpolation" =
  test {|<div data-test=%{foo}></div>|};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.div
      ~attrs:[(((Html_syntax.Attr.Primitives.create "data-test")[@merlin.focus ])
                 foo : Virtual_dom.Vdom.Attr.t)] []

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.div
    -|  ~attrs:[(((Html_syntax.Attr.Primitives.create "data-test")[@merlin.focus ])
    -|             foo : Virtual_dom.Vdom.Attr.t)] []
    +|  ~attrs:[((Html_syntax.Attr.Primitives.create "data-test")[@merlin.focus ])
    +|            foo] []
    |}];
  test {|<div data-test="hi__%{foo}"></div>|};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.div
      ~attrs:[(((Html_syntax.Attr.Primitives.create "data-test")[@merlin.focus ])
                 ([%string "hi__%{(foo)}"]) : Virtual_dom.Vdom.Attr.t)] []

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.div
    -|  ~attrs:[(((Html_syntax.Attr.Primitives.create "data-test")[@merlin.focus ])
    +|  ~attrs:[((Html_syntax.Attr.Primitives.create "data-test")[@merlin.focus ])
    -|             ([%string "hi__%{(foo)}"]) : Virtual_dom.Vdom.Attr.t)] []
    +|            ([%string "hi__%{(foo)}"])] []
    |}]
;;

let%expect_test "other kinds of data-* attributes" =
  test {|<div data-columns=foo></div>|};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.div
      ~attrs:[(((Html_syntax.Attr.Primitives.create "data-columns")
                 [@merlin.focus ]) "foo" : Virtual_dom.Vdom.Attr.t)] []

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.div
    -|  ~attrs:[(((Html_syntax.Attr.Primitives.create "data-columns")
    +|  ~attrs:[((Html_syntax.Attr.Primitives.create "data-columns")
    -|             [@merlin.focus ]) "foo" : Virtual_dom.Vdom.Attr.t)] []
    +|            [@merlin.focus ]) "foo"] []
    |}];
  test {|<div data-rows=foo></div>|};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.div
      ~attrs:[(((Html_syntax.Attr.Primitives.create "data-rows")[@merlin.focus ])
                 "foo" : Virtual_dom.Vdom.Attr.t)] []

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.div
    -|  ~attrs:[(((Html_syntax.Attr.Primitives.create "data-rows")[@merlin.focus ])
    +|  ~attrs:[((Html_syntax.Attr.Primitives.create "data-rows")[@merlin.focus ])
    -|             "foo" : Virtual_dom.Vdom.Attr.t)] []
    +|            "foo"] []
    |}]
;;

let%expect_test "aria attributes" =
  test {|<button aria-label="Close" aria-hidden="true"></button>|};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.button
      ~attrs:[(((Html_syntax.Attr.Primitives.create "aria-label")
                 [@merlin.focus ]) "Close" : Virtual_dom.Vdom.Attr.t);
             (((Html_syntax.Attr.Primitives.create "aria-hidden")
                [@merlin.focus ]) "true" : Virtual_dom.Vdom.Attr.t)] []

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.button
    -|  ~attrs:[(((Html_syntax.Attr.Primitives.create "aria-label")
    -|             [@merlin.focus ]) "Close" : Virtual_dom.Vdom.Attr.t);
    +|  ~attrs:[((Html_syntax.Attr.Primitives.create "aria-label")[@merlin.focus ])
    +|            "Close";
    -|         (((Html_syntax.Attr.Primitives.create "aria-hidden")
    -|            [@merlin.focus ]) "true" : Virtual_dom.Vdom.Attr.t)] []
    +|         ((Html_syntax.Attr.Primitives.create "aria-hidden")[@merlin.focus ])
    +|           "true"] []
    |}];
  test {|<div aria-selected=%{value} aria-expanded=%{Bool.to_string expanded}></div>|};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Html_syntax.Node.div
      ~attrs:[(((Html_syntax.Attr.Primitives.create "aria-selected")
                 [@merlin.focus ]) value : Virtual_dom.Vdom.Attr.t);
             (((Html_syntax.Attr.Primitives.create "aria-expanded")
                [@merlin.focus ]) (Bool.to_string expanded) : Virtual_dom.Vdom.Attr.t)]
      []

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Html_syntax.Node.div
    -|  ~attrs:[(((Html_syntax.Attr.Primitives.create "aria-selected")
    +|  ~attrs:[((Html_syntax.Attr.Primitives.create "aria-selected")
    -|             [@merlin.focus ]) value : Virtual_dom.Vdom.Attr.t);
    +|            [@merlin.focus ]) value;
    -|         (((Html_syntax.Attr.Primitives.create "aria-expanded")
    +|         ((Html_syntax.Attr.Primitives.create "aria-expanded")
    -|            [@merlin.focus ]) (Bool.to_string expanded) : Virtual_dom.Vdom.Attr.t)]
    -|  []
    +|           [@merlin.focus ]) (Bool.to_string expanded)] []
    |}]
;;

let%expect_test "aria attributes with a custom Html_syntax" =
  test
    ~html_syntax_module:"Custom"
    {|<div aria-label="Close %{label}" aria-valuenow=%{value#Int}></div>|};
  [%expect
    {|
    Difference between ppx_html and ppx_html_kernel

    PPX_HTML:
    Custom.Html_syntax.Html_syntax.Node.div
      ~attrs:[(((Custom.Html_syntax.Html_syntax.Attr.Primitives.create
                   "aria-label")[@merlin.focus ]) ([%string "Close %{(label)}"]) :
             Virtual_dom.Vdom.Attr.t);
             (((Custom.Html_syntax.Html_syntax.Attr.Primitives.create
                  "aria-valuenow")[@merlin.focus ]) (Int.to_string value) :
             Virtual_dom.Vdom.Attr.t)] []

    PPX_HTML_KERNEL (diff):
    === DIFF HUNK ===
      Custom.Html_syntax.Html_syntax.Node.div
    -|  ~attrs:[(((Custom.Html_syntax.Html_syntax.Attr.Primitives.create
    +|  ~attrs:[((Custom.Html_syntax.Html_syntax.Attr.Primitives.create
    -|               "aria-label")[@merlin.focus ]) ([%string "Close %{(label)}"]) :
    -|         Virtual_dom.Vdom.Attr.t);
    +|              "aria-label")[@merlin.focus ]) ([%string "Close %{(label)}"]);
    -|         (((Custom.Html_syntax.Html_syntax.Attr.Primitives.create
    +|         ((Custom.Html_syntax.Html_syntax.Attr.Primitives.create
    -|              "aria-valuenow")[@merlin.focus ]) (Int.to_string value) :
    -|         Virtual_dom.Vdom.Attr.t)] []
    +|             "aria-valuenow")[@merlin.focus ]) (Int.to_string value)] []
    |}]
;;

let%expect_test "other kinds of foo-* attributes" =
  Expect_test_helpers_core.require_does_raise (fun () ->
    test {|<div foo-columns=foo></div>|});
  [%expect
    {| ("ppx_html attribute keys cannot have hyphens (with the exception of data-* and aria-* attributes)") |}];
  Expect_test_helpers_core.require_does_raise (fun () ->
    test {|<div foo-test=foo></div>|});
  [%expect
    {| ("ppx_html attribute keys cannot have hyphens (with the exception of data-* and aria-* attributes)") |}]
;;
