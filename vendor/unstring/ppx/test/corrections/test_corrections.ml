open! Core
open! Async
open Expect_test_helpers_async

let run_driver mode contents =
  within_temp_dir
    ~links:[ "bin/ppx.exe", `In_path_as, "ppx.exe" ]
    (fun () ->
      let filename, mode =
        match mode with
        | `Impl -> "input.ml", "-impl"
        | `Intf -> "input.mli", "-intf"
      in
      let%bind () = Writer.save filename ~contents in
      let%bind process =
        Process.create_exn ~prog:"ppx.exe" ~args:[ "-no-color"; mode; filename ] ()
      in
      let%bind output = Process.collect_output_and_wait process in
      let correction_file = filename ^ ".ppx-corrected" in
      match%bind Sys.file_exists_exn correction_file with
      | true -> Reader.file_contents correction_file >>| Option.some
      | false ->
        (match output.exit_status with
         | Ok () -> return None
         | Error error ->
           raise_s
             [%message
               "PPX failed without producing a correction"
                 (error : Unix.Exit_or_signal.error)
                 (output.stderr : string)]))
;;

let print_correction = function
  | None -> print_endline "No correction"
  | Some correction -> print_string correction
;;

let input_with_corrections =
  {|let embedded = Unstring.lit "embedded"

type record = { field : int }
[@@deriving unstring]
[@@format [%pcre "field *= *" field]]

type variant =
  | Embedded [@format [%embed embedded]]
  | Core of (int[@format [%pcre "0*" _]]) [@format "%{_}"]
[@@deriving unstring]

type polymorphic =
  [ `Namespaced [@unstring.format [%pcre "n+"]]
  ]
[@@deriving unstring]

type option_and_unit =
  { option_ : (int option[@none [%pcre "none?"]])
  ; unit_ : (unit[@unit [%embed embedded]])
  }
[@@deriving unstring]
[@@format "%{option_} %{unit_}"]

type pcre_pattern = (string[@pattern [%pcre "[0-9]+"]]) [@@deriving unstring]
type embed_pattern = (string[@unstring.pattern [%embed embedded]]) [@@deriving unstring]
type stringable = (Stringable.t[@stringable [%pcre "[a-z]+"]]) [@@deriving unstring]
|}
;;

let%expect_test "corrects every attribute context in implementations" =
  let%bind correction = run_driver `Impl input_with_corrections in
  print_correction correction;
  [%expect
    {|
    let embedded = Unstring.lit "embedded"

    type record = { field : int }
    [@@deriving unstring]
    [@@format.pcre "field *= *" field]

    type variant =
      | Embedded [@format.embed embedded]
      | Core of (int[@format.pcre "0*" _]) [@format _]
    [@@deriving unstring]

    type polymorphic =
      [ `Namespaced [@unstring.format.pcre "n+"]
      ]
    [@@deriving unstring]

    type option_and_unit =
      { option_ : (int option[@none.pcre "none?"])
      ; unit_ : (unit[@unit.embed embedded])
      }
    [@@deriving unstring]
    [@@format "%{option_} %{unit_}"]

    type pcre_pattern = (string[@pattern.pcre "[0-9]+"]) [@@deriving unstring]
    type embed_pattern = (string[@unstring.pattern.embed embedded]) [@@deriving unstring]
    type stringable = (Stringable.t[@stringable.pcre "[a-z]+"]) [@@deriving unstring]
    |}];
  return ()
;;

let%expect_test "does not correct syntax that cannot be safely contracted" =
  let%bind correction =
    run_driver
      `Impl
      {|type t =
  | Canonical [@format.pcre "canonical"]
  | Mixed [@format "prefix" [%pcre "x+"]]
  | Parenthesized [@format ([%pcre "parenthesized"])]
  | Comment [@format (* keep this comment *) [%pcre "comment"]]
  | Whitespace [@format  [%pcre "whitespace"]]
[@@deriving unstring]
|}
  in
  print_correction correction;
  [%expect {| No correction |}];
  return ()
;;

let%expect_test "corrections are idempotent" =
  let%bind first_correction = run_driver `Impl input_with_corrections in
  let corrected = Option.value_exn first_correction in
  let%bind second_correction = run_driver `Impl corrected in
  print_correction second_correction;
  [%expect {| No correction |}];
  return ()
;;
