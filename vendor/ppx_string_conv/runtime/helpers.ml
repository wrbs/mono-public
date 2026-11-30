open! Base

let parse_unprefixed_nested string ~parse_argument =
  try Ok (parse_argument string) with
  | exn -> Error (This exn)
;;

let parse_nested string ~prefix ~prefix_case_insensitive ~parse_argument =
  (* There's no [Ppx_string_conv_runtime.String.Caseless.chop_prefix] but we can make one
     ourselves with [is_prefix] and [drop_prefix]. For simplicity we use the same path in
     both. *)
  let is_prefix =
    if prefix_case_insensitive then String.Caseless.is_prefix else String.is_prefix
  in
  if is_prefix string ~prefix
  then (
    let suffix = String.drop_prefix string (String.length prefix) in
    parse_unprefixed_nested suffix ~parse_argument)
  else Error Null
;;

let raise_failed_to_parse ~error_message ~value ~valid_options ~nested_parse_failures =
  let nested_parse_failures =
    List.filter_map_or_null
      nested_parse_failures
      ~f:(fun (case_identifier, exn_or_null) ->
        Or_null.map exn_or_null ~f:(fun exn -> case_identifier, exn))
  in
  let additional_info =
    List.filter_or_null
      [ Or_null.map valid_options ~f:(fun valid_options ->
          Sexp.List [ Atom "valid_options"; sexp_of_list sexp_of_string valid_options ])
      ; (if List.is_empty nested_parse_failures
         then Null
         else
           This
             (Sexp.List
                [ Atom "nested_parse_failures"
                ; sexp_of_list
                    (fun (case_identifier, exn) ->
                      List [ Atom case_identifier; Exn.sexp_of_t exn ])
                    nested_parse_failures
                ]))
      ]
  in
  raise_s
    (List (Atom error_message :: List [ Atom "value"; Atom value ] :: additional_info))
;;
