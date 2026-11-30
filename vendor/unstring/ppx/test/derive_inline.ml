open! Core
open! Unstring.Export

[@@@expand_inline
  let _ : (y:int * x:string) Unstring.t =
    [%unstring ("%{y} %{x}" : y:int * x:(string[@pattern.any]))]
  ;;]

let _ : (y:int * x:string) Unstring.t =
  Unstring.map_hlist
    [ ((unstring_int
       : _ Unstring.t)
       [@error_message
         " Hint: some types require attributes; did you forget [@none \"...\"], [@unit \
          \"...\"], [@format \"...\"], [@repeated _ ~sep:\"...\"], [@pattern ...], or \
          [@char ...]?"])
    ; Unstring.lit " "
    ; ((unstring_string
          ~pattern:
            (Unstring.map_hlist
               [ Unstring.multiple (Unstring.char Any) ~bounds:(Incl 0, Unbounded) ]
               ~f:(fun (() :: []) -> ()))
       : _ Unstring.t)
       [@error_message
         " Hint: string types require a [@pattern ...] attribute to specify the accepted \
          input."])
    ]
    ~f:(fun [ __arg_y; (); __arg_x ] -> ~y:__arg_y, ~x:__arg_x) [@merlin.hide]
;;

[@@@end]

type t = { age : int }
[@@deriving_inline unstring ~restring] [@@format [%pcre "(age|years) += +"] age]

let _ = fun (_ : t) -> ()

let unstring =
  Unstring.map_hlist
    [ Unstring.all_unit
        [ Unstring.choice [ Unstring.lit "age"; Unstring.lit "years" ]
        ; Unstring.multiple (Unstring.lit " ") ~bounds:(Incl 1, Unbounded)
        ; Unstring.lit "="
        ; Unstring.multiple (Unstring.lit " ") ~bounds:(Incl 1, Unbounded)
        ]
    ; ((unstring_int
       : _ Unstring.t)
       [@error_message
         " Hint: some types require attributes; did you forget [@none \"...\"], [@unit \
          \"...\"], [@format \"...\"], [@repeated _ ~sep:\"...\"], [@pattern ...], or \
          [@char ...]?"])
    ]
    ~f:(fun [ (); __arg_age ] -> { age = __arg_age })
;;

let _ = unstring

let restring = function
  | { age = __arg_age } ->
    Unstring.For_ppx.String.concat
      ~sep:""
      [ Unstring.For_ppx.String.concat
          ~sep:""
          [ "age"
          ; Unstring.For_ppx.String.concat
              ~sep:""
              (Unstring.For_ppx.List.create ~len:1 " ")
          ; "="
          ; Unstring.For_ppx.String.concat
              ~sep:""
              (Unstring.For_ppx.List.create ~len:1 " ")
          ]
      ; ((restring_int
         : _ -> string)
         [@error_message
           " Hint: some types require attributes; did you forget [@none \"...\"], [@unit \
            \"...\"], [@format \"...\"], [@repeated _ ~sep:\"...\"], [@pattern ...], or \
            [@char ...]?"])
          __arg_age
      ]
;;

let _ = restring

[@@@end]

type tagged =
  [ `Int of (int[@format "int:%{_}"])
  | `Str of (string[@pattern.any] [@format "str:%{_}"])
  ]
[@@deriving_inline unstring ~restring]

let _ = fun (_ : tagged) -> ()

let unstring_tagged =
  Unstring.choice
    [ Unstring.map_hlist
        [ Unstring.map_hlist
            [ Unstring.lit "int:"
            ; ((unstring_int
               : _ Unstring.t)
               [@error_message
                 " Hint: some types require attributes; did you forget [@none \"...\"], \
                  [@unit \"...\"], [@format \"...\"], [@repeated _ ~sep:\"...\"], \
                  [@pattern ...], or [@char ...]?"])
            ]
            ~f:(fun [ (); __arg_1 ] -> __arg_1)
        ]
        ~f:(fun (__arg_1 :: []) -> `Int __arg_1)
    ; Unstring.map_hlist
        [ Unstring.map_hlist
            [ Unstring.lit "str:"
            ; ((unstring_string
                  ~pattern:
                    (Unstring.map_hlist
                       [ Unstring.multiple (Unstring.char Any) ~bounds:(Incl 0, Unbounded)
                       ]
                       ~f:(fun (() :: []) -> ()))
               : _ Unstring.t)
               [@error_message
                 " Hint: string types require a [@pattern ...] attribute to specify the \
                  accepted input."])
            ]
            ~f:(fun [ (); __arg_1 ] -> __arg_1)
        ]
        ~f:(fun (__arg_1 :: []) -> `Str __arg_1)
    ]
;;

let _ = unstring_tagged

let restring_tagged = function
  | `Int __arg_1 ->
    (function
      | __arg_1 ->
        Unstring.For_ppx.String.concat
          ~sep:""
          [ "int:"
          ; ((restring_int
             : _ -> string)
             [@error_message
               " Hint: some types require attributes; did you forget [@none \"...\"], \
                [@unit \"...\"], [@format \"...\"], [@repeated _ ~sep:\"...\"], \
                [@pattern ...], or [@char ...]?"])
              __arg_1
          ])
      __arg_1
  | `Str __arg_1 ->
    (function
      | __arg_1 ->
        Unstring.For_ppx.String.concat
          ~sep:""
          [ "str:"
          ; ((restring_string
             : _ -> string)
             [@error_message
               " Hint: string types require a [@pattern ...] attribute to specify the \
                accepted input."])
              __arg_1
          ])
      __arg_1
;;

let _ = restring_tagged

[@@@end]

(* A single example covering the remaining generated-code shapes: a parameterized regular
   variant with nullary, tuple, and inline-record payloads, whose fields exercise the
   [@repeated], [@none], and [@unit] attribute formats and the identity format
   [@format "%{_}"]. *)
type 'a kitchen_sink =
  | Nothing [@format "nothing"]
  | Pair of int * 'a [@format "pair(%{1}, %{2})"]
  | Info of
      { id : (int[@format _])
      ; tags : ((string[@pattern.any]) list[@repeated _ ~sep:","])
      ; note : ((string[@pattern.any]) option[@none "-"])
      ; bang : (unit[@unit "!"])
      } [@format "info id=%{id} [%{tags}] (%{note})%{bang}"]
[@@deriving_inline unstring ~restring]

let _ = fun (_ : 'a kitchen_sink) -> ()

let unstring_kitchen_sink __param_a =
  Unstring.choice
    [ Unstring.map_hlist [ Unstring.lit "nothing" ] ~f:(fun (() :: []) -> Nothing)
    ; Unstring.map_hlist
        [ Unstring.lit "pair("
        ; ((unstring_int
           : _ Unstring.t)
           [@error_message
             " Hint: some types require attributes; did you forget [@none \"...\"], \
              [@unit \"...\"], [@format \"...\"], [@repeated _ ~sep:\"...\"], [@pattern \
              ...], or [@char ...]?"])
        ; Unstring.lit ", "
        ; __param_a
        ; Unstring.lit ")"
        ]
        ~f:(fun [ (); __arg_1; (); __arg_2; () ] -> Pair (__arg_1, __arg_2))
    ; Unstring.map_hlist
        [ Unstring.lit "info id="
        ; Unstring.map_hlist
            [ ((unstring_int
               : _ Unstring.t)
               [@error_message
                 " Hint: some types require attributes; did you forget [@none \"...\"], \
                  [@unit \"...\"], [@format \"...\"], [@repeated _ ~sep:\"...\"], \
                  [@pattern ...], or [@char ...]?"])
            ]
            ~f:(fun (__arg_1 :: []) -> __arg_1)
        ; Unstring.lit " ["
        ; ((unstring_list
              ~repeated:
                { sep = Unstring.map_hlist [ Unstring.lit "," ] ~f:(fun (() :: []) -> ())
                ; bounds = Unbounded, Unbounded
                }
              ((unstring_string
                  ~pattern:
                    (Unstring.map_hlist
                       [ Unstring.multiple (Unstring.char Any) ~bounds:(Incl 0, Unbounded)
                       ]
                       ~f:(fun (() :: []) -> ()))
               : _ Unstring.t)
               [@error_message
                 " Hint: string types require a [@pattern ...] attribute to specify the \
                  accepted input."])
           : _ Unstring.t)
           [@error_message
             " Hint: list types require a [@repeated _ ~sep:\"...\"] attribute to \
              specify repetition."])
        ; Unstring.lit "] ("
        ; ((unstring_option
              ~none:(Unstring.map_hlist [ Unstring.lit "-" ] ~f:(fun (() :: []) -> ()))
              ((unstring_string
                  ~pattern:
                    (Unstring.map_hlist
                       [ Unstring.multiple (Unstring.char Any) ~bounds:(Incl 0, Unbounded)
                       ]
                       ~f:(fun (() :: []) -> ()))
               : _ Unstring.t)
               [@error_message
                 " Hint: string types require a [@pattern ...] attribute to specify the \
                  accepted input."])
           : _ Unstring.t)
           [@error_message
             " Hint: option types require a [@none \"...\"] attribute to specify the \
              format for the None case."])
        ; Unstring.lit ")"
        ; ((unstring_unit
              ~pattern:(Unstring.map_hlist [ Unstring.lit "!" ] ~f:(fun (() :: []) -> ()))
           : _ Unstring.t)
           [@error_message
             " Hint: unit types require a [@unit \"...\"] attribute to specify the \
              expected literal."])
        ]
        ~f:(fun [ (); __arg_id; (); __arg_tags; (); __arg_note; (); __arg_bang ] ->
          Info { id = __arg_id; tags = __arg_tags; note = __arg_note; bang = __arg_bang })
    ]
;;

let _ = unstring_kitchen_sink

let restring_kitchen_sink __param_a = function
  | Nothing -> "nothing"
  | Pair (__arg_1, __arg_2) ->
    Unstring.For_ppx.String.concat
      ~sep:""
      [ "pair("
      ; ((restring_int
         : _ -> string)
         [@error_message
           " Hint: some types require attributes; did you forget [@none \"...\"], [@unit \
            \"...\"], [@format \"...\"], [@repeated _ ~sep:\"...\"], [@pattern ...], or \
            [@char ...]?"])
          __arg_1
      ; ", "
      ; __param_a __arg_2
      ; ")"
      ]
  | Info { id = __arg_id; tags = __arg_tags; note = __arg_note; bang = __arg_bang } ->
    Unstring.For_ppx.String.concat
      ~sep:""
      [ "info id="
      ; (function
          | __arg_1 ->
            ((restring_int
             : _ -> string)
             [@error_message
               " Hint: some types require attributes; did you forget [@none \"...\"], \
                [@unit \"...\"], [@format \"...\"], [@repeated _ ~sep:\"...\"], \
                [@pattern ...], or [@char ...]?"])
              __arg_1)
          __arg_id
      ; " ["
      ; ((restring_list
            ~sep:","
            ((restring_string
             : _ -> string)
             [@error_message
               " Hint: string types require a [@pattern ...] attribute to specify the \
                accepted input."])
         : _ -> string)
         [@error_message
           " Hint: list types require a [@repeated _ ~sep:\"...\"] attribute to specify \
            repetition."])
          __arg_tags
      ; "] ("
      ; ((restring_option
            ~none:"-"
            ((restring_string
             : _ -> string)
             [@error_message
               " Hint: string types require a [@pattern ...] attribute to specify the \
                accepted input."])
         : _ -> string)
         [@error_message
           " Hint: option types require a [@none \"...\"] attribute to specify the \
            format for the None case."])
          __arg_note
      ; ")"
      ; ((restring_unit ~unit:"!"
         : _ -> string)
         [@error_message
           " Hint: unit types require a [@unit \"...\"] attribute to specify the \
            expected literal."])
          __arg_bang
      ]
;;

let _ = restring_kitchen_sink

[@@@end]

[@@@expand_inline
  let _ : (y:int * x:string) Unstring.t =
    [%unstring
      ([%pcre "y *= *"] y [%embed Unstring.lit "; "] "x=" x
       : y:int * x:(string[@pattern.any]))]
  ;;]

let _ : (y:int * x:string) Unstring.t =
  Unstring.map_hlist
    [ Unstring.all_unit
        [ Unstring.lit "y"
        ; Unstring.multiple (Unstring.lit " ") ~bounds:(Incl 0, Unbounded)
        ; Unstring.lit "="
        ; Unstring.multiple (Unstring.lit " ") ~bounds:(Incl 0, Unbounded)
        ]
    ; ((unstring_int
       : _ Unstring.t)
       [@error_message
         " Hint: some types require attributes; did you forget [@none \"...\"], [@unit \
          \"...\"], [@format \"...\"], [@repeated _ ~sep:\"...\"], [@pattern ...], or \
          [@char ...]?"])
    ; (Unstring.lit "; " : unit Unstring.t)
    ; Unstring.lit "x="
    ; ((unstring_string
          ~pattern:
            (Unstring.map_hlist
               [ Unstring.multiple (Unstring.char Any) ~bounds:(Incl 0, Unbounded) ]
               ~f:(fun (() :: []) -> ()))
       : _ Unstring.t)
       [@error_message
         " Hint: string types require a [@pattern ...] attribute to specify the accepted \
          input."])
    ]
    ~f:(fun [ (); __arg_y; (); (); __arg_x ] -> ~y:__arg_y, ~x:__arg_x) [@merlin.hide]
;;

[@@@end]

[@@@expand_inline
  let very_complex_example =
    [%unstring
      ("host=%{host} [%{2}] status=%{kind} (metric: %{1})"
       : int
         * kind:[ `Error of
                  ((string[@pattern.any]) * code:int[@format "error(%{_}, code=%{code})"])
                | `Warning of (string[@pattern.any] [@format "warn: %{_}"])
                | `Info [@format "info"]
                ]
         * host:(string[@pattern.any])
         * float)]
  ;;]

let very_complex_example =
  (Unstring.map_hlist
     [ Unstring.lit "host="
     ; ((unstring_string
           ~pattern:
             (Unstring.map_hlist
                [ Unstring.multiple (Unstring.char Any) ~bounds:(Incl 0, Unbounded) ]
                ~f:(fun (() :: []) -> ()))
        : _ Unstring.t)
        [@error_message
          " Hint: string types require a [@pattern ...] attribute to specify the \
           accepted input."])
     ; Unstring.lit " ["
     ; ((unstring_float
        : _ Unstring.t)
        [@error_message
          " Hint: some types require attributes; did you forget [@none \"...\"], [@unit \
           \"...\"], [@format \"...\"], [@repeated _ ~sep:\"...\"], [@pattern ...], or \
           [@char ...]?"])
     ; Unstring.lit "] status="
     ; Unstring.choice
         [ Unstring.map_hlist
             [ Unstring.map_hlist
                 [ Unstring.lit "error("
                 ; ((unstring_string
                       ~pattern:
                         (Unstring.map_hlist
                            [ Unstring.multiple
                                (Unstring.char Any)
                                ~bounds:(Incl 0, Unbounded)
                            ]
                            ~f:(fun (() :: []) -> ()))
                    : _ Unstring.t)
                    [@error_message
                      " Hint: string types require a [@pattern ...] attribute to specify \
                       the accepted input."])
                 ; Unstring.lit ", code="
                 ; ((unstring_int
                    : _ Unstring.t)
                    [@error_message
                      " Hint: some types require attributes; did you forget [@none \
                       \"...\"], [@unit \"...\"], [@format \"...\"], [@repeated _ \
                       ~sep:\"...\"], [@pattern ...], or [@char ...]?"])
                 ; Unstring.lit ")"
                 ]
                 ~f:(fun [ (); __arg_1; (); __arg_code; () ] -> __arg_1, ~code:__arg_code)
             ]
             ~f:(fun (__arg_1 :: []) -> `Error __arg_1)
         ; Unstring.map_hlist
             [ Unstring.map_hlist
                 [ Unstring.lit "warn: "
                 ; ((unstring_string
                       ~pattern:
                         (Unstring.map_hlist
                            [ Unstring.multiple
                                (Unstring.char Any)
                                ~bounds:(Incl 0, Unbounded)
                            ]
                            ~f:(fun (() :: []) -> ()))
                    : _ Unstring.t)
                    [@error_message
                      " Hint: string types require a [@pattern ...] attribute to specify \
                       the accepted input."])
                 ]
                 ~f:(fun [ (); __arg_1 ] -> __arg_1)
             ]
             ~f:(fun (__arg_1 :: []) -> `Warning __arg_1)
         ; Unstring.map_hlist [ Unstring.lit "info" ] ~f:(fun (() :: []) -> `Info)
         ]
     ; Unstring.lit " (metric: "
     ; ((unstring_int
        : _ Unstring.t)
        [@error_message
          " Hint: some types require attributes; did you forget [@none \"...\"], [@unit \
           \"...\"], [@format \"...\"], [@repeated _ ~sep:\"...\"], [@pattern ...], or \
           [@char ...]?"])
     ; Unstring.lit ")"
     ]
     ~f:(fun [ (); __arg_host; (); __arg_2; (); __arg_kind; (); __arg_1; () ] ->
       __arg_1, ~kind:__arg_kind, ~host:__arg_host, __arg_2) [@merlin.hide])
;;

[@@@end]

let%expect_test "very complex example run" =
  let of_string =
    Unstring.make_of_string
      very_complex_example
      ~compile_when:`Now
      ~on_ambiguity:(`Raise sexp_of_opaque)
    |> Staged.unstage
  in
  let result = of_string "host=foo [12.6] status=error(oh no, code=15) (metric: 2)" in
  print_s
    [%sexp
      (result
       : int
         * kind:[ `Error of string * code:int | `Info | `Warning of string ]
         * host:string
         * float)];
  [%expect {| ((. 2) (~kind (Error ((. "oh no") (~code 15)))) (~host foo) (. 12.6)) |}]
;;
