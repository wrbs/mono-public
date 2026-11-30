open! Core

module Re_model = struct
  type bound = (int[@quickcheck.generator Int.gen_incl 0 5])
  [@@deriving quickcheck, sexp_of]

  type zero_width_assertion =
    | Beginning_of_line
    | End_of_line
    | Beginning_of_word
    | End_of_word
    | Not_boundary
    | Beginning_of_string
    | End_of_string
    | Last_end_of_line
    | Start
    | Stop
  [@@deriving quickcheck, sexp_of]

  type match_semantics =
    | First
    | Longest
    | Shortest
    | Greedy
    | Non_greedy
  [@@deriving quickcheck, sexp_of]

  type t =
    | Sequence of t list
    | Alternative of t list
    | Repeat of (t * lower:bound * upper_delta:bound option)
    | Set of string
    | Character of char
    | Range of char * char
    | Empty
    | Epsilon
    | Intersection of t list
    | Complement of t list
    | Difference of t * t
    | Case of t
    | No_case of t
    | Zero_width_assertion of zero_width_assertion
    | Match_semantics of match_semantics * t
    | Group of (t * name:string option)
    | No_group of t
    | Nest of t
    | Mark of t
    | Literal of string
  [@@deriving quickcheck, sexp_of]

  let zero_width_assertion_to_re_t = function
    | Beginning_of_line -> Re.bol
    | End_of_line -> Re.eol
    | Beginning_of_word -> Re.bow
    | End_of_word -> Re.eow
    | Not_boundary -> Re.not_boundary
    | Beginning_of_string -> Re.bos
    | End_of_string -> Re.eos
    | Last_end_of_line -> Re.leol
    | Start -> Re.start
    | Stop -> Re.stop
  ;;

  let apply_match_semantics semantics re_t =
    match semantics with
    | First -> Re.first re_t
    | Longest -> Re.longest re_t
    | Shortest -> Re.shortest re_t
    | Greedy -> Re.greedy re_t
    | Non_greedy -> Re.non_greedy re_t
  ;;

  let rec to_re_t : t -> Re.t = function
    | Sequence ts -> Re.seq (List.map ts ~f:to_re_t)
    | Alternative ts -> Re.alt (List.map ts ~f:to_re_t)
    | Repeat (t, ~lower, ~upper_delta) ->
      Re.repn (to_re_t t) lower (Option.map upper_delta ~f:(( + ) lower))
    | Set chars -> Re.set chars
    | Character char -> Re.char char
    | Range (a, b) -> Re.rg (Char.min a b) (Char.max a b)
    | Empty -> Re.empty
    | Epsilon -> Re.epsilon
    | Intersection ts -> Re.inter (List.map ts ~f:to_re_t)
    | Complement ts -> Re.compl (List.map ts ~f:to_re_t)
    | Difference (a, b) -> Re.diff (to_re_t a) (to_re_t b)
    | Case t -> Re.case (to_re_t t)
    | No_case t -> Re.no_case (to_re_t t)
    | Zero_width_assertion assertion -> zero_width_assertion_to_re_t assertion
    | Match_semantics (semantics, t) -> apply_match_semantics semantics (to_re_t t)
    | Group (t, ~name) -> Re.group ?name (to_re_t t)
    | No_group t -> Re.no_group (to_re_t t)
    | Nest t -> Re.nest (to_re_t t)
    | Mark t -> Re.mark (to_re_t t) |> snd
    | Literal literal -> Re.str literal
  ;;
end

module Model = struct
  type t = Unstring_from_re.Model.t =
    | Sequence of t list
    | Alternative of t list
    | Repeat of (t * lower:int * upper:int option)
    | Char of Char_set.t
    | Literal of string
  [@@deriving compare, sexp_of]

  let quickcheck_generator =
    Quickcheck.Generator.filter_map
      [%quickcheck.generator: Re_model.t]
      ~f:(fun re_model ->
        Or_error.try_with (fun () -> Re_model.to_re_t re_model)
        |> Or_error.bind ~f:Unstring_from_re.of_re_t
        |> Or_error.ok)
  ;;

  let quickcheck_shrinker = Quickcheck.Shrinker.empty ()

  let rec to_unstring : t -> unit Unstring.t = function
    | Sequence ts -> List.map ts ~f:to_unstring |> Unstring.all_unit
    | Alternative ts -> List.map ts ~f:to_unstring |> Unstring.choice
    | Repeat (t, ~lower, ~upper) ->
      let upper =
        Option.value_map upper ~default:Unbounded ~f:(fun upper -> Incl upper)
      in
      Unstring.multiple ~bounds:(Incl lower, upper) (to_unstring t)
    | Char char_set -> Unstring.char (Fun (fun c -> Char_set.mem char_set c))
    | Literal literal -> Unstring.lit literal
  ;;

  let rec embed_as_re_t : t -> Re.t = function
    | Sequence ts -> Re.seq (List.map ts ~f:embed_as_re_t)
    | Alternative ts -> Re.alt (List.map ts ~f:embed_as_re_t)
    | Repeat (t, ~lower, ~upper) ->
      Re.repn (embed_as_re_t t) lower (Option.map upper ~f:(Int.max lower))
    | Char char_set ->
      (match Char_set.to_ranges char_set with
       | [] -> Re.set ""
       | ranges -> Re.alt (List.map ranges ~f:(fun (lower, upper) -> Re.rg lower upper)))
    | Literal literal -> Re.str literal
  ;;

  let parens pcre = [%string "(%{pcre})"]
  let empty_character_set_pcre = "[^\x00-\xff]"
  let character_pcre char = Printf.sprintf "\\x%02x" (Char.to_int char)

  let rec embed_as_pcre : t -> string = function
    | Sequence ts -> List.map ts ~f:embed_as_pcre |> String.concat
    | Alternative [] -> empty_character_set_pcre
    | Alternative ts -> List.map ts ~f:embed_as_pcre |> String.concat ~sep:"|" |> parens
    | Repeat (t, ~lower, ~upper) ->
      let upper = Option.map upper ~f:(Int.max lower) in
      let repetition =
        match upper with
        | None -> Printf.sprintf "{%d,}" lower
        | Some upper when lower = upper -> Printf.sprintf "{%d}" lower
        | Some upper -> Printf.sprintf "{%d,%d}" lower upper
      in
      parens (embed_as_pcre t) ^ repetition
    | Char char_set ->
      (match Char_set.to_ranges char_set with
       | [] -> empty_character_set_pcre
       | ranges ->
         List.concat_map ranges ~f:(fun (lower, upper) ->
           List.range (Char.to_int lower) (Char.to_int upper) ~stop:`inclusive
           |> List.map ~f:(fun code -> Char.of_int_exn code |> character_pcre))
         |> String.concat ~sep:"|"
         |> parens)
    | Literal literal -> Re.Pcre.quote literal
  ;;
end

let print_conversion re_t =
  Unstring_from_re.of_re_t re_t |> [%sexp_of: Model.t Or_error.t] |> print_s
;;

let%expect_test "supported Re.t examples" =
  [ Re.str "abc"
  ; Re.seq [ Re.str "ab"; Re.opt (Re.set "cd") ]
  ; Re.alt [ Re.char 'a'; Re.char 'b' ]
  ]
  |> List.iter ~f:print_conversion;
  [%expect
    {|
    (Ok (Literal abc))
    (Ok
     (Sequence
      ((Literal ab) (Repeat ((. (Char (c-d))) (~lower 0) (~upper (1)))))))
    (Ok (Char (a-b)))
    |}]
;;

let%expect_test "unsupported Re.t examples" =
  [ Re.bos; Re.group ~name:"capture" (Re.str "abc") ] |> List.iter ~f:print_conversion;
  [%expect
    {|
    (Error
     ("0-width assertions not supported yet by unstring" (re_t Beg_of_str)))
    (Error
     ("named groups not supported by unstring"
      (re_t "(Named_group capture (Sequence (Set 97)(Set 98)(Set 99)))")))
    |}]
;;

(* This test shows that
   {v
   re --> model
   re --> model --> re --> model
   v}
   are equivalent
*)
let%expect_test "embedding a model as Re.t round-trips" =
  let%quick_test prop (model : Model.t) =
    let roundtripped_model =
      Model.embed_as_re_t model |> Unstring_from_re.of_re_t |> Or_error.ok_exn
    in
    [%test_result: Model.t] roundtripped_model ~expect:model
  in
  [%expect {| |}]
;;

(* This test shows that
   {v
   re --> model
   re --> model --> pcre --> model
   v}
   are equivalent
*)
let%expect_test "embedding a model as PCRE string round-trips" =
  let%quick_test prop (model : Model.t) =
    let roundtripped_model =
      Model.embed_as_pcre model
      |> Re.Pcre.re
      |> Unstring_from_re.of_re_t
      |> Or_error.ok_exn
    in
    [%test_result: Model.t] roundtripped_model ~expect:model
  in
  [%expect {| |}]
;;

module Testcase = struct
  module Re = struct
    include Re

    let sexp_of_t re =
      let buffer = Buffer.create 128 in
      let formatter = Stdlib.Format.formatter_of_buffer buffer in
      Re.pp formatter re;
      Stdlib.Format.pp_print_flush formatter ();
      Buffer.contents buffer |> [%sexp_of: string]
    ;;
  end

  type t =
    { re : Re.t
    ; samples : string list
    }
  [@@deriving sexp_of]

  let quickcheck_generator =
    let open Quickcheck.Generator.Let_syntax in
    let%bind re, sample_generator =
      Quickcheck.Generator.filter_map
        [%quickcheck.generator: Re_model.t]
        ~f:(fun re_model ->
          Or_error.try_with (fun () ->
            let re = Re_model.to_re_t re_model in
            let (_ : Model.t) = Unstring_from_re.of_re_t re |> Or_error.ok_exn in
            re, Re_quickcheck.compile_string ~anchored:true ~errors:true re)
          |> Or_error.ok)
    in
    let%map samples = Quickcheck.Generator.list_with_length 100 sample_generator in
    { re; samples }
  ;;

  let quickcheck_shrinker : t Quickcheck.Shrinker.t = Quickcheck.Shrinker.empty ()
end

(* End-to-end: showing that the semantics of the resulting Unstring.t are equivalent to
   the source Re.t, if anchored.
*)
let%expect_test "Re and Unstring matching are equivalent" =
  let%quick_test prop ({ re; samples } : Testcase.t) =
    let unstring =
      Unstring_from_re.of_re_t re
      |> Or_error.ok_exn
      |> Model.to_unstring
      |> Unstring.compile
    in
    let re = Re.seq [ Re.bos; re; Re.eos ] |> Re.compile in
    let re_results = List.map samples ~f:(fun sample -> sample, Re.execp re sample) in
    let unstring_results =
      List.map samples ~f:(fun sample ->
        ( sample
        , Unstring.Compiled.run_all_parses unstring sample
          |> Sequence.hd
          |> Option.is_some ))
    in
    [%test_result: (string * bool) list] unstring_results ~expect:re_results
  in
  [%expect {| |}]
;;
