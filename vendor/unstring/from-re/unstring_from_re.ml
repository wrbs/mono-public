open! Base

module Model = struct
  type t =
    | Sequence of t list
    | Alternative of t list
    | Repeat of (t * lower:int * upper:int option)
    | Char of Char_set.t
    | Literal of string
  [@@deriving sexp_of]

  (* Some form of simplification is desirable, as the direct Re AST can be quite
     convoluted. The simplification can be presumed correct given the extensive quickcheck
     tests for this module. *)
  let sequence ts =
    let flattened =
      List.concat_map ts ~f:(function
        | Sequence ts -> ts
        | _ as t -> [ t ])
    in
    let merged =
      List.group flattened ~break:(fun a b ->
        match a, b with
        | Literal _, Literal _ -> false
        | _ -> true)
      |> List.map ~f:(function
        | [ t ] -> t
        | ts ->
          List.map ts ~f:(function
            | Literal literal -> literal
            | _ -> assert false)
          |> String.concat
          |> Literal)
    in
    match merged with
    | [ t ] -> t
    | ts -> Sequence ts
  ;;

  let alternative ts =
    let flattened =
      List.concat_map ts ~f:(function
        | Alternative ts -> ts
        | _ as t -> [ t ])
    in
    match flattened with
    | [ t ] -> t
    | ts -> Alternative ts
  ;;

  let repeat t ~lower ~upper =
    match lower, upper with
    | 1, Some 1 -> t
    | _ -> Repeat (t, ~lower, ~upper)
  ;;

  let char char_set =
    match Char_set.to_ranges char_set with
    | [] -> Alternative []
    | [ (l, r) ] ->
      if [%equal: char] l r then Literal (String.of_char l) else Char char_set
    | _ -> Char char_set
  ;;
end

(* [re]'s AST uses case/no case, and its character sets work on latin-1, so we need to add
   support for making a set caseless. *)
let latin1_case_insensitive char_set =
  let is_uppercase = function
    (* 0xDF is ß, 0xFF is ÿ. They're not case counterparts. *)
    | 'A' .. 'Z' | '\xC0' .. '\xD6' | '\xD8' .. '\xDE' -> true
    | _ -> false
  in
  let toggle_case c =
    if is_uppercase c
    then Char.of_int_exn (Char.to_int c + 32)
    else (
      match Char.of_int (Char.to_int c - 32) with
      | Some c' -> if is_uppercase c' then c' else c
      | None -> c)
  in
  Char_set.create (fun c ->
    Char_set.mem char_set c || Char_set.mem char_set (toggle_case c))
;;

let re_t_conversion_error re_t message =
  let re_t =
    let buffer = Buffer.create 1024 in
    let formatter = Stdlib.Format.formatter_of_buffer buffer in
    Re.pp formatter re_t;
    Stdlib.Format.pp_print_flush formatter ();
    Buffer.contents buffer
  in
  Or_error.error_s [%message message (re_t : string)]
;;

let model_of_either = function
  | `Model model -> model
  | `Char_set char_set -> Model.char char_set
;;

let char_set_of_either = function
  | `Model _ -> None
  | `Char_set char_set -> Some char_set
;;

let rec of_re_t (re_t : Re.t) ~case_sensitive
  : [ `Model of Model.t | `Char_set of Char_set.t ] Or_error.t
  =
  let not_a_char_set_error () =
    re_t_conversion_error
      re_t
      "Intersection, complements, and difference are only supported on character sets"
  in
  match Re.View.view re_t with
  | Set set ->
    let set =
      List.map (Re.View.Cset.view set) ~f:(fun range ->
        Re.View.Cset.Range.first range, Re.View.Cset.Range.last range)
      |> Char_set.of_ranges
    in
    `Char_set (if case_sensitive then set else latin1_case_insensitive set) |> Ok
  | Intersection re_ts ->
    let%bind.Or_error char_sets =
      List.map re_ts ~f:(char_set_of_re_t ~case_sensitive) |> Or_error.all
    in
    (match Option.all char_sets with
     | None -> not_a_char_set_error ()
     | Some char_sets -> `Char_set (Char_set.intersection char_sets) |> Ok)
  | Complement re_ts ->
    let%bind.Or_error char_sets =
      List.map re_ts ~f:(char_set_of_re_t ~case_sensitive) |> Or_error.all
    in
    (match Option.all char_sets with
     | None -> not_a_char_set_error ()
     | Some char_sets -> `Char_set (Char_set.union char_sets |> Char_set.complement) |> Ok)
  | Difference (a, b) ->
    let%bind.Or_error a = char_set_of_re_t a ~case_sensitive
    and b = char_set_of_re_t b ~case_sensitive in
    (match a, b with
     | None, _ | _, None -> not_a_char_set_error ()
     | Some a, Some b ->
       `Char_set (Char_set.intersection [ a; Char_set.complement b ]) |> Ok)
  | Case re_t -> of_re_t re_t ~case_sensitive:true
  | No_case re_t -> of_re_t re_t ~case_sensitive:false
  | Sequence re_ts ->
    let%map.Or_error ts =
      List.map re_ts ~f:(model_of_re_t ~case_sensitive) |> Or_error.all
    in
    `Model (Model.sequence ts)
  | Alternative re_ts ->
    let%map.Or_error ts = List.map re_ts ~f:(of_re_t ~case_sensitive) |> Or_error.all in
    (match List.map ts ~f:char_set_of_either |> Option.all with
     | Some char_sets -> `Char_set (Char_set.union char_sets)
     | None -> `Model (List.map ts ~f:model_of_either |> Model.alternative))
  | Repeat (content, lower, upper) ->
    let%map.Or_error content = model_of_re_t content ~case_sensitive in
    `Model (Model.repeat content ~lower ~upper)
  | Beg_of_line
  | End_of_line
  | Beg_of_word
  | End_of_word
  | Not_bound
  | Beg_of_str
  | End_of_str
  | Last_end_of_line
  | Start
  | Stop -> re_t_conversion_error re_t "0-width assertions not supported yet by unstring"
  | Sem_greedy (`Greedy, content) -> of_re_t content ~case_sensitive
  | Sem ((`First | `Longest | `Shortest), _) | Sem_greedy (`Non_greedy, _) ->
    re_t_conversion_error
      re_t
      "match semantics are not supported by unstring, as it matches all possible values"
  | Group (Some _, _) ->
    re_t_conversion_error re_t "named groups not supported by unstring"
  | Group (None, content) -> of_re_t content ~case_sensitive
  | No_group content -> of_re_t content ~case_sensitive
  | Nest _ -> re_t_conversion_error re_t "nest not supported by unstring"
  | Pmark (_, _) -> re_t_conversion_error re_t "pmark not supported by unstring"

and model_of_re_t re_t ~case_sensitive =
  of_re_t re_t ~case_sensitive |> Or_error.map ~f:model_of_either

and char_set_of_re_t re_t ~case_sensitive =
  of_re_t re_t ~case_sensitive |> Or_error.map ~f:char_set_of_either
;;

let of_re_t (re_t : Re.t) = model_of_re_t re_t ~case_sensitive:true
