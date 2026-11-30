open Base
open Base_quickcheck
open Composition_infix
open Re
open Re.Private

module Implementation = struct
  (* ocaml-re currently only uses ISO-8859-1 encoding to interpret characters 128 and
     above, including codes for accented letters that still count as word characters
     according to ocaml-re.

     It does *not* use the highly similar Windows codepage 1252, which defines even more
     letter characters in the 128-159 range.

     To guarantee behavior here satisfies the regex, we need to copy the definition of
     word character as understood by ocaml-re.

     We define the character classes that are testable by zero-width assertions in
     ocaml-re: word_char, nonword_char (meaning not-newline and not-word_char), and
     newline, which partition the space of all characters 0-255.

     Note that "nonword_char" here is not the same as the ocaml-re assertion "nonword
     character", which would also accept a newline. *)
  type char_class =
    | Word_char
    | Nonword_char
    | Newline
  [@@deriving sexp_of, enumerate]

  (* For dealing with zero-width assertions, we care about the [char_class] of the first
     and last characters of a string, if any. *)
  type string_char_class =
    | Empty_string
    | First_last of char_class * char_class
  [@@deriving sexp_of, enumerate]

  (* [Cset.t] is a sorted list (lo, hi) of ints (as char codes), representing a range of
     characters. We define here the sets for word_char, nonword_char (meaning not-newline
     and not-word_char), newline, lowercase, and uppercase *)
  let normalize_cset (raw : (int * int) list) : Cset.t =
    List.map raw ~f:(fun (l, h) ->
      let l = Cset.of_int l in
      let h = Cset.of_int h in
      Cset.cseq (Cset.to_char l) (Cset.to_char h))
      (* split into single contiguous ranges *)
    |> List.reduce ~f:Cset.union (* recombine/sort using union *)
    |> Option.value ~default:Cset.empty (* handle empty list *)
  ;;

  let cset_upper =
    [ Char.to_int 'A', Char.to_int 'Z'; 192, 214; 216, 222 ] |> normalize_cset
  ;;

  let cset_lowercase_offset = 32
  let cset_to_lower s = Cset.offset cset_lowercase_offset s
  let cset_to_upper s = Cset.offset (-cset_lowercase_offset) s
  let cset_lower = cset_to_lower cset_upper

  let cset_case_insens s =
    Cset.union
      s
      (Cset.union
         (cset_to_lower (Cset.inter s cset_upper))
         (cset_to_upper (Cset.inter s cset_lower)))
  ;;

  let cset_wordc =
    [ Char.to_int '0', Char.to_int '9'
    ; Char.to_int 'A', Char.to_int 'Z'
    ; Char.to_int '_', Char.to_int '_'
    ; Char.to_int 'a', Char.to_int 'z'
    ; 170, 170
    ; 181, 181
    ; 186, 186
    ; 192, 214
    ; 216, 246
    ; 248, 255
    ]
    |> normalize_cset
  ;;

  let every_char = Cset.cany
  let cset_newline = Cset.nl
  let cset_nonword = Cset.diff every_char (Cset.union cset_wordc cset_newline)

  let cset_to_char_gen cset =
    Cset.fold_right cset ~init:[] ~f:(fun lo hi list ->
      let lo = Cset.to_int lo in
      let hi = Cset.to_int hi in
      ( Float.of_int (hi - lo + 1)
      , Generator.char_uniform_inclusive (Char.of_int_exn lo) (Char.of_int_exn hi) )
      :: list)
    |> Generator.weighted_union
  ;;

  let char_gen_to_rope = Generator.map ~f:(String.of_char >> Rope.of_string)
  let char_list_gen_to_rope = Generator.map ~f:(String.of_char_list >> Rope.of_string)

  type lookaround_assertion =
    { bos_or_eos : bool
    ; word_char : bool
    ; nonword_char : bool
    ; newline : bool
    }
  [@@deriving compare ~localize, sexp_of, hash]

  let to_assertion bos_or_eos word_char nonword_char newline =
    { bos_or_eos; word_char; nonword_char; newline }
  ;;

  (* [nonword*] assertions include [newline=true] since it is a non-word character *)
  let no_assertion = to_assertion true true true true
  let string_end = to_assertion true false false false
  let newline_or_bos_or_eos = to_assertion true false false true
  let word_or_bos_or_eos = to_assertion true true false false
  let nonword_or_bos_or_eos = to_assertion true false true true
  let word_char = to_assertion false true false false
  (*=let nonword_char          = to_assertion false false true  true *)

  let intersect_assertions acc1 acc2 =
    let bos_or_eos = acc1.bos_or_eos && acc2.bos_or_eos in
    let word_char = acc1.word_char && acc2.word_char in
    let nonword_char = acc1.nonword_char && acc2.nonword_char in
    let newline = acc1.newline && acc2.newline in
    Option.some_if
      (bos_or_eos || word_char || nonword_char || newline)
      { bos_or_eos; word_char; nonword_char; newline }
  ;;

  let match_assertion assertion char_class =
    match char_class with
    | Word_char -> assertion.word_char
    | Nonword_char -> assertion.nonword_char
    | Newline -> assertion.newline
  ;;

  type gen_with_assertions =
    (* The assertion on the character before (and not part of) this string *)
    lookaround_assertion
    * Rope.t Generator.t
    * lookaround_assertion (* The assertion on the character after this string *)

  let sexp_of_gen_with_assertions (before, _, after) =
    Sexp.List
      [ [%sexp_of: lookaround_assertion] before; [%sexp_of: lookaround_assertion] after ]
  ;;

  type gen_split_assertions =
    (float (* Generator weight of the case with the below assertions. Need not sum to 1 *)
    * gen_with_assertions)
      list
  (* This list is expected to be sparse, since assertions (and hence combinations of
     assertions) are rare *)
  [@@deriving sexp_of]

  let sum_weight_init init = List.fold ~init ~f:(fun sum (wt, _) -> sum +. wt)
  let sum_weight = List.fold ~init:0. ~f:(fun sum (wt, _) -> sum +. wt)

  (* This data type carries around lookaround assertions and first/last character classes
     explicitly as a probability distribution outside of Generator.t *)
  module Lookaround_gen_container : sig
    (* This is a map from [string_char_class] -> [gen_split_assertions].

       The weights in the different [gen_split_assertions] are comparable, and is required
       to sum to 1 across everything. *)
    type t [@@deriving sexp_of]

    val create : unit -> t
    val get : t -> string_char_class -> gen_split_assertions
    val set : t -> string_char_class -> gen_split_assertions -> unit
    val get_first_last : t -> char_class -> char_class -> gen_split_assertions
    val set_first_last : t -> char_class -> char_class -> gen_split_assertions -> unit
    val get_empty : t -> gen_split_assertions
    val set_empty : t -> gen_split_assertions -> unit

    (* Maintains the invariant that the total weight in the [gen_split_assertions] sums to
       1 *)
    val normalize : t -> t

    (* Concatenates everything, ignoring the first/last [char_class] distinctions *)
    val to_list : t -> gen_split_assertions
  end = struct
    type t = gen_split_assertions array

    let char_class_index = function
      | Word_char -> 0
      | Nonword_char -> 1
      | Newline -> 2
    ;;

    let num_char_classes = List.length all_of_char_class
    let length_lookaround_gen = List.length all_of_string_char_class

    let index pair =
      match pair with
      | Empty_string -> length_lookaround_gen - 1
      | First_last (first, last) ->
        (char_class_index first * num_char_classes) + char_class_index last
    ;;

    let%expect_test "lookaround_gen_index" =
      let test pair =
        Stdlib.Printf.printf !"%d: %{sexp:string_char_class}\n" (index pair) pair
      in
      List.iter all_of_string_char_class ~f:test;
      [%expect
        {|
        9: Empty_string
        0: (First_last Word_char Word_char)
        3: (First_last Nonword_char Word_char)
        6: (First_last Newline Word_char)
        1: (First_last Word_char Nonword_char)
        4: (First_last Nonword_char Nonword_char)
        7: (First_last Newline Nonword_char)
        2: (First_last Word_char Newline)
        5: (First_last Nonword_char Newline)
        8: (First_last Newline Newline)
        |}]
    ;;

    let create () : t = Array.init length_lookaround_gen ~f:(Fn.const [])
    let get t pair = Array.get t (index pair)
    let set t pair = Array.set t (index pair)
    let get_first_last t first last = get t (First_last (first, last))
    let set_first_last t first last = set t (First_last (first, last))
    let get_empty t = get t Empty_string
    let set_empty t = set t Empty_string

    let sexp_of_t t =
      List.map all_of_string_char_class ~f:(fun pair ->
        Sexp.List
          [ [%sexp_of: string_char_class] pair
          ; [%sexp_of: gen_split_assertions] (get t pair)
          ])
      |> Sexp.List
    ;;

    let normalize t =
      let total_weight = Array.fold t ~init:0. ~f:sum_weight_init in
      Array.map_inplace
        t
        ~f:
          (List.filter_map ~f:(fun (wt, gen) ->
             Option.some_if (Float.( > ) wt Float.epsilon_float) (wt /. total_weight, gen)));
      t
    ;;

    let to_list t = Array.to_list t |> List.concat
  end

  module Lookaround_gen : sig
    type t = Lookaround_gen_container.t [@@deriving sexp_of]

    val of_cset : Cset.t -> t
    val of_zero_width_assertions : lookaround_assertion -> lookaround_assertion -> t
    val union : t list -> t
    val concat : t list -> t
    val repeat : t -> float list -> t

    val map_to_rope_gen
      :  t (* before, already generated length, after -> prefix, suffix *)
      -> f:
           (lookaround_assertion
            -> int
            -> lookaround_assertion
            -> (Rope.t * Rope.t) Generator.t)
      -> Rope.t Generator.t
  end = struct
    type t = Lookaround_gen_container.t [@@deriving sexp_of]

    module Lookaround_assertions_pair = struct
      type t = lookaround_assertion * lookaround_assertion
      [@@deriving compare ~localize, sexp_of, hash]
    end

    let cset_to_gen_s_a cset =
      let total =
        Cset.fold_right cset ~init:0 ~f:(fun lo hi sum ->
          let lo = Cset.to_int lo in
          let hi = Cset.to_int hi in
          sum + hi - lo + 1)
      in
      if total = 0
      then None
      else
        Some
          [ ( Float.of_int total
            , (no_assertion, cset_to_char_gen cset |> char_gen_to_rope, no_assertion) )
          ]
    ;;

    let of_cset cset =
      let cset_wordc = Cset.inter cset cset_wordc in
      let cset_nonword = Cset.inter cset cset_nonword in
      let cset_newline = Cset.inter cset cset_newline in
      let t = Lookaround_gen_container.create () in
      Option.iter
        (cset_to_gen_s_a cset_wordc)
        ~f:(Lookaround_gen_container.set_first_last t Word_char Word_char);
      Option.iter
        (cset_to_gen_s_a cset_nonword)
        ~f:(Lookaround_gen_container.set_first_last t Nonword_char Nonword_char);
      Option.iter
        (cset_to_gen_s_a cset_newline)
        ~f:(Lookaround_gen_container.set_first_last t Newline Newline);
      Lookaround_gen_container.normalize t
    ;;

    let of_zero_width_assertions before after =
      let t = Lookaround_gen_container.create () in
      Lookaround_gen_container.set_empty
        t
        [ 1., (before, Generator.return Rope.empty, after) ];
      t
    ;;

    let empty = of_zero_width_assertions no_assertion no_assertion

    (* Change the order of iteration so that the outermost loop goes through (first, last)
       class pairs (the array in the [t]s).

       Given a weighted list of [gen_split_assertion]s, which are themselves weighted
       lists of (before, generator, after) tuples, map-reduce by collecting everything
       with the same (before, after) assertions.

       Each sub-generator receives the product of the inner and outer weights, and the
       total weight on the (before, after) output sub-generator is the sumproduct.
    *)
    let weighted_union list =
      let assertion_table = Hashtbl.create (module Lookaround_assertions_pair) in
      let t = Lookaround_gen_container.create () in
      List.iter all_of_string_char_class ~f:(fun pair ->
        Hashtbl.clear assertion_table;
        List.iter list ~f:(fun (outer_wt, t) ->
          let gen_s_a = Lookaround_gen_container.get t pair in
          List.iter gen_s_a ~f:(fun (inner_wt, (before, gen, after)) ->
            Hashtbl.add_multi
              assertion_table
              ~key:(before, after)
              ~data:(outer_wt *. inner_wt, gen)));
        Hashtbl.to_alist assertion_table
        (* This sort isn't needed for correctness, but it prevents the behavior from
           depending on Hashtbl iteration order (which is fragile). *)
        |> List.sort ~compare:(fun a b ->
          Comparable.lift Lookaround_assertions_pair.compare ~f:fst a b)
        |> List.filter_map ~f:(fun ((before, after), weighted_gen_list) ->
          let total_weight = sum_weight weighted_gen_list in
          if Float.( > ) total_weight Float.epsilon_float
          then
            Some
              (total_weight, (before, Generator.weighted_union weighted_gen_list, after))
          else None)
        |> Lookaround_gen_container.set t pair);
      Lookaround_gen_container.normalize t
    ;;

    let union list = List.map list ~f:(fun x -> 1., x) |> weighted_union

    (* This isn't matrix multiplication. It's a full double loop:

       (first1, last1) x (first2, last2) -> first1, last2 (first1, last1) x (empty ,
       empty) -> first1, last1 (empty , empty) x (first2, last2) -> first2, last2 (empty ,
       empty) x (empty , empty) -> empty , empty

       where whenever last1 is nonempty, it is checked against the assertions in before2,
       and whenever first2 is nonempty it is checked against the assertions in after1.
       When either assertion fails, this (before, first, last, after)^2 combination is
       dropped.

       Each sub-generator case that remains receives the product of the corresponding
       input weights, and the total weight on a (before, first, last, after) output
       sub-generator is the sumproduct.
    *)
    let append t1 t2 =
      let t = Lookaround_gen_container.create () in
      let assertion_table = Hashtbl.create (module Lookaround_assertions_pair) in
      let collect () =
        Hashtbl.to_alist assertion_table
        |> List.map ~f:(fun ((before, after), weighted_gen_list) ->
          ( sum_weight weighted_gen_list
          , (before, Generator.weighted_union weighted_gen_list, after) ))
      in
      List.iter
        (Lookaround_gen_container.get_empty t1)
        ~f:(fun (wt1, (before1, gen, after1)) ->
          List.iter
            (Lookaround_gen_container.get_empty t2)
            ~f:(fun (wt2, (before2, _, after2)) ->
              (* gen is empty string, can ignore *)
              (* If both empty strings, both before assertions apply (intersected), as
                 well as both after assertions. *)
              Option.both
                (intersect_assertions before1 before2)
                (intersect_assertions after1 after2)
              |> Option.iter ~f:(fun asserts ->
                Hashtbl.add_multi assertion_table ~key:asserts ~data:(wt1 *. wt2, gen))));
      Lookaround_gen_container.set_empty t (collect ());
      List.iter all_of_char_class ~f:(fun first1 ->
        List.iter all_of_char_class ~f:(fun last2 ->
          Hashtbl.clear assertion_table;
          List.iter
            (Lookaround_gen_container.get_first_last t1 first1 last2)
            ~f:(fun (wt1, (before1, gen, after1)) ->
              List.iter
                (Lookaround_gen_container.get_empty t2)
                ~f:(fun (wt2, (before2, _, after2)) ->
                  (* When the second half is empty string, apply before2 to last1,
                     intersect after1 and after2, pass through first1 and last1. *)
                  if match_assertion before2 last2
                  then
                    Option.iter (intersect_assertions after1 after2) ~f:(fun after_r ->
                      Hashtbl.add_multi
                        assertion_table
                        ~key:(before1, after_r)
                        ~data:(wt1 *. wt2, gen))));
          List.iter
            (Lookaround_gen_container.get_empty t1)
            ~f:(fun (wt1, (before1, _, after1)) ->
              List.iter
                (Lookaround_gen_container.get_first_last t2 first1 last2)
                ~f:(fun (wt2, (before2, gen, after2)) ->
                  (* When the first half is empty string, apply after1 to first2,
                     intersect before1 and before2, pass through first2 and last2. *)
                  if match_assertion after1 first1
                  then
                    Option.iter (intersect_assertions before1 before2) ~f:(fun before_r ->
                      Hashtbl.add_multi
                        assertion_table
                        ~key:(before_r, after2)
                        ~data:(wt1 *. wt2, gen))));
          List.iter all_of_char_class ~f:(fun last1 ->
            List.iter all_of_char_class ~f:(fun first2 ->
              List.iter
                (Lookaround_gen_container.get_first_last t1 first1 last1)
                ~f:(fun (wt1, (before1, gen1, after1)) ->
                  List.iter
                    (Lookaround_gen_container.get_first_last t2 first2 last2)
                    ~f:(fun (wt2, (before2, gen2, after2)) ->
                      if match_assertion after1 first2 && match_assertion before2 last1
                      then
                        Hashtbl.add_multi
                          assertion_table
                          ~key:(before1, after2)
                          ~data:(wt1 *. wt2, Generator.map2 gen1 gen2 ~f:Rope.( ^ ))))));
          Lookaround_gen_container.set_first_last t first1 last2 (collect ())));
      Lookaround_gen_container.normalize t
    ;;

    let concat list = List.reduce list ~f:append |> Option.value ~default:empty

    (* since we now have weights outside Generator.t, it takes special handling to thread
       the probabilities (mostly) correctly with repeats (can't just Generator.bind)

       weight is a list where prob.(n) is the weight on t repeated n times
    *)
    let repeat t weight =
      List.folding_map weight ~init:empty ~f:(fun gen prob -> append gen t, (prob, gen))
      |> weighted_union
    ;;

    let map_to_rope_gen t ~f =
      let list =
        Lookaround_gen_container.to_list t
        |> List.map ~f:(fun (weight, (before, gen, after)) ->
          let gen =
            let open Generator.Let_syntax in
            let%bind rope = gen in
            let%map prefix, suffix = f before (Rope.length rope) after in
            Rope.concat [ prefix; rope; suffix ]
          in
          weight, gen)
      in
      match list with
      | [] -> failwith "Re_quickcheck.compile: regex matches no strings"
      | _ -> Generator.weighted_union list
    ;;
  end

  let gen_any_char = Generator.char_uniform_inclusive '\000' '\255'

  let gen_match_assertion_nonempty acc =
    let cset = if acc.word_char then cset_wordc else Cset.empty in
    let cset = if acc.nonword_char then Cset.union cset cset_nonword else cset in
    let cset = if acc.newline then Cset.union cset cset_newline else cset in
    cset_to_char_gen cset |> char_gen_to_rope
  ;;

  let gen_match_assertion acc =
    if acc.bos_or_eos
    then Generator.return Rope.empty
    else gen_match_assertion_nonempty acc
  ;;

  let rec compile_cset ~case regex =
    match View.view regex with
    | Set set -> if case then set else cset_case_insens set
    | Alternative list ->
      List.map list ~f:(compile_cset ~case) |> List.fold ~init:Cset.empty ~f:Cset.union
    | Intersection list ->
      List.map list ~f:(compile_cset ~case) |> List.fold ~init:every_char ~f:Cset.inter
    | Complement list ->
      List.map list ~f:(compile_cset ~case)
      |> List.fold ~init:Cset.empty ~f:Cset.union
      |> Cset.diff every_char
    | Difference (in_, out) -> Cset.diff (compile_cset ~case in_) (compile_cset ~case out)
    | _ -> failwith "Re_quickcheck.compile_cset: not a character set"
  ;;

  let anchored_string_end { bos_or_eos; word_char; nonword_char; newline } =
    bos_or_eos && not (word_char || nonword_char || newline)
  ;;

  let rec compile_generator ~case regex =
    match View.view regex with
    | Sem (_, inner)
    | Sem_greedy (_, inner)
    | Group (_ (* optional group name *), inner)
    | No_group inner
    | Nest inner
    | Pmark (_, inner) -> compile_generator ~case inner
    | Case inner -> compile_generator ~case:true inner
    | No_case inner -> compile_generator ~case:false inner
    | Set _ | Intersection _ | Complement _ | Difference _ ->
      compile_cset ~case regex |> Lookaround_gen.of_cset
    | Alternative list ->
      List.map list ~f:(compile_generator ~case) |> Lookaround_gen.union
    | Sequence list -> List.map list ~f:(compile_generator ~case) |> Lookaround_gen.concat
    | Repeat (inner, min, max_opt) ->
      let inner_gen = compile_generator ~case inner in
      let weight =
        let prefix = List.init min ~f:(Fn.const 0.) in
        let suffix =
          match max_opt with
          | None -> List.init 50 ~f:(fun i -> Float.( ** ) 0.75 (Float.of_int i))
          | Some max -> List.init (max - min + 1) ~f:(Fn.const 1.)
        in
        prefix @ suffix
      in
      Lookaround_gen.repeat inner_gen weight
    | Beg_of_line ->
      Lookaround_gen.of_zero_width_assertions newline_or_bos_or_eos no_assertion
    | End_of_line ->
      Lookaround_gen.of_zero_width_assertions no_assertion newline_or_bos_or_eos
    | Beg_of_word ->
      Lookaround_gen.of_zero_width_assertions nonword_or_bos_or_eos word_or_bos_or_eos
    | End_of_word ->
      Lookaround_gen.of_zero_width_assertions word_or_bos_or_eos nonword_or_bos_or_eos
    (* we do not distinguish between start of string vs start of matched substring *)
    | Start | Beg_of_str ->
      Lookaround_gen.of_zero_width_assertions string_end no_assertion
    (* we do not distinguish between end of string vs end of matched substring *)
    | Stop | End_of_str -> Lookaround_gen.of_zero_width_assertions no_assertion string_end
    (* to deal with last_end_of_line without adding lookahead >1, desugar it *)
    | Last_end_of_line -> compile_generator ~case (alt [ eos; seq [ char '\n'; eos ] ])
    (* to deal with the both-word or both-nonword without adding logical inference,
       desugar it *)
    | Not_bound ->
      Lookaround_gen.union [ Lookaround_gen.of_zero_width_assertions word_char word_char ]
  ;;

  let generator_end_unanchored ~before assert_ extra =
    if extra > 0
    then (
      let gen_end = gen_match_assertion_nonempty assert_ in
      if extra > 1
      then (
        let gen_affix =
          List.init (extra - 1) ~f:(Fn.const gen_any_char)
          |> Generator.all
          |> char_list_gen_to_rope
        in
        Generator.map2 gen_end gen_affix ~f:(fun end_ affix ->
          if before then Rope.( ^ ) affix end_ else Rope.( ^ ) end_ affix))
      else gen_end)
    else gen_match_assertion assert_
  ;;

  let compile_generator_end ~anchored before length after =
    if anchored
    then Generator.both (gen_match_assertion before) (gen_match_assertion after)
    else (
      let before_anchored = anchored_string_end before in
      let after_anchored = anchored_string_end after in
      let open Generator.Let_syntax in
      let%bind size = Generator.size in
      let%bind before_extra, after_extra =
        if length >= size || (before_anchored && after_anchored)
        then Generator.return (0, 0)
        else (
          let max_extra = size - length in
          let%bind subtr =
            Generator.int_geometric ~p:0.25 0 |> Generator.filter ~f:(( >= ) max_extra)
          in
          let extra = max_extra - subtr in
          if extra = 0
          then Generator.return (0, 0)
          else if before_anchored
          then Generator.return (0, extra)
          else if after_anchored
          then Generator.return (extra, 0)
          else (
            let%map before_extra = Generator.int_inclusive 0 extra in
            before_extra, extra - before_extra))
      in
      Generator.both
        (generator_end_unanchored ~before:true before before_extra)
        (generator_end_unanchored ~before:false after after_extra))
  ;;

  let generate_one_error gen =
    let gen_new_char =
      (* weight heavily on generating regex special chars *)
      Generator.weighted_union
        [ 1., Generator.of_list (String.to_list "\\()*+?"); 5., gen_any_char ]
    in
    let open Generator.Let_syntax in
    let%bind length, list = gen in
    let%bind type_of_error =
      Generator.int_uniform_inclusive 0 (if length > 0 then 2 else 0)
    in
    match type_of_error with
    | 0 ->
      (* insert *)
      let%bind error_at = Generator.int_uniform_inclusive 0 length in
      let%map new_char = gen_new_char in
      let #(before, after) = List.split_n list error_at in
      length + 1, before @ [ new_char ] @ after
    | 1 ->
      (* change *)
      let%bind error_at = Generator.int_uniform_inclusive 0 (length - 1) in
      let%map new_char = gen_new_char in
      length, List.mapi list ~f:(fun i c -> if i = error_at then new_char else c)
    | 2 ->
      (* delete *)
      let%map error_at = Generator.int_uniform_inclusive 0 (length - 1) in
      length - 1, List.filteri list ~f:(fun i _ -> not (i = error_at))
    | _ -> assert false
  ;;

  let generate_errors rope =
    let open Generator.Let_syntax in
    let%bind num_errors = Generator.int_geometric ~p:0.5 0 in
    let string = Rope.to_string rope in
    let length = String.length string in
    let list = String.to_list string in
    Generator.return (length, list)
    |> Fn.apply_n_times ~n:num_errors generate_one_error
    |> Generator.map ~f:snd
    |> char_list_gen_to_rope
  ;;

  let compile_rope ?(anchored = false) ?(errors = false) regex =
    compile_generator ~case:true regex
    |> Lookaround_gen.map_to_rope_gen ~f:(compile_generator_end ~anchored)
    |> Generator.bind ~f:(if errors then generate_errors else Generator.return)
  ;;

  let compile_string ?anchored ?errors regex =
    compile_rope ?anchored ?errors regex |> Generator.map ~f:Rope.to_string
  ;;
end

include Implementation
module For_unit_tests = Implementation
