open! Base

type t = Int64_u.t iarray

let%template[@mode m = (global, local)] compare (a @ m) (b @ m) =
  let module As_unsigned = struct
    type t = Int64_u.t

    (* Flipping the sign bit maps between signed order and unsigned order. *)
    let compare a b =
      let f x = Int64_u.( lxor ) x Int64_u.min_value in
      Int64_u.compare (f a) (f b)
    ;;
  end
  in
  match a, b with
  | [: a1; a2; a3; a4 :], [: b1; b2; b3; b4 :] ->
    [%compare: #(As_unsigned.t * As_unsigned.t * As_unsigned.t * As_unsigned.t)]
      #(a4, a3, a2, a1)
      #(b4, b3, b2, b1)
  | _ -> assert false
;;

let lookup_int (t : t) int =
  let set = t.:(int lsr 6) in
  let bit_index = int land 0x3F in
  Int64_u.O.(set land (#1L lsl bit_index) <> #0L)
;;

let mem (t : t) char =
  let int = Char.to_int char in
  lookup_int t int
;;

let of_ranges (ranges : (Char.t * Char.t) list @ local) =
  let array = Array.create ~len:4 #0L in
  (List.iter [@mode local]) ranges ~f:(fun (a, b) ->
    let a = Char.to_int a in
    let b = Char.to_int b in
    if a <= b
    then
      for i = a to b do
        let set_index = i lsr 6 in
        let bit_index = i land 0x3F in
        array.(set_index) <- Int64_u.O.(array.(set_index) lor (#1L lsl bit_index))
      done);
  Iarray.unsafe_of_array__promise_no_mutation array
;;

let empty = of_ranges []

let complement =
  let f = Int64_u.lnot in
  function
  | [: s1; s2; s3; s4 :] -> [: f s1; f s2; f s3; f s4 :]
  | _ -> assert false
;;

let all = complement empty

let create f =
  let array = Array.create ~len:4 #0L in
  (List.iter [@mode local]) Char.all ~f:(fun c ->
    if f c
    then (
      let c = Char.to_int c in
      let set_index = c lsr 6 in
      let bit_index = c land 0x3F in
      array.(set_index) <- Int64_u.O.(array.(set_index) lor (#1L lsl bit_index))));
  Iarray.unsafe_of_array__promise_no_mutation array
;;

let combine ~when_empty ~f = function
  | [] -> when_empty
  | [ a ] -> a
  | [: s1; s2; s3; s4 :] :: rest ->
    let array = [| s1; s2; s3; s4 |] in
    List.iter rest ~f:(function
      | [: s1; s2; s3; s4 :] ->
        array.(0) <- f array.(0) s1;
        array.(1) <- f array.(1) s2;
        array.(2) <- f array.(2) s3;
        array.(3) <- f array.(3) s4
      | _ -> assert false);
    Iarray.unsafe_of_array__promise_no_mutation array
  | _ -> assert false
;;

let intersection t = combine ~f:Int64_u.( land ) ~when_empty:all t
let union t = combine ~f:Int64_u.( lor ) ~when_empty:empty t

(* The following are not trying to be fast *)
let to_ranges t =
  List.filter Char.all ~f:(fun c -> mem t c)
  |> List.group ~break:(fun a b -> Char.to_int b <> Char.to_int a + 1)
  |> List.filter_map_or_null ~f:(function
    | [] -> Null
    | first :: rest ->
      (match Nonempty_list.of_list rest with
       | None -> This (first, first)
       | Some rest -> This (first, Nonempty_list.last rest)))
;;

let sexp_of_t t =
  let sexp_of_char_range (a, b) =
    Sexp.Atom
      (if Char.equal a b then Char.to_string a else [%string "%{a#Char}-%{b#Char}"])
  in
  to_ranges t |> [%sexp_of: char_range list]
;;

let length = function
  | [: s1; s2; s3; s4 :] ->
    Int64_u.O.(
      Int64_u.popcount s1
      + Int64_u.popcount s2
      + Int64_u.popcount s3
      + Int64_u.popcount s4)
    |> Int64_u.to_int_exn
  | _ -> assert false
;;
