open! Core
open! Ints

let b0 n = U16.to_int n lsr 8 |> Char.of_int_exn
let b1 n = U16.to_int n land 0xFF |> Char.of_int_exn

module Section_data = struct
  type t = U16.t iarray

  include Hexdump.Of_indexable (struct
      type nonrec t = t

      let length t = Iarray.length t * 2

      let get t offset =
        let idx = offset / 2 in
        let byte = if offset land 1 = 0 then `hi else `lo in
        let n = t.:(idx) in
        match byte with
        | `hi -> b0 n
        | `lo -> b1 n
      ;;
    end)
end

module Section = struct
  type t =
    { start : U16.t
    ; data : Section_data.Hexdump.t
    }
  [@@deriving sexp_of]
end

type t = { sections : Section.t iarray } [@@deriving sexp_of]

let magic = "WISC"

let num_bytes t =
  String.length magic
  + 2
  (* for num_sections *)
  + Iarray.sum (module Int) t.sections ~f:(fun { data; _ } ->
    2 (* start *) + 2 (* len *) + (2 * Iarray.length data))
;;

let write t ~f:(emit @ local) =
  String.iter magic ~f:emit;
  let add n =
    emit (b0 n);
    emit (b1 n)
  in
  let add' n = add (U16.of_int_exn n) in
  add' (Iarray.length t.sections);
  Iarray.iter t.sections ~f:(fun { start; data } ->
    add start;
    add' (Iarray.length data));
  Iarray.iter t.sections ~f:(fun { data; _ } -> Iarray.iter data ~f:add) [@nontail]
;;

let read_exn (get : unit -> char) =
  let actual_magic = String.init 4 ~f:(fun _ -> get ()) in
  [%test_result: string] ~expect:magic actual_magic;
  let get_u16 () =
    let hi = Char.to_int (get ()) in
    let lo = Char.to_int (get ()) in
    U16.of_int_exn ((hi lsl 8) lor lo)
  in
  let get_int () = get_u16 () |> U16.to_int in
  let num_sections = get_int () in
  let section_headers =
    Iarray.init num_sections ~f:(fun _ ->
      let start = get_u16 () in
      let len = get_int () in
      ~start, ~len)
  in
  let sections =
    Iarray.map section_headers ~f:(fun (~start, ~len) : Section.t ->
      let data = Iarray.init len ~f:(fun _ -> get_u16 ()) in
      { start; data })
  in
  { sections }
;;

let with_counter f =
  let count = ref 0 in
  exclave_
  stage (fun arg ->
    let n = !count in
    count := n + 1;
    f n arg)
;;

let to_string t =
  let bytes = Bytes.create (num_bytes t) in
  let () =
    let bytes = borrow_ bytes in
    let emit = with_counter (fun idx x -> Bytes.set bytes idx x) |> unstage in
    write t ~f:emit
  in
  Bytes.unique_to_string bytes
;;

let of_string s =
  let len = String.length s in
  let exception Eof of int in
  let get =
    with_counter (fun idx () -> if idx < len then String.nget s idx else raise (Eof idx))
    |> unstage
  in
  match read_exn get with
  | exception Eof idx -> failwithf "Rom_file.of_string: out of input at pos %d" idx ()
  | t ->
    (match get () with
     | exception Eof _ -> t
     | _ -> failwith "Rom_file.of_string: unparsed data at end")
;;
