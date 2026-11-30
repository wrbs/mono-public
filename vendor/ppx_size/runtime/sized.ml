type ('a : any) t = int

external create
  : ('a : any mod separable).
  'a array -> 'a t
  = "%array_element_size_in_bytes"
[@@layout_poly]

let array_element_size_in_bytes t = t

let array_element_size_in_words_exn t =
  let mask, shift =
    match Sys.word_size with
    | 32 -> 0b11, 2
    | 64 -> 0b111, 3
    | _ -> assert false
  in
  match t land mask with
  | 0 -> t lsr shift
  | _ ->
    failwith "Sized.array_element_size_in_words_exn: size is not a whole number of words"
;;
