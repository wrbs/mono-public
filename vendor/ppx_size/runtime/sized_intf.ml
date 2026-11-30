module type Sized = sig
  (** A witness that represents the size of a type. *)
  type (+'a : any) t : immediate

  external create
    : ('a : any mod separable).
    'a array -> 'a t
    = "%array_element_size_in_bytes"
  [@@layout_poly]

  val array_element_size_in_bytes : ('a : any). 'a t -> int

  (** "Word" meaning 64 bits on a 64-bit platform. Raises if [array_element_size_in_bytes]
      is not divisible by the word size in bytes. *)
  val array_element_size_in_words_exn : ('a : any). 'a t -> int
end
