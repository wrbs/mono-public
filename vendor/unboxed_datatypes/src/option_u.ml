open Base

[%%template
[@@@kind k_triple = (bits64 & bits64 & value_or_null)]

(* unary *)
include struct
  let[@kind k = value] none () = 0
  let[@kind k = bits8] none () = #0s
  let[@kind k = bits16] none () = #0S
  let[@kind k = bits32] none () = #0l
  let[@kind k = bits64] none () = #0L
  let[@kind k = word] none () = #0n
  let[@kind k = float32] none () = #0.0s
  let[@kind k = float64] none () = #0.0
  let[@kind k = void] none () = #()
end

(* binary *)
include struct
  [@@@kind_set
    (k1s, k2s)
    = ( (base_or_null, base_or_null)
      , (base_or_null, value_or_null & value_or_null)
      , (value_or_null & base_or_null, base_or_null)
      , (value_or_null & base_or_null, value_or_null & value_or_null)
      , (value_or_null & bits64, (value_or_null & bits64) & word)
      , (bits64, bits64 & word)
      , (value_or_null & bits64, value_or_null & bits64) )]

  [@@@kind k1 = k1s, k2 = k2s]

  let[@kind k = (k1 & k2)] none () =
    let left = (none [@kind k1]) () in
    let right = (none [@kind k2]) () in
    #(left, right)
  ;;
end

(* ternary *)
include struct
  let[@kind k = k_triple] none () =
    #((none [@kind bits64]) (), (none [@kind bits64]) (), (none [@kind value_or_null]) ())
  ;;

  let[@kind k = (value_or_null & value_or_null & value_or_null)] none () =
    #( (none [@kind value_or_null]) ()
     , (none [@kind value_or_null]) ()
     , (none [@kind value_or_null]) () )
  ;;
end

include struct
  [@@@kind kl = (k_triple, value_or_null, float64, bits64)]

  let[@kind k = (kl & k_triple)] none () =
    let left = (none [@kind kl]) () in
    let right = (none [@kind k_triple]) () in
    #(left, right)
  ;;
end

include struct
  [@@@kind.default
    k
    = ( base_or_null
      , bits8
      , bits16
      , void
      , base_or_null & base_or_null
      , value_or_null & value_or_null & value_or_null
      , (value_or_null & base_or_null) & base_or_null
      , (_ : (_ : (value_or_null & bits64) & (value_or_null & bits64)))
      , (_ : (_ : base_or_null & (value_or_null & value_or_null)))
      , (_ : (_ : (value_or_null & base_or_null) & (value_or_null & value_or_null)))
      , (value_or_null, float64, bits64, k_triple) & k_triple
      , (_ : (_ : (value_or_null & bits64) & ((value_or_null & bits64) & word)))
      , (_ : (_ : bits64 & (bits64 & word))) )]

  type ('a : k, 'b : k) tag =
    | None : ('a : k) ('b : k). (('a, 'b) tag[@kind k])
    | Some : ('a : k). (('a, 'a) tag[@kind k])

  (** Why mode crossing is safe:

      The [with 'a] bound can't be verified because the of the existential ['b]. However,
      it is safe to make [t] cross "without" ['b] on many axes, as the only operations
      that can be performed on ['b] (e.g. garbage collection) only know its
      representation, so we only need to respect axes that relate to those operations:
      - [global], because if we let locally allocated data escape, then it will fail to
        scan once the stack frame is de-allocated.
      - [external_], because the GC infers whether it must scan data from this axis.
      - [aliased], out of the conservatism that in the future we will rely on unique
        references holding "truly" unique values. (Rather than just representing unique
        access to mutating the value.)

      Consider the three ways we can construct ['a t]:
      - [T #(Some, a)]. We are storing an ['a] so it crosses everything it crosses
      - [T #(None, none)]. This crosses anything [none] crosses, which is everything.
      - [T #(None, b)]. In this situation the program can only access ['b] via
        representation-level operations as described above.

      (It is still the case that [Poly] functions can inspect the existential value, but
      we consider those unsafe anyway.) *)
  type ('a : k)
       t :
       (immediate & k) mod forkable immutable many stateless unyielding with 'a =
    | T : ('a : k) ('b : k). #((('a, 'b) tag[@kind k]) * 'b) -> ('a t[@kind k])
  [@@unboxed] [@@unsafe_allow_any_mode_crossing]

  let%template some (x @ l v) = T #(Some, x) [@exclave_if_local l]
  [@@kind k] [@@mode l = (global, local), v = (read_write, write, read, immutable)]
  ;;

  let%template some_if condition (x @ l v) =
    let tag = Bool.select condition Some None in
    T #(tag, x) [@exclave_if_local l]
  [@@kind k] [@@mode l = (global, local), v = (read_write, write, read, immutable)]
  ;;

  let%template none () = T #(None, (none [@kind k]) ()) [@@kind k]

  let is_some (type a : k) t =
    match (t : (a t[@kind k])) with
    | T #(Some, _) -> true
    | T #(None, _) -> false
  ;;

  let is_none (type a : k) t =
    match (t : (a t[@kind k])) with
    | T #(Some, _) -> false
    | T #(None, _) -> true
  ;;

  let globalize_mod_global (type a : k mod global) t =
    match (t : (a t[@kind k])) with
    | T #(None, _) -> (none [@kind k]) ()
    | T #(Some, (v : a)) -> (some [@kind k]) v
  ;;

  let globalize (type a : k) (globalize_v : a @ local -> a) t =
    match (t : (a t[@kind k])) with
    | T #(None, _) -> (none [@kind k]) ()
    | T #(Some, v) -> (some [@kind k]) (globalize_v v)
  ;;

  let unique_mod_aliased (type a : k mod aliased) t =
    match (t : (a t[@kind k])) with
    | T #(None, _) -> (none [@kind k]) ()
    | T #(Some, (v : a)) -> (some [@kind k]) v
  ;;

  (* Based on [lib/base/src/option.ml] *)
  let%template[@kind k = k] [@alloc a @ m = (heap @ global, stack @ local)] sexp_of_t
    (type a : k)
    (sexp_of_a : a @ m -> Sexp.t @ m)
    t
    : Sexplib0.Sexp.t
    =
    let write_old_option_format = Dynamic.get Sexplib.Conv.write_old_option_format in
    match[@exclave_if_stack a] (t : (a t[@kind k])) with
    | T #(Some, x) when write_old_option_format -> List [ sexp_of_a x ]
    | T #(Some, x) -> List [ Atom "some"; sexp_of_a x ]
    | T #(None, _) when write_old_option_format -> List []
    | T #(None, _) -> Atom "none"
  ;;

  (* Based on [lib/base/src/option.ml] *)
  let t_of_sexp (type a : k) a_of_sexp (sexp : Sexplib0.Sexp.t) : (a t[@kind k]) =
    if Dynamic.get Sexplib.Conv.read_old_option_format
    then (
      match sexp with
      | List [] | Atom ("none" | "None") -> (none [@kind k]) ()
      | List [ el ] | List [ Atom ("some" | "Some"); el ] ->
        (some [@kind k]) (a_of_sexp el)
      | List _ ->
        (match
           Sexplib.Conv.of_sexp_error
             "option_u_of_sexp: list must represent optional value"
             sexp
         with
         | (_ : Nothing.t) -> .)
      | Atom _ ->
        (match
           Sexplib.Conv.of_sexp_error "option_u_of_sexp: only none can be atom" sexp
         with
         | (_ : Nothing.t) -> .))
    else (
      match sexp with
      | Atom ("none" | "None") -> (none [@kind k]) ()
      | List [ Atom ("some" | "Some"); el ] -> (some [@kind k]) (a_of_sexp el)
      | Atom _ ->
        (match
           Sexplib.Conv.of_sexp_error "option_u_of_sexp: only none can be atom" sexp
         with
         | (_ : Nothing.t) -> .)
      | List _ ->
        (match
           Sexplib.Conv.of_sexp_error "option_u_of_sexp: list must be (some el)" sexp
         with
         | (_ : Nothing.t) -> .))
  ;;
end

include struct
  [@@@kind.default k = base_or_null]
  [@@@mode.default c = (uncontended, shared, contended)]

  let box (type a : k) (t : (a t[@kind k])) : (a Option.t[@kind k]) =
    match t with
    | T #(None, _) -> None
    | T #(Some, x) -> Some x
  ;;

  let unbox (type a : k) (t : (a Option.t[@kind k])) : (a t[@kind k]) =
    match t with
    | None -> (none [@kind k]) ()
    | Some x -> T #(Some, x)
  ;;
end]
