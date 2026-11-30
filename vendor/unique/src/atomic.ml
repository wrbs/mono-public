type (!'a : value_or_null) t : sync_data with 'a @@ contended many portable

external make
  : ('a : value_or_null).
  'a @ contended once portable unique -> ('a t[@local_opt]) @ unique
  @@ portable
  = "%makemutable"

external get
  : ('a : value_or_null).
  'a t @ local unique -> 'a @ contended once portable unique
  @@ portable
  = "%atomic_load"

external set
  : ('a : value_or_null).
  'a t @ local -> 'a @ contended once portable unique -> unit
  @@ portable
  = "%atomic_set"

external exchange
  : ('a : value_or_null).
  'a t @ local
  -> 'a @ contended once portable unique
  -> 'a @ contended once portable unique
  @@ portable
  = "%atomic_exchange"

module Compare_failed_or_set_here = struct
  type ('a : value_or_null, 'payload : value_or_null) tag =
    | Compare_failed : ('a : value_or_null). ('a, 'a) tag
    | Set_here : ('a : value_or_null). ('a, unit) tag

  type ('a : value_or_null) t =
    | T :
        ('a : value_or_null) ('payload : value_or_null).
        #(('a, 'payload) tag * 'payload)
        -> 'a t
end

let compare_and_set
  : ('a : value_or_null).
  'a t @ local
  -> if_phys_equal_to:'a @ contended
  -> replace_with:'a @ contended once portable unique
  -> 'a Compare_failed_or_set_here.t @ contended once portable unique
  =
  let open struct
    external magic_many
      : ('a : value_or_null).
      'a @ contended once portable -> 'a @ contended portable
      @@ portable
      = "%identity"

    external magic_unique
      : ('a : value_or_null).
      'a @ contended portable -> 'a @ contended portable unique
      @@ portable
      = "%identity"

    external compare_and_set
      : ('a : value_or_null).
      'a t @ local
      -> if_phys_equal_to:'a @ contended
      -> replace_with:'a @ contended once portable unique
      -> Basement.Compare_failed_or_set_here.t
      @@ portable
      = "%atomic_cas"
  end in
  fun t ~if_phys_equal_to ~replace_with ->
    (* SAFETY: We duplicate [replace_with] here so that we can return it if the
       compare-and-set fails. In that case, by the time we return, it is again the case
       that only one live reference exists - either the compare succeeds, and we drop
       [replace_with_2] on the floor, or the compare fails, and [replace_with_1] is
       dropped *)
    let replace_with = magic_many replace_with in
    let #(replace_with_1, replace_with_2) =
      #(magic_unique replace_with, magic_unique replace_with)
    in
    match compare_and_set t ~if_phys_equal_to ~replace_with:replace_with_1 with
    | Compare_failed ->
      (* Since we failed to put [replace_with_1] into the atomic, [replace_with_2] is now
         again the only reference to the original [replace_with] *)
      T #(Compare_failed, replace_with_2)
    | Set_here -> T #(Set_here, ())
;;
