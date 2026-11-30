open Basement.Or_null_shim.Export

module Access : sig
  type 'k t : void mod aliased external_ global many portable
  type packed = P : 'k t -> packed [@@unboxed]
  type 'k boxed : value mod aliased external_ global many portable

  val box : 'k t -> 'k boxed
  val unbox : 'k boxed -> 'k t

  (* Can break soundness. *)
  val unsafe_mk : unit -> 'k t @@ portable
  val equality_witness : 'k t -> 'j t -> ('k, 'j) Type.eq @@ portable
end = struct
  type inner : void mod everything

  external mk_inner : unit -> inner @@ portable = "%unbox_unit"

  type dummy
  type 'k t = T : inner -> dummy t [@@unboxed]
  type packed = P : 'k t -> packed [@@unboxed]
  type 'k boxed = Box : dummy boxed

  external unsafe_rebrand : 'k t -> 'j t @@ portable = "%identity"
  external unsafe_rebrand_boxed : 'k boxed -> 'j boxed @@ portable = "%identity"

  let[@inline] unsafe_mk (type k) () : k t = unsafe_rebrand (T (mk_inner ()))
  let box _ = unsafe_rebrand_boxed Box
  let unbox _ = unsafe_mk ()

  let[@inline] equality_witness (type k j) (T _ : k t) (T _ : j t) : (k, j) Type.eq =
    Type.Equal
  ;;
end

let[@inline] current () = Access.P (Access.unsafe_mk ())

type initial

let initial = Access.(unsafe_mk ())

module TLS = Basement.Stdlib_shim.Domain.Safe.TLS

let initial_key =
  let key = TLS.new_key (fun _ -> false) in
  TLS.set key true;
  key
;;

let is_initial_thread () = TLS.get initial_key
let is_initial_domain = Stdlib.Domain.is_main_domain

module Password : sig
  type 'k t : void mod aliased contended external_ portable unyielding
  type 'k boxed : value mod aliased contended external_ portable unyielding

  (* Can break the soundness of the API. *)
  val unsafe_mk : unit -> 'k t @ local @@ portable
  val box : 'k t @ local -> 'k boxed @ local
  val unbox : 'k boxed @ local -> 'k t @ local

  module Shared : sig
    type 'k t : void mod aliased contended external_ portable unyielding
    type 'k boxed : value mod aliased contended external_ portable unyielding

    val box : 'k t @ local -> 'k boxed @ local @@ portable
    val unbox : 'k boxed @ local -> 'k t @ local @@ portable

    val%template borrow
      : ('a : value_or_null) 'k.
      'k t @ local
      -> ('k t @ forkable local -> 'a @ o u) @ forkable local once
      -> 'a @ o u
      @@ portable
    [@@mode o = (many, once), u = (aliased, unique)]

    (* Can break the soundness of the API. *)
    val unsafe_mk : unit -> 'k t @ forkable local @@ portable
  end

  val shared : 'k t @ local -> 'k Shared.t @ local @@ portable

  val%template with_current
    : ('a : value_or_null) 'k.
    'k Access.t
    -> ('k t @ local -> 'a @ forkable l once unique) @ local once
    -> 'a @ forkable l once unique
    @@ portable
  [@@mode l = (local, global)]
end = struct
  type 'k t : void mod aliased contended external_ portable unyielding
  type 'k boxed = unit

  external unsafe_mk : unit -> 'k t @@ portable = "%unbox_unit"

  let box _ = ()
  let unbox () = unsafe_mk ()

  module Shared = struct
    type 'k t : void mod aliased contended external_ portable unyielding
    type 'k boxed = unit

    external unsafe_mk : unit -> 'k t @@ portable = "%unbox_unit"

    let box _ = ()
    let unbox () = unsafe_mk ()

    let%template[@inline] borrow _ f = f (unsafe_mk ())
    [@@mode o = (many, once), u = (aliased, unique)]
    ;;
  end

  external shared : 'k t @ local -> 'k Shared.t @ local @@ portable = "%identity"

  let%template[@inline] with_current _ f =
    f (unsafe_mk ()) [@exclave_if_local l ~reasons:[ May_return_local ]] [@nontail]
  [@@mode l = (local, global)]
  ;;
end

module%template Data = struct
  [@@@kind_set.define k_supported = (value, void)]

  type (!+'a : ka, 'k) t : ka mod everything with 'a @@ contended portable
  [@@kind ka = k_supported]

  [%%template
  [@@@mode.default o = (many, once), u = (aliased, unique)]

  external unsafe_mk
    :  ('a[@local_opt]) @ o u
    -> (('a, 'k) t[@local_opt]) @ o u
    @@ portable
    = "%identity"

  external unsafe_get
    :  (('a, 'k) t[@local_opt]) @ o u
    -> ('a[@local_opt]) @ o u
    @@ portable
    = "%identity"

  let[@inline] wrap ~access:_ t = (unsafe_mk [@mode o u]) t
  let[@inline] unwrap ~access:_ t = (unsafe_get [@mode o u]) t
  let[@inline] create f = (unsafe_mk [@mode o u]) (f ())]

  let[@inline] unwrap_shared ~access:_ t = unsafe_get t

  external aliased
    :  ('a, 'k) t
    -> ('a Basement.Stdlib_shim.Modes.Aliased.t, 'k) t
    @@ portable
    = "%identity"

  let[@inline] map ~password:_ ~f t = unsafe_mk (f (unsafe_get t))

  [%%template
  [@@@mode.default o = (many, once), u = (aliased, unique)]

  let[@inline] fst t =
    let t1, _ = (unsafe_get [@mode o u]) t in
    (unsafe_mk [@mode o u]) t1
  ;;

  let[@inline] snd t =
    let _, t2 = (unsafe_get [@mode o u]) t in
    (unsafe_mk [@mode o u]) t2
  ;;]

  [@@@warning "-incompatible-with-upstream"]

  external idx
    : 'a ('b : k) 'k.
    ('a, 'k) t @ o u -> (('a, 'b) idx_imm[@unboxed]) -> (('b, 'k) t[@kind k]) @ o u
    @@ portable
    = "%get_idx"
  [@@kind k = k_supported] [@@mode o = (many, once), u = (aliased, unique)]

  [%%template
  [@@@mode.default o = (many, once), u = (aliased, unique)]

  let[@inline] both t1 t2 =
    (unsafe_mk [@mode o u]) ((unsafe_get [@mode o u]) t1, (unsafe_get [@mode o u]) t2)
  ;;

  let[@inline] extract ~password:_ ~f t = f ((unsafe_get [@mode o u]) t)
  let inject = (unsafe_mk [@mode o u])
  let project = (unsafe_get [@mode o u])
  let[@inline] project_shared ~key:_ t = (unsafe_get [@mode o u]) t]

  let[@inline] bind ~password:_ ~f t = f (unsafe_get t)
  let[@inline] iter ~password:_ ~f t = f (unsafe_get t)

  let%template unify_access
    : type k1 k2. ((k1 Access.t, k2) t[@kind void]) -> (k1, k2) Type.eq
    =
    fun _ : _ Type.eq -> Obj.magic Type.Equal
  ;;

  module Shared = struct
    type ('a, 'k) data = ('a, 'k) t
    type ('a, 'k) t = ('a, 'k) data

    [%%template
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    let[@inline] wrap ~access:_ v = (unsafe_mk [@mode o u]) v
    let[@inline] unwrap ~access:_ t = (unsafe_get [@mode o u]) t]

    let[@inline] expose ~key:_ t = unsafe_get t

    let%template[@inline] create f = (unsafe_mk [@mode o u]) (f ())
    [@@mode o = (many, once), u = (aliased, unique)]
    ;;

    let[@inline] map ~password:_ ~f t = unsafe_mk (f (unsafe_get t))

    [%%template
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    let[@inline] both t1 t2 =
      (unsafe_mk [@mode o u]) ((unsafe_get [@mode o u]) t1, (unsafe_get [@mode o u]) t2)
    ;;

    let[@inline] fst t =
      let x, _ = (unsafe_get [@mode o u]) t in
      (unsafe_mk [@mode o u]) x
    ;;

    let[@inline] snd t =
      let _, y = (unsafe_get [@mode o u]) t in
      (unsafe_mk [@mode o u]) y
    ;;]

    [@@@warning "-incompatible-with-upstream"]

    [%%template
      external idx
        :  ('a, 'k) t @ o u
        -> (('a, 'b) idx_imm[@unboxed])
        -> ('b, 'k) t @ o u
        @@ portable
        = "%get_idx"
      [@@mode o = (many, once), u = (aliased, unique)]]

    [%%template
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    let[@inline] extract ~password:_ ~f t = f ((unsafe_get [@mode o u]) t)
    let[@inline] inject v = (unsafe_mk [@mode o u]) v
    let[@inline] project t = (unsafe_get [@mode o u]) t]

    let[@inline] bind ~password:_ ~f t = f (unsafe_get t)
    let[@inline] iter ~password:_ ~f t = f (unsafe_get t)
    let[@inline] map_into ~password:_ ~f t = unsafe_mk (f (unsafe_get t))

    module Local = struct
      [%%template
      [@@@mode.default o = (many, once), u = (aliased, unique)]

      let[@inline] wrap ~access:_ v = exclave_ (unsafe_mk [@mode o u]) v
      let[@inline] unwrap ~access:_ t = exclave_ (unsafe_get [@mode o u]) t
      let[@inline] create f = exclave_ (unsafe_mk [@mode o u]) (f ())]

      let[@inline] map ~password:_ ~f t = exclave_ unsafe_mk (f (unsafe_get t))

      [%%template
      [@@@mode.default o = (many, once), u = (aliased, unique)]

      let[@inline] both t1 t2 = exclave_
        (unsafe_mk [@mode o u]) ((unsafe_get [@mode o u]) t1, (unsafe_get [@mode o u]) t2)
      ;;

      let[@inline] fst t = exclave_
        let x, _ = (unsafe_get [@mode o u]) t in
        (unsafe_mk [@mode o u]) x
      ;;

      let[@inline] snd t = exclave_
        let _, y = (unsafe_get [@mode o u]) t in
        (unsafe_mk [@mode o u]) y
      ;;]

      [@@@warning "-incompatible-with-upstream"]

      [%%template
        external idx
          :  (('a, 'k) t[@local_opt]) @ o u
          -> (('a, 'b) idx_imm[@unboxed])
          -> (('b, 'k) t[@local_opt]) @ o u
          @@ portable
          = "%get_idx"
        [@@mode o = (many, once), u = (aliased, unique)]]

      [%%template
      [@@@mode.default o = (many, once), u = (aliased, unique)]

      let[@inline] extract ~password:_ ~f t = exclave_ f ((unsafe_get [@mode o u]) t)
      let[@inline] inject v = exclave_ (unsafe_mk [@mode o u]) v
      let[@inline] project t = exclave_ (unsafe_get [@mode o u]) t]

      let[@inline] bind ~password:_ ~f t = exclave_ f (unsafe_get t)

      [%%template
      [@@@mode.default o = (many, once), u = (aliased, unique)]

      let[@inline] iter ~password:_ ~f t = f ((unsafe_get [@mode o u]) t) [@nontail]

      let[@inline] map_into ~password:_ ~f t = exclave_
        unsafe_mk (f ((unsafe_get [@mode o u]) t))
      ;;]
    end
  end

  let[@inline] map_shared ~password:_ ~f t = unsafe_mk (f (unsafe_get t))
  let[@inline] extract_shared ~password:_ ~f t = f (unsafe_get t)

  module Local = struct
    [%%template
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    let[@inline] wrap ~access:_ t = exclave_ (unsafe_mk [@mode o u]) t
    let[@inline] unwrap ~access:_ t = exclave_ (unsafe_get [@mode o u]) t]

    let%template[@inline] create f = exclave_ (unsafe_mk [@mode u]) (f ())
    [@@mode u = (aliased, unique)]
    ;;

    let[@inline] unwrap_shared ~access:_ t = exclave_ unsafe_get t
    let[@inline] map ~password:_ ~f t = exclave_ unsafe_mk (f (unsafe_get t))

    [%%template
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    let[@inline] fst t = exclave_
      let t1, _ = (unsafe_get [@mode o u]) t in
      (unsafe_mk [@mode o u]) t1
    ;;

    let[@inline] snd t = exclave_
      let _, t2 = (unsafe_get [@mode o u]) t in
      (unsafe_mk [@mode o u]) t2
    ;;]

    [@@@warning "-incompatible-with-upstream"]

    [%%template
      external idx
        :  ('a, 'k) t @ local o u
        -> (('a, 'b) idx_imm[@unboxed])
        -> ('b, 'k) t @ local o u
        @@ portable
        = "%get_idx"
      [@@mode o = (many, once), u = (aliased, unique)]]

    [%%template
    [@@@mode.default o = (many, once), u = (aliased, unique)]

    let[@inline] both t1 t2 = exclave_
      (unsafe_mk [@mode o u]) ((unsafe_get [@mode o u]) t1, (unsafe_get [@mode o u]) t2)
    ;;

    let[@inline] extract ~password:_ ~f t = exclave_ f ((unsafe_get [@mode o u]) t)
    let[@inline] inject v = exclave_ (unsafe_mk [@mode o u]) v
    let[@inline] project t = exclave_ (unsafe_get [@mode o u]) t
    let[@inline] project_shared ~key:_ t = exclave_ (unsafe_get [@mode o u]) t]

    let[@inline] bind ~password:_ ~f t = exclave_ f (unsafe_get t)
    let[@inline] iter ~password:_ ~f t = f (unsafe_get t) [@nontail]
    let[@inline] map_shared ~password:_ ~f t = exclave_ unsafe_mk (f (unsafe_get t))
    let[@inline] extract_shared ~password:_ ~f t = exclave_ f (unsafe_get t)
  end

  module Or_null = struct
    type (!+'a : value_or_null
         , 'k)
         t :
         value_or_null mod everything with 'a @@ contended portable

    external%template unsafe_mk
      : ('a : value_or_null) 'k.
      ('a[@local_opt]) @ u -> (('a, 'k) t[@local_opt]) @ u
      @@ portable
      = "%identity"
    [@@mode u = (aliased, unique)]

    external unsafe_get
      : ('a : value_or_null) 'k.
      (('a, 'k) t[@local_opt]) -> ('a[@local_opt])
      @@ portable
      = "%identity"

    let[@inline] wrap ~access:_ t = unsafe_mk t
    let[@inline] unwrap ~access:_ t = unsafe_get t

    let%template[@inline] create f = (unsafe_mk [@mode u]) (f ())
    [@@mode u = (aliased, unique)]
    ;;

    let project = unsafe_get
  end

  external%template unwrap_or_null
    :  ('a or_null, 'k) Or_null.t @ u
    -> ('a, 'k) t or_null @ u
    @@ portable
    = "%identity"
  [@@mode u = (aliased, unique)]
end

module Key : sig
  type 'k t : void mod contended external_ forkable many portable unyielding
  type packed = P : 'k t -> packed [@@unboxed]
  type 'k boxed : value mod contended external_ forkable many portable

  val unsafe_mk : unit -> 'k t @ unique @@ portable

  [%%template:
  [@@@mode.default.explicit l = (global, local), u = (aliased, unique)]

  val box : 'k t @ l u -> 'k boxed @ l u
  val unbox : 'k boxed @ l u -> 'k t @ l u]

  val with_password
    : ('a : value_or_null) 'k.
    'k t @ local unique
    -> f:('k Password.t @ local -> 'a @ unique) @ local once
    -> #('a * 'k t) @ unique
    @@ portable

  val with_password_local
    : ('a : value_or_null) 'k.
    'k t @ local unique
    -> f:('k Password.t @ local -> 'a @ local) @ local once
    -> 'a @ local
    @@ portable

  [%%template:
  [@@@mode.default o = (many, once), u = (aliased, unique)]

  val with_password_shared
    : ('a : value_or_null) 'k.
    'k t @ local
    -> f:('k Password.Shared.t @ forkable local -> 'a @ o u) @ local once
    -> 'a @ o u
    @@ portable

  val with_password_shared_local
    : ('a : value_or_null) 'k.
    'k t
    -> f:('k Password.Shared.t @ forkable local -> 'a @ local o u) @ local once
    -> 'a @ local o u
    @@ portable]

  [%%template:
  [@@@mode.default l = (local, global)]

  val access
    : ('a : value_or_null) 'k.
    'k t @ local unique
    -> f:('k Access.t -> 'a @ contended l once portable unique) @ local once portable
    -> #('a * 'k t) @ contended l once portable unique
    @@ portable

  val access_shared
    : ('a : value_or_null) 'k.
    'k t @ local
    -> f:('k Access.t @ shared -> 'a @ contended l once portable unique)
       @ local once portable
    -> 'a @ contended l once portable unique
    @@ portable]

  val globalize_unique : 'k t @ local unique -> 'k t @ unique @@ portable
  val destroy : 'k t @ local unique -> 'k Access.t @@ portable
end = struct
  type 'k t : void mod contended external_ forkable many portable unyielding
  type packed = P : 'k t -> packed [@@unboxed]
  type 'k boxed = unit

  external unsafe_mk : unit -> 'k t @ unique @@ portable = "%unbox_unit"

  let[@inline] globalize_unique : ('k t @ local unique -> 'k t @ unique) @ portable =
    fun _ -> unsafe_mk ()
  ;;

  [%%template
  [@@@mode.default.explicit l = (global, local), u = (aliased, unique)]

  let box _ = ()
  let unbox () = unsafe_mk ()]

  [%%template
  [@@@mode.default o = (many, once), u = (aliased, unique)]

  let[@inline] with_password_shared (type k) _ ~f =
    f (Password.Shared.unsafe_mk () : k Password.Shared.t) [@nontail]
  ;;

  let[@inline] with_password_shared_local (type k) _ ~f = exclave_
    f (Password.Shared.unsafe_mk () : k Password.Shared.t)
  ;;]

  let[@inline] with_password (type k) k ~f =
    let password : k Password.t = Password.unsafe_mk () in
    #(f password, globalize_unique k)
  ;;

  let[@inline] with_password_local (type k) _ ~f = exclave_
    let password : k Password.t = Password.unsafe_mk () in
    f password
  ;;

  [%%template
  [@@@mode.default l = (local, global)]

  let[@inline] access k ~f =
    #(f (Access.unsafe_mk ()), globalize_unique k)
    [@exclave_if_local l ~reasons:[ May_return_local ]]
  ;;

  let[@inline] access_shared _ ~f =
    (let c : 'k Access.t = Access.unsafe_mk () in
     f c)
    [@exclave_if_local l ~reasons:[ May_return_local ]]
  ;;]

  let[@inline] destroy _ = Access.unsafe_mk ()
end

let[@inline] create () = Key.P (Key.unsafe_mk ())

[%%template
[@@@mode.default l = (global, local), o = (once, many), u = (unique, aliased)]

let[@inline] access ~password:_ ~f =
  (let c : _ Access.t = Access.unsafe_mk () in
   f c)
  [@exclave_if_local l ~reasons:[ May_return_local ]]
;;

let[@inline] access_shared ~password:_ ~f =
  (let c : _ Access.t = Access.unsafe_mk () in
   f c)
  [@exclave_if_local l ~reasons:[ May_return_local ]]
;;]
