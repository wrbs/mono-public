[%%template
[@@@mode p = nonportable, c = uncontended]

open struct
  module Input = Input.Internal[@mode p]
  module Exported_state = Exported_state.Internal[@mode c]
end

module State = struct
  type 'a t =
    | Partial of 'a partial
    | Lazy    of 'a t Lazy.t
    | Done    of int * 'a @@ c
    | Fail    of int * string list * string

  and 'a partial =
    { committed : int
    ; continue  : Bigstringaf.t -> off:int -> len:int -> More.t -> 'a t}

end
type 'a with_state = Input.t ->  int -> More.t -> 'a

type 'a failure = (string list -> string -> 'a State.t) with_state
type ('a, 'r) success = ('a @ p c -> 'r State.t) with_state

type 'a t : value mod p contended =
  { run : 'r. ('r failure -> ('a, 'r) success -> 'r State.t) with_state @@ p}
  [@@unboxed]

let fail_k    input pos _ marks msg =
  State.Fail(pos - Input.client_committed_bytes input, marks, msg)
let succeed_k input pos _       v   =
  State.Done(pos - Input.client_committed_bytes input, v)

let rec to_exported_state = function
  | State.Partial {committed;continue} ->
     Exported_state.Partial
       { committed
       ; continue =
           fun bs ~off ~len more ->
           to_exported_state (continue bs ~off ~len more)}
  | State.Done (i,x) -> Exported_state.Done (i,x)
  | State.Fail (i, sl, s) -> Exported_state.Fail (i, sl, s)
  | State.Lazy x -> to_exported_state (Lazy.force x)

let parse p =
  let empty =
    Base.Portability_hacks.magic_uncontended__promise_deeply_immutable
      Bigstringaf.empty
  in
  let input = Input.create empty ~committed_bytes:0 ~off:0 ~len:0 in
  to_exported_state (p.run input 0 Incomplete fail_k succeed_k)

let parse_bigstring p input =
  let input = Input.create input ~committed_bytes:0 ~off:0 ~len:(Bigstringaf.length input) in
  Exported_state.state_to_result (to_exported_state (p.run input 0 Complete fail_k succeed_k))

module Monad = struct
  let return (type v) (f : (unit -> v) @ portable) : v t @ portable =
    { run = fun input pos more _fail succ ->
      succ input pos more (f ())
    }
  [@@mode _ = cocontended]

  let return (type v : value mod c) (v : v) : v t @ p =
    { run = fun input pos more _fail succ ->
      succ input pos more v
    }
  [@@mode (p, c) = ((nonportable, uncontended), (portable, contended))]

  let fail msg : _ t @ portable =
    { run = fun input pos more fail _succ ->
      fail input pos more [] msg
    }

  module Operators = struct
    let (>>=) p f : _ t @ p =
      { run = fun input pos more fail succ ->
        let succ' input' pos' more' v = (f v).run input' pos' more' fail succ in
        p.run input pos more fail succ'
      }

    let (>>|) p f : _ t @ p =
      { run = fun input pos more fail succ ->
        let succ' input' pos' more' v = succ input' pos' more' (f v) in
        p.run input pos more fail succ'
      }

    let (<$>) f m : _ t @ p =
      m >>| f

    let (<*>) f m : _ t @ p =
      (* f >>= fun f -> m >>| f *)
      { run = fun input pos more fail succ ->
        let succ0 input0 pos0 more0 f =
          let succ1 input1 pos1 more1 m = succ input1 pos1 more1 (f m) in
          m.run input0 pos0 more0 fail succ1
        in
        f.run input pos more fail succ0 }

    let lift f m : _ t @ p =
      f <$> m

    let lift2 f (m1 : _ t) (m2 : _ t) : _ t @ p =
      { run = fun input pos more fail succ ->
        let succ1 input1 pos1 more1 m1 =
          let succ2 input2 pos2 more2 m2 = succ input2 pos2 more2 (f m1 m2) in
          m2.run input1 pos1 more1 fail succ2
        in
        m1.run input pos more fail succ1 }

    let lift3 f m1 m2 m3 : _ t @ p =
      { run = fun input pos more fail succ ->
        let succ1 input1 pos1 more1 m1 =
          let succ2 input2 pos2 more2 m2 =
            let succ3 input3 pos3 more3 m3 =
              succ input3 pos3 more3 (f m1 m2 m3) in
            m3.run input2 pos2 more2 fail succ3 in
          m2.run input1 pos1 more1 fail succ2
        in
        m1.run input pos more fail succ1 }

    let lift4 f m1 m2 m3 m4 : _ t @ p =
      { run = fun input pos more fail succ ->
        let succ1 input1 pos1 more1 m1 =
          let succ2 input2 pos2 more2 m2 =
            let succ3 input3 pos3 more3 m3 =
              let succ4 input4 pos4 more4 m4 =
                succ input4 pos4 more4 (f m1 m2 m3 m4) in
              m4.run input3 pos3 more3 fail succ4 in
            m3.run input2 pos2 more2 fail succ3 in
          m2.run input1 pos1 more1 fail succ2
        in
        m1.run input pos more fail succ1 }

    let ( *>) a b : _ t @ p =
      (* a >>= fun _ -> b *)
      { run = fun input pos more fail succ ->
        let succ' input' pos' more' _ = b.run input' pos' more' fail succ in
        a.run input pos more fail succ'
      }

    let (<* ) a b : _ t @ p =
      (* a >>= fun x -> b >>| fun _ -> x *)
      { run = fun input pos more fail succ ->
        let succ0 input0 pos0 more0 x =
          let succ1 input1 pos1 more1 _ = succ input1 pos1 more1 x in
          b.run input0 pos0 more0 fail succ1
        in
        a.run input pos more fail succ0 }

    let return = (return [@mode p])
  end
  [@@modality (p, c) = ((portable, contended), (nonportable, uncontended))]

  include Operators

  include%template struct
    [@@@mode.default p = portable]

    open Operators [@mode p]

    let lift = lift
    let lift2 = lift2
    let lift3 = lift3
    let lift4 = lift4
  end
end

module Choice = struct
  let (<?>) p mark : _ t @ p =
    { run = fun input pos more fail succ ->
      let fail' input' pos' more' marks msg =
        fail input' pos' more' (mark::marks) msg in
      p.run input pos more fail' succ
    }

  let (<|>) (p : _ t) (q : _ t) : _ t @ p =
    { run = fun input pos more fail succ ->
      let fail' input' pos' more' marks msg =
        (* The only two constructors that introduce new failure continuations are
         * [<?>] and [<|>]. If the initial input position is less than the length
         * of the committed input, then calling the failure continuation will
         * have the effect of unwinding all choices and collecting marks along
         * the way. *)
        if pos < Input.parser_committed_bytes input' then
          fail input' pos' more marks msg
        else
          q.run input' pos more' fail succ in
      p.run input pos more fail' succ
    }
end
[@@modality p = (portable, nonportable)]

module Monad_use_for_debugging = struct
  let return = Monad.return
  let fail   = Monad.fail
  let (>>=)  = Monad.(>>=)

  let (>>|) m f = m >>= fun x -> return (f x)

  let (<$>) f m = m >>| f
  let (<*>) f m = f >>= fun f -> m >>| f

  let lift  = (>>|)
  let lift2 f m1 m2       = f <$> m1 <*> m2
  let lift3 f m1 m2 m3    = f <$> m1 <*> m2 <*> m3
  let lift4 f m1 m2 m3 m4 = f <$> m1 <*> m2 <*> m3 <*> m4

  let ( *>) a b = a >>= fun _ -> b
  let (<* ) a b = a >>= fun x -> b >>| fun _ -> x
end
]
