open Stdune

type ('k, 'v) t = (module Store_intf.Instance with type key = 'k and type value = 'v)

let make (type k v) (module S : Store_intf.S with type key = k) : (k, v) t =
  (module struct
    type key = k
    type value = v
    type t = v S.t

    let store = S.create ()
    let set = S.set
    let find = S.find
    let clear = S.clear
    let iter = S.iter
  end)
;;

let clear (type k v) ((module S) : (k, v) t) = S.clear S.store
let set (type k v) ((module S) : (k, v) t) (k : k) (v : v) = S.set S.store k v
let find (type k v) ((module S) : (k, v) t) (k : k) : v option = S.find S.store k
let iter (type k v) ((module S) : (k, v) t) ~(f : v -> unit) : unit = S.iter S.store ~f

let of_table (type k v) (table : (k, v) Table.t) : (k, v) t =
  (module struct
    type key = k
    type value = v

    let store = table

    type t = (key, v) Table.t

    let clear = Table.clear
    let find = Table.find
    let set = Table.set
    let iter = Table.iter
  end)
;;

let anchored
      (type k v)
      (module K : Table.Key with type t = k)
      ~(anchor : k -> Obj.t)
  : (k, v) t
  =
  (module struct
    type key = k
    type value = v

    type entry =
      { anchor : Obj.t Weak.t
      ; data : (Obj.t, k * v) Ephemeron.K1.t
      }

    type t =
      { buckets : (int, entry list) Stdlib.Hashtbl.t
      ; mutable sets : int
      ; mutable prune_at : int
      }

    let store = { buckets = Stdlib.Hashtbl.create 16; sets = 0; prune_at = 1024 }
    let alive e = Weak.check e.anchor 0

    let value e =
      match Weak.get e.anchor 0 with
      | None -> None
      | Some a -> Ephemeron.K1.query e.data a
    ;;

    let matching e key a =
      match Weak.get e.anchor 0 with
      | Some a' when a' == a ->
        (match Ephemeron.K1.query e.data a with
         | Some (k', v) when K.equal k' key -> Some v
         | Some _ | None -> None)
      | Some _ | None -> None
    ;;

    let find t key =
      match Stdlib.Hashtbl.find_opt t.buckets (K.hash key) with
      | None -> None
      | Some entries ->
        let a = anchor key in
        Stdlib.List.find_map (fun e -> matching e key a) entries
    ;;

    let prune t =
      Stdlib.Hashtbl.filter_map_inplace
        (fun _ entries ->
           match Stdlib.List.filter alive entries with
           | [] -> None
           | entries -> Some entries)
        t.buckets
    ;;

    let set t key v =
      let a = anchor key in
      let weak = Weak.create 1 in
      Weak.set weak 0 (Some a);
      let entry = { anchor = weak; data = Ephemeron.K1.make a (key, v) } in
      let h = K.hash key in
      let others =
        match Stdlib.Hashtbl.find_opt t.buckets h with
        | None -> []
        | Some entries ->
          Stdlib.List.filter
            (fun e -> alive e && Option.is_none (matching e key a))
            entries
      in
      Stdlib.Hashtbl.replace t.buckets h (entry :: others);
      t.sets <- t.sets + 1;
      if t.sets >= t.prune_at
      then (
        prune t;
        t.sets <- 0;
        t.prune_at <- max 1024 (Stdlib.Hashtbl.length t.buckets))
    ;;

    let clear t = Stdlib.Hashtbl.reset t.buckets

    let iter t ~f =
      Stdlib.Hashtbl.iter
        (fun _ entries ->
           Stdlib.List.iter (fun e -> Option.iter (value e) ~f:(fun (_, v) -> f v)) entries)
        t.buckets
    ;;
  end)
;;
