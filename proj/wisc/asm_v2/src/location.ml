open! Core

module Source = struct
  type t = Grace.Source.string_source =
    { name : string option
    ; content : string
    }
  [@@deriving compare, equal]

  let compare t t' = if phys_equal t t' then 0 else compare t t'
  let equal t t' = if phys_equal t t' then true else equal t t'
end

module Range = struct
  type t =
    { start : int
    ; stop : int
    }
  [@@deriving compare, equal]

  let to_string { start; stop } = [%string "%{start#Int}..%{stop#Int}"]
  let sexp_of_t t = [%sexp (to_string t : string)]

  let at x =
    assert (x >= 0);
    { start = x; stop = x }
  ;;

  let join t t' = { start = min t.start t'.start; stop = max t.stop t'.stop }
  let between a b = join (at a) (at b)
end

type t =
  { src : Source.t
  ; range : Range.t
  }
[@@deriving compare, equal]

let to_string { src; range } =
  match src.name with
  | Some filename -> [%string "%{filename}:%{range#Range}"]
  | None -> [%string "%{range#Range}"]
;;

let sexp_of_t t = [%sexp (to_string t : string)]
let create range ~src = { src; range }
let at x ~src = create (Range.at x) ~src
let between x y ~src = create (Range.between x y) ~src

let join t t' =
  match [%equal: Source.t] t.src t'.src with
  | true -> { src = t.src; range = Range.join t.range t'.range }
  | false ->
    raise_s
      [%message
        "Location.join: locations from different file contents"
          ~filename:(t.src.name : string option)
          ~other_filename:(t'.src.name : string option)]
;;

let to_grace { src; range = { start; stop } } =
  Grace.Range.create
    ~source:(`String src)
    (Grace.Byte_index.of_int start)
    (Grace.Byte_index.of_int stop)
;;
