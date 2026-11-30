open Core

module Digest_string =
  (val (String_id.make [@modality portable])
         ~caller_identity:String_id.legacy_identity
         ~module_name:"Ppx_trace_types_runtime.Type_constructor_digest"
         ~include_default_validation:true
         ~include_pretty_printer:false
         ())

module Stable = struct
  module Wire_format = struct
    module V1 = struct
      type t = Digest_string.Stable.V1.t Portable_lazy.Stable.V1.t
      [@@deriving bin_io, compare ~localize, sexp]
    end
  end

  module V1 = struct
    (* [used_at] is a location near the [@stable] or [@stable_constructor] attribute next
       to the type whose digest is recorded here. It makes error messages better: we can
       point the user at the piece of a type declaration that's responsible for a
       mismatch. *)
    type t =
      { digest_string : Wire_format.V1.t
      ; used_at : Source_code_position.Stable.V1.t option [@compare.ignore]
      }
    [@@deriving compare ~localize]

    let t_of_sexp sexp =
      let digest_string = Wire_format.V1.t_of_sexp sexp in
      { digest_string; used_at = None }
    ;;

    let sexp_of_t t = Wire_format.V1.sexp_of_t t.digest_string

    include
      Binable.Of_binable_without_uuid [@mode portable] [@alert "-legacy"]
        (Wire_format.V1)
        (struct
          type nonrec t = t

          let to_binable t = t.digest_string
          let of_binable digest_string = { digest_string; used_at = None }
        end)
  end
end

type nonrec t = Stable.V1.t =
  { digest_string : Digest_string.t Portable_lazy.t
  ; used_at : Source_code_position.t option [@compare.ignore] [@hash.ignore]
  }
[@@deriving compare ~localize, hash]

let sexp_of_t { used_at; digest_string } =
  match used_at with
  | None -> [%sexp_of: Digest_string.t Portable_lazy.t] digest_string
  | Some used_at ->
    [%sexp
      (digest_string : Digest_string.t Portable_lazy.t)
      :: { used_at : Source_code_position.t }]
;;

let of_binable (module M : Binable) used_at =
  let digest_string =
    Portable_lazy.from_fun (fun () ->
      Digest_string.of_string (Bin_prot.Shape.eval_to_digest_string M.bin_shape_t))
  in
  { digest_string; used_at = Some used_at }
;;

module type Binable1 = sig
  type 'a t

  include Binable.S1 with type 'a t := 'a t
end

let of_binable1 (module M : Binable1) used_at =
  (* [M] is a parameterized type and doesn't directly have a bin shape. We can use the bin
     shape we get from applying to any type though. *)
  let module N = struct
    type t = unit M.t [@@deriving bin_io]
  end
  in
  of_binable (module N) used_at
;;

module type Binable2 = sig
  type ('a, 'b) t

  include Binable.S2 with type ('a, 'b) t := ('a, 'b) t
end

let of_binable2 (module M : Binable2) used_at =
  let module N = struct
    type t = (unit, unit) M.t [@@deriving bin_io]
  end
  in
  of_binable (module N) used_at
;;

module type Binable3 = sig
  type ('a, 'b, 'c) t

  include Binable.S3 with type ('a, 'b, 'c) t := ('a, 'b, 'c) t
end

let of_binable3 (module M : Binable3) used_at =
  let module N = struct
    type t = (unit, unit, unit) M.t [@@deriving bin_io]
  end
  in
  of_binable (module N) used_at
;;
