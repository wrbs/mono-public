open! Core
open! Import

[%%template
module Definitions = struct
  module type Fields = sig
    type t
    type tags

    val names : string list
    val tags : ([ `Read | `Set_and_create ], t, tags) Field.t_with_perm
  end

  module type With_fields = sig
    type t
    type tags

    module Fields : Fields with type t := t and type tags := tags
  end

  module type Sexpable_with_fields = sig
    type t [@@deriving sexp]

    include With_fields with type t := t
  end

  module type [@mode m = (global, local)] Sexpable_and_comparable_with_fields = sig
    type t [@@deriving compare [@mode.explicit m]]

    include Sexpable_with_fields with type t := t
  end
end

module type Record = sig @@ portable
  include module type of struct
    include Definitions
  end

  module Tags : sig
    type t : value mod contended portable
    [@@deriving compare ~localize, equal ~localize, hash, quickcheck, sexp_of ~stackify]

    (** A simple generator to help you derive quickcheck on flexible-sexp types. It's your
        responsibility to pick [field_names] that do not already exist in the record type
        in question.

        For an example, see the "Quickcheck" section of the README for this library. *)
    val quickcheck_generator
      :  other_field_names:string list
      -> t Quickcheck.Generator.t @ portable

    val empty : t
    val is_empty : t -> bool

    (** The list of fields that were present in the sexp, but not included in the record
        definition. *)
    val field_names : t -> string list

    module Private__for_flexible_sexp_unit_tests_only : sig
      val of_map : Sexp.t String.Map.t -> t
      val to_map : t -> Sexp.t String.Map.t
    end

    module Private__for_ppx_flexible_sexp : sig
      val eq : (t, Sexp.t String.Map.t) Type_equal.t
    end
  end

  module Stable : sig
    module Tags : sig
      module V1 : sig
        type nonrec t = Tags.t
        [@@deriving
          bin_shape
          , compare ~localize
          , equal ~localize
          , hash
          , quickcheck
          , sexp ~stackify
          , sexp_grammar
          , stable_witness]

        (** See unstable documentation. *)
        val quickcheck_generator
          :  other_field_names:string list
          -> t Quickcheck.Generator.t @ portable

        val empty : t
      end
    end

    (** For usage, please see the [doc] directory.

        Notes:

        - The field [tags] is special, and must be present. This is enforced both by the
          functor signature, and at runtime.

        - The underlying sexp representation of [T] must be "record-like". [@sexp.option]
          fields and similar are supported fine. *)
    module Make : sig
      module%template.portable
        [@modality p] [@mode m = (global, local)]
        V1
          (T : Sexpable_and_comparable_with_fields [@mode m] with type tags := Tags.V1.t)
          () : sig
        include Flexible_sexp_intf.S [@modality p] with type t := T.t
        include Comparator.S [@modality p] with type t := T.t
      end
    end

    module Make_without_comparator : sig
      module%template.portable
        [@modality p]
        V1
          (T : Sexpable_with_fields with type tags := Tags.V1.t)
          () : sig
        include Flexible_sexp_intf.S [@modality p] with type t := T.t
      end
    end
  end
end]
