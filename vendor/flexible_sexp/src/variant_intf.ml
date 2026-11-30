open! Core
open! Import

[%%template
module Definitions = struct
  module type Variants = sig
    type t
    type other

    val descriptions : (string * int) list
    val other : (other -> t) Variantslib.Variant.t
  end

  module type With_variants = sig
    type t
    type other

    module Variants : Variants with type t := t and type other := other
  end

  module type Sexpable_with_variants = sig
    type t [@@deriving sexp]

    include With_variants with type t := t
  end

  module type [@mode m = (global, local)] Sexpable_and_comparable_with_variants = sig
    type t [@@deriving compare [@mode.explicit m]]

    include Sexpable_with_variants with type t := t
  end
end

module type Variant = sig @@ portable
  include module type of struct
    include Definitions
  end

  module Other : sig
    (** enumerate behaves as if this is [Nothing.t]. *)
    type t : immutable_data
    [@@deriving
      compare ~localize, enumerate, equal ~localize, globalize, hash, sexp_of ~stackify]

    (** A simple generator to help you derive quickcheck on flexible-sexp types. It's your
        responsibility to pick [other_constructor_names] that do not already exist in the
        variant type in question.

        For an example, see the "Quickcheck" section of the README for this library. *)
    val quickcheck_generator
      :  other_constructor_names:string list
      -> t Quickcheck.Generator.t @ portable

    val quickcheck_observer : t Quickcheck.Observer.t
    val quickcheck_shrinker : t Quickcheck.Shrinker.t

    module Private__for_flexible_sexp_unit_tests_only : sig
      val of_sexp : Sexp.t -> t
    end

    module Private__for_ppx_flexible_sexp : sig
      val eq : (t, Sexp.t) Type_equal.t
    end
  end

  module Stable : sig
    module Other : sig
      module V1 : sig
        (** enumerate behaves as if this is [Nothing.t]. *)
        type nonrec t : immutable_data = Other.t
        [@@deriving
          bin_shape
          , compare ~localize
          , enumerate
          , equal ~localize
          , globalize
          , hash
          , sexp ~stackify
          , sexp_grammar
          , stable_witness]

        (** See unstable documentation. *)
        val quickcheck_generator
          :  other_constructor_names:string list
          -> t Quickcheck.Generator.t @ portable

        val quickcheck_observer : t Quickcheck.Observer.t
        val quickcheck_shrinker : t Quickcheck.Shrinker.t
      end
    end

    (** For usage, please see the [doc] directory.

        Notes:

        - The variant constructor [Other] is special, and must be present. This is
          enforced both by the functor signature, and at runtime. *)
    module Make : sig
      module%template.portable
        [@modality p] [@mode m = (global, local)]
        V1
          (T : Sexpable_and_comparable_with_variants
               [@mode m]
               with type other := Other.V1.t)
          () : sig
        include Flexible_sexp_intf.S [@modality p] with type t := T.t
        include Comparator.S [@modality p] with type t := T.t
      end
    end

    module Make_without_comparator : sig
      module%template.portable
        [@modality p]
        V1
          (T : Sexpable_with_variants with type other := Other.V1.t)
          () : sig
        include Flexible_sexp_intf.S [@modality p] with type t := T.t
      end
    end
  end
end]
