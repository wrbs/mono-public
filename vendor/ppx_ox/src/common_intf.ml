open! Ppx_helpers.Base_lite
open Ppxlib

module Definitions = struct
  module Ox_type = struct
    type t =
      | Ptr
      | Addr
    [@@deriving enumerate]
  end

  module Externality = struct
    (** Whether to use types and functions that support internal data (e.g. whether to use
        types and functions from [Ox.Ptr] or [Ox.Ptr.Ext]) *)

    type t =
      | Gen
      | Ext
    [@@deriving enumerate]
  end

  module Mutability = struct
    (** Whether to use types and functions that support mutable data (e.g. whether to use
        types and functions from [Ox.Ptr] or [Ox.Ptr.Imm]) *)

    type t =
      | Mut
      | Imm
    [@@deriving enumerate]
  end

  module Safety = struct
    (** Whether the extension point should allow operations that are unsafe in the
        [Ox_type]'s API, e.g. using [Ptr.of_box] to create an [Addr]. *)

    type t =
      | Safe
      | Unsafe
    [@@deriving enumerate]
  end

  module Template_modes = struct
    (** Axes that [Ox] templates over *)

    type t =
      | Locality
      | Visibility
    [@@deriving enumerate]
  end

  module Instance = struct
    (** All the information needed to reach functions from the correct module and
        templating. For example
        {[
          Instance.runtime_function
            ~loc
            ~is_external:false
            { ox_type = Ptr; ext = Ext; mut = Imm; modes = [ Locality, "local" ] }
            "of_idx"
        ]}
        returns the expression
        {[
          Ppx_ox_runtime.Ptr.Ext.Imm.of_idx__local
        ]}

        Each corresponds also to some extension named [Instance.extension_name t], e.g.
        [[%ptr.ext.imm] [@mode local]] for the above. *)

    type t =
      { ox_type : Ox_type.t
      ; ext : Externality.t
      ; mut : Mutability.t
      ; safety : Safety.t
      ; modes : (Template_modes.t * string) list
      }
  end

  module Supported = struct
    (** Whether some method of parsing and rewriting in [ppx_ox] is supported for a
        specific instance: the return type of [Extension.supported] below. *)

    type t =
      | Yes
      | No_because of string
  end

  module type Extension = sig
    (** A module representing one way to interpret one of the family of [ppx_ox]
        extensions *)

    type parsed

    (** Can this interpretation be applied to the extension point represented by the
        instance? If not, why? For example, only generic (non-[Ext]) ptrs and addrs
        support [of_idx]. *)
    val supported : Instance.t -> Supported.t

    (** Parse an expression payload if it matches the shape expected by this
        interpretation of the extension point.

        If this extension can contain sub-expressions that themselves may be transformed
        by any of the other extensions in the ppx, they are passed to [match_all] or
        [match_triggers].

        [match_triggers] matches on an expression and transforms those expressions that
        are unambiguous "triggers" for further rewriting (in our implementation, [!_] and
        [_ := _]). In most cases, [match_] should call [match_triggers] on its
        sub-expressions.

        [match_all] matches on an expression and applies all available transforms. It
        should be used more rarely than [match_triggers], because it includes rewrites of
        more ambiguous syntax (for example, [_.#_], which may very well be an unboxed
        projection).

        Specifically, we only call [match_all] from [match_]es that themselves could have
        been initiated by [match_triggers]. *)
    val match_
      :  match_all:(expression -> expression)
      -> match_triggers:(expression -> expression)
      -> expression
      -> parsed option

    (** Convert the result of successful parsing into the final expression *)
    val transform : loc:location -> path:string -> Instance.t -> parsed -> expression
  end
end

module type Common = sig
  include module type of struct
    include Definitions
  end

  module Template_modes : sig
    include module type of struct
      include Template_modes
    end

    val of_mutability : t -> mut:Mutability.t -> string list
    val default : t -> string

    (** The axis a mode belongs to, or [None] if it is not a mode [ppx_ox] recognizes *)
    val of_mode : string -> t option
  end

  module Instance : sig
    include module type of struct
      include Instance
    end

    val all : t list

    (** [runtime_function ~is_external ~loc { ox_type; ext; mut; modes } fun] is an
        expression representing the function named [fun] from the appropriate submodule
        path in [Ppx_ox_runtime], as determined by [ox_type], [ext], and [mut], and with
        the appropriate templating determined by [modes].

        Unless [is_external], the function is annotated with [[@inlined]]. *)
    val runtime_function : loc:location -> is_external:bool -> t -> string -> expression

    (** [runtime_idx_external ~loc { mut; _ } fun] is the external named [fun] from [Idx]
        or [Idx.Imm], as determined by [mut]. *)
    val runtime_idx_external : loc:location -> t -> string -> expression

    (** [runtime_type ~loc { ox_type; ext; mut; _ } var] is the appropriate version of
        [var Ptr.t] or [var Addr.t], as determined [ox_type], [ext], and [mut] *)
    val runtime_type : loc:location -> t -> core_type -> core_type

    (** The ppx-template compatible extension name corresponding to [t]. If
        [explicit:true], includes [ox@.] at the beginning. *)
    val extension_name : explicit:bool -> t -> string

    (** The [instance] whose [modes] have been [mod]ded along the locality axis, which is
        mostly useful for reaching for an identifier bound to an [external] that is
        [[@local_opt]] *)
    val for_local_opt : t -> t
  end

  module Supported : sig
    include module type of struct
      include Supported
    end

    (** The rejection used by extensions that construct pointers into OCaml values, which
        [Ext] instances do not support. Suggests the corresponding non-[Ext] extension. *)
    val no_ext_into_ocaml_values : Instance.t -> t
  end

  (** [wrap_exhaustiveness_check ~loc ~matched_ty pat bound_expr rest] wraps [rest] with a
      check for the exhaustiveness of a record pattern [pat] of some type ['a].
      [bound_expr] witness the record type, and must itself have type [matched_ty 'a].
      [bound_expr] is not evaluated. *)
  val wrap_exhaustiveness_check
    :  loc:location
    -> matched_ty:(loc:location -> core_type -> core_type)
    -> pattern
    -> expression
    -> expression
    -> expression

  (** [bind_in ~loc ?prefix expr rhs] binds an expression to a fresh name to reference it
      multiple times without duplicating work/side effects. It ~produces
      {[
        let var_pat = expr in
        rest
      ]}
      where [var_pat] and [var_exp] are produced by generating a symbol with [?prefix] and
      [rest] is [rhs var_exp]. *)
  val bind_in
    :  loc:location
    -> ?prefix:string
    -> expression
    -> (expression -> expression)
    -> expression
end
