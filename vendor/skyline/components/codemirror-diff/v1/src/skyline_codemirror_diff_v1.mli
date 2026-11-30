open! Core

module Deleted_line : sig
  (** A deleted-line widget's line number in the base document, and whether it renders
      first in its contiguous block of deleted lines. *)
  type t =
    { base_line_number : int
    ; is_first_line_in_block : bool
    }
end

val deleted_line_of_widget : Codemirror.View.Widget_type.t -> Deleted_line.t option

module Diff_side : sig
  type t =
    | Left
    | Right
  [@@deriving equal]
end

(** A facet indicating which side of a side-by-side diff this editor represents. Returns
    [None] for non-side-by-side editors. *)
val diff_side : (Diff_side.t, Diff_side.t option) Codemirror.State.Facet.t Lazy.t

(** A Codemirror extension that renders a diff of the editor state vs [original]. When
    [context] is [Some lines], the document contents that are beyond the context will be
    hidden. *)
val changes
  :  keep_ws:bool
  -> context:int option
  -> original:string
  -> Codemirror.State.Extension.t

(** The diff between the two documents of a side-by-side view, computed once and shared by
    both editors. *)
module Segments : sig
  type t [@@deriving equal, sexp_of]

  val create : keep_ws:bool -> original:string -> document:string -> t
end

(** A pair of codemirror extensions that can render a side-by-side diff in two differerent
    editors: the [`Left] editor shows [original], the [`Right] one [document].

    This will add spacing to align both sides, assuming the editors' contents match the
    strings [segments] was created from. *)
val side_by_side
  :  ?report_error:(unit Or_error.t -> unit Bonsai.Effect.t)
  -> context:int option
  -> segments:Segments.t
  -> [ `Left | `Right ]
  -> Codemirror.State.Extension.t

(** Renders all lines with a green background, matching the way added lines are rendered
    by [changes]. *)
val all_added : Codemirror.State.Extension.t Lazy.t

(** Renders all lines with a red background, matching the way deleted lines are rendered
    by [changes]. *)
val all_deleted : Codemirror.State.Extension.t Lazy.t

(** Checks if [line_number] is part of the diff in the given editor state, i.e. if a line
    would render as added or deleted by [changes] / [side_by_side]. Defaults to true if no
    diff metadata provided to support [all_added] / [all_deleted] *)
val is_diff_line : Codemirror.State.Editor_state.t -> line_number:int -> bool
