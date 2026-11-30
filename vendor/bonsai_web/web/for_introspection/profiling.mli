open! Core

(** [For_profiling] provides the needed hooks for tooling to "profile" bonsai apps. This
    is used by the bonsai debugger devtool panel to profile web apps. *)

(** [run_top_level_side_effects] should run at the very beginning/top level of the app. *)
val run_top_level_side_effects : unit Lazy.t

module Computation_watcher : sig
  (** [log_all_nodes_in_javascript_console] only works in web. Using print_endline in
      Js_of_ocaml seems to separate the input string on newline characters and then log
      them individually, which is not the behavior we want.

      The default behavior of print_endline/console.log will turn `lib/test/file` into a
      url-ish string that looks like `lib<a href="/test/file" />`. It will also shorten
      really long URLs into shorter ones somewhat arbitrarily (ex:
      `lib/super/long/name/or/something` -> `lib/sup......./something`)

      This function prevents the above behavior *)
  val log_all_nodes_in_javascript_console : unit -> unit
end

type timer

val default_instrumentation_for_incr_dom_start_app
  : ( Bonsai.Private.Instrumentation.Profiled_event.t
      , timer )
      Bonsai.Private.Instrumentation.Config.t

module For_testing : sig
  val start_action_logger_profiling : unit -> unit
  val stop_action_logger_profiling : unit -> unit
  val start_bonsai_bug_profiling : unit -> unit
  val stop_bonsai_bug_profiling : unit -> unit
  val start_computation_watcher : unit -> unit
  val stop_computation_watcher : unit -> unit
end
