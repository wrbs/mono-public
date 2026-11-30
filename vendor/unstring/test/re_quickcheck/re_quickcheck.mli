open Base
open Base_quickcheck

(* Note: [Re] has a bunch of compatibility layers which can parse regexes from different
   input formats, such as [Re.Perl], [Re.Pcre] etc. The corresponding parse functions all
   output the same [Re.t] type.

   The exception is [Re.Str], which currently does not output the same type [Re.t] *)

(** Compiles [Re.t] into a [Base_quickcheck.Generator.t]. Note this uses the parsed but
    not compiled type (i.e. do *not* call [Re.compile] after creating the regex).

    All output of the generator matches the regex by default (see [?errors] for
    exceptions), although the extent of the match need not be the entire string.

    If the regex starts or ends with a lookaround assertion that does not match edge of
    string (for example, must be a word character before the entire regex), the generator
    adds one extra character to fit the regex, but the extent of the match does not
    include that extra character.

    If the regex matches no strings at all, [compile_string] throws an exception. Thus if
    [compile_string] returns normally, the returned generator is guaranteed to be able to
    produce values.

    {4 ?anchored (default: false)}

    The [~anchored] flag controls the generation of padding characters around the portion
    of generated strings that matches the given regex.

    If [~anchored:false], padding characters may be added to the beginning and/or end of
    generated strings, except as prohibited by ^ and $ assertions in the given regex.

    If [~anchored:true], padding characters are not added to the beginning and/or end of
    generated strings except as necessary to match lookaround assertions.

    {4 ?errors (default: false)}

    If [~errors:true], then the generator has a chance to deliberately insert errors into
    the generated string. The result generates some strings that match the regex and some
    that do not; non-matching strings are usually similar to some other string that does
    match the regex.

    If the regex does not match any strings, [compile_string] still raises even if
    [~errors:true], rather than produce a generator of only non-matching strings.

    Errors include inserts/deletes/character changes in the output string, with a heavy
    bias towards generating regex special characters such as '(', ')', '*', '+', '?', and
    '\\'. *)
val compile_string : ?anchored:bool -> ?errors:bool -> Re.t -> string Generator.t

(** As [compile_string], but produces ropes instead. *)
val compile_rope : ?anchored:bool -> ?errors:bool -> Re.t -> Rope.t Generator.t

(**/**)

open Re.Private

module For_unit_tests : sig
  val cset_upper : Cset.t
  val cset_lower : Cset.t
  val cset_wordc : Cset.t
  val cset_nonword : Cset.t
  val cset_newline : Cset.t
  val cset_to_lower : Cset.t -> Cset.t
  val cset_to_upper : Cset.t -> Cset.t
end
