(* [Dedent] deliberately does not depend on [Base]: it is linked into the
   [ppx_string_dedent] rewriter, where [base] is by far the largest archive. Everything
   else the implementation needs is in the standard library; only these three functions
   have no equivalent there. In particular [Stdlib.String.trim] is not a substitute for
   [lstrip]/[rstrip]: it is two-sided, and its notion of whitespace omits '\011'. *)

module Char = struct
  include Stdlib.Char

  let is_whitespace = function
    | '\t' | '\n' | '\011' (* vertical tab *) | '\012' (* form feed *) | '\r' | ' ' ->
      true
    | _ -> false
  ;;
end

module String = struct
  include Stdlib.StringLabels

  (* [Base.String.drop_prefix] yields [""] rather than raising when [n] exceeds the length
     of [t]. [drop_indentation] relies on this: a blank line contributes no indentation of
     its own, but is still dropped against the indentation of its neighbours. *)
  let drop_prefix t n = if n >= length t then "" else sub t ~pos:n ~len:(length t - n)

  let lstrip t =
    let n = length t in
    let rec loop i = if i < n && Char.is_whitespace t.[i] then loop (i + 1) else i in
    let i = loop 0 in
    if i = 0 then t else sub t ~pos:i ~len:(n - i)
  ;;

  let rstrip t =
    let rec loop i = if i >= 0 && Char.is_whitespace t.[i] then loop (i - 1) else i in
    let i = loop (length t - 1) in
    if i = length t - 1 then t else sub t ~pos:0 ~len:(i + 1)
  ;;
end
