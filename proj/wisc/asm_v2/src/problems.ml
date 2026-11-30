open! Core

module Problem = struct
  type t =
    | Syntax_error of
        { loc : Location.t
        ; expected : String.Set.t
        }
    | Unexpected_arg of
        { loc : Location.t
        ; opcode : Ast.Opcode.t Loc.t
        ; max_args : int
        }
    | Too_few_args of
        { loc : Location.t
        ; opcode : Ast.Opcode.t Loc.t
        ; expected_at_least : int
        ; provided : int
        }
    | Label_already_defined of
        { label : Ast.Label.Name.t Loc.t
        ; existing_definition : Location.t
        }
    | Opcode_not_found of Ast.Opcode.t Loc.t
  [@@deriving sexp_of]

  let label ?secondary (loc : Location.t) fmt =
    let priority : Grace.Diagnostic.Priority.t =
      match secondary with
      | None -> Primary
      | Some () -> Secondary
    in
    Grace.Diagnostic.Label.createf ~priority ~range:(Location.to_grace loc) fmt
  ;;

  let to_diagnostic = function
    | Syntax_error { loc; expected } ->
      let expected =
        match Set.is_empty expected with
        | true -> ""
        | false ->
          let s =
            Sexp.to_string_hum
              ~max_width:Format.pp_infinity
              [%sexp (expected : String.Set.t)]
          in
          [%string ": expected %{s}"]
      in
      Grace.Diagnostic.createf
        ~labels:[ label loc "syntax error%s" expected ]
        Error
        "Syntax error%s"
        expected
    | Unexpected_arg { opcode; loc; max_args } ->
      Grace.Diagnostic.createf
        ~labels:
          [ label loc "unexpected arg"
          ; label ~secondary:() (Loc.loc opcode) "expects at most %d" max_args
          ]
        Error
        "Unexpected argument for %s: expected at most %d"
        (Ast.Opcode.to_string (Loc.value opcode))
        max_args
    | Too_few_args { loc; opcode; expected_at_least; provided } ->
      Grace.Diagnostic.createf
        ~labels:
          [ label loc "too few args provided"
          ; label ~secondary:() (Loc.loc opcode) "expects at least %d" expected_at_least
          ]
        Error
        "Too few args provided for %s: expected at least %d but got %d"
        (Ast.Opcode.to_string (Loc.value opcode))
        expected_at_least
        provided
    | Label_already_defined { label = l; existing_definition } ->
      Grace.Diagnostic.createf
        ~labels:
          [ label (Loc.loc l) "label already defined"
          ; label ~secondary:() existing_definition "existing definition"
          ]
        Error
        "Label already defined: %s"
        (Ast.Label.Name.to_string (Loc.value l))
    | Opcode_not_found (opcode, ~loc) ->
      Grace.Diagnostic.createf
        ~labels:[ label loc "opcode not found" ]
        Error
        "Opcode not found: %s"
        (Ast.Opcode.to_string opcode)
  ;;
end

type t = Problem.t Nonempty_list.t [@@deriving sexp_of]

let create problem : t = [ problem ]
let join t t' = Nonempty_list.( @ ) t t'

let grace_config =
  lazy
    (let use_ansi =
       (not am_running_test)
       && (not Grace_ansi_renderer.Config.no_color)
       && Core_unix.isatty Core_unix.stderr
     in
     { Grace_ansi_renderer.Config.default with use_ansi = Some use_ansi })
;;

let pp ppf t =
  let config = Lazy.force grace_config in
  Nonempty_list.iter t ~f:(fun problem ->
    Grace_ansi_renderer.pp_diagnostic ~config ppf (Problem.to_diagnostic problem))
;;

let pp_compact ppf t =
  let config = Lazy.force grace_config in
  Nonempty_list.iter t ~f:(fun problem ->
    Grace_ansi_renderer.pp_compact_diagnostic ~config ppf (Problem.to_diagnostic problem))
;;
