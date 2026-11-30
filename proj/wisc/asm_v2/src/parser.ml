open! Core
open! Parse
open! Let_syntax

let current_src =
  ref { Location.Source.name = Some "ERROR! Source not configured"; content = "" }
;;

let here : Location.t Parse.t =
  let%map pos = pos () in
  Location.at pos ~src:!current_src
;;

let loc p =
  let%map start = here
  and x = p
  and stop = here in
  Loc.create x ~loc:(Location.join start stop)
;;

let comment =
  let comment_char =
    sat (function
      | '\r' | '\n' -> false
      | _ -> true)
  in
  seq [ char ';'; many comment_char ]
;;

let newline =
  let nl = seq [ option (char '\r'); char '\n' ] in
  let x = seq [ option comment; nl ] in
  quiet x <|> fail [ "newline" ]
;;

let ws_char = quiet (ignore_m (char ' ' <|> char '\t'))
let same_line_ws = many ws_char
let ws_elem = quiet (ws_char <|> newline)
let ws = many ws_elem
let some_same_line_ws = ws_char <* same_line_ws

let non_negative_constant =
  let digits digit ~base =
    fold1
      digit
      ~sep:(option (char '_'))
      ~init:(fun n -> n)
      ~f:(fun acc n -> (acc * base) + n)
  in
  let non_hex base =
    digits
      (sat_map (function
        | '0' .. '9' as c ->
          let n = Char.to_int c - Char.to_int '0' in
          Option.some_if (n < base) n
        | _ -> None))
      ~base
  in
  let hex = digits hex_digit ~base:16 in
  choice
    [ string "0b" *> non_hex 2; string "0o" *> non_hex 8; string "0h" *> hex; non_hex 10 ]
;;

let constant =
  let%map neg = is_match (char '-')
  and n = non_negative_constant in
  match neg with
  | false -> n
  | true -> -n
;;

let ident_start = choice [ char_range 'a' 'z'; char_range 'A' 'Z'; char '_' ]
let ident_rest = ident_start <|> char_range '0' '9'
let ident = string_span (seq [ ident_start; many ident_rest ])
let label_name = ident >>| Ast.Label.Name.of_string
let numeric_label_num = fold1 digit ~init:(fun n -> n) ~f:(fun acc n -> (10 * acc) + n)
let tokens assoc = List.map assoc ~f:(fun (s, x) -> string s *> return x) |> choice
let stringable_tokens l ~to_string = List.map l ~f:(fun x -> to_string x, x) |> tokens

let label_ref =
  let numeric_dir =
    tokens ([ "f", Forwards; "b", Backwards ] : (_ * Ast.Label.Dir.t) list)
  in
  let local =
    let%map num = numeric_label_num
    and dir = numeric_dir in
    Ast.Label.Ref.Local (num, dir)
  in
  let global =
    let%map name = label_name in
    Ast.Label.Ref.Global name
  in
  local <|> global
;;

let expr =
  fix
  @@ fun expr ->
  let unary_op =
    loc (stringable_tokens ~to_string:Ast.Expr.Unary_op.to_string Ast.Expr.Unary_op.all)
  in
  let binary_op ops = loc (stringable_tokens ~to_string:Ast.Expr.Bin_op.to_string ops) in
  let parens inner = choice [ inner; char '(' *> ws *> expr <* ws <* char ')' ] in
  let unaries inner =
    let%map ops = list (unary_op <* ws)
    and x = inner in
    List.fold_right ops ~init:x ~f:(fun op rest ->
      let%map.Loc _ = op
      and _ = rest in
      Ast.Expr.Unary (op, rest))
  in
  let binary_level ops inner =
    let op_call =
      let%map op = binary_op ops <* ws
      and b = inner in
      op, b
    in
    let%map a = inner
    and calls = list op_call ~sep:ws in
    List.fold calls ~init:a ~f:(fun a (op, b) ->
      let%map.Loc _ = a
      and _ = b in
      Ast.Expr.Binary (op, a, b))
  in
  let base =
    loc
      (choice
         [ (label_ref >>| fun l -> Ast.Expr.Label l)
         ; (constant >>| fun n -> Ast.Expr.Constant n)
         ])
  in
  let levels =
    (* following c conventions *)
    [ parens
    ; unaries
    ; binary_level [ Mul; Div; Rem ]
    ; binary_level [ Add; Sub ]
    ; binary_level [ Sll; Sla; Srl ]
    ; binary_level [ And ]
    ; binary_level [ Xor ]
    ; binary_level [ Or ]
    ]
  in
  List.fold_right levels ~f:(fun f lower -> f lower) ~init:base
;;

let register =
  let inner =
    let%map s = string_span (seq [ char '%'; many1 ident_rest ]) in
    Ast.Register.of_string s
  in
  quiet inner <|> fail [ "%reg" ]
;;

let operand =
  let register =
    let%map register = loc register in
    let%map.Loc register in
    Ast.Operand.Register register
  in
  let expr =
    let%map expr in
    let%map.Loc expr in
    Ast.Operand.Expr expr
  in
  choice [ register; expr ]
;;

let opcode =
  let%map ident in
  Ast.Opcode.of_string ident
;;

let label_def =
  let global =
    let%map label = char ':' *> label_name in
    Ast.Label.Def.Global label
  in
  let local =
    let%map num = char '.' *> numeric_label_num in
    Ast.Label.Def.Local num
  in
  choice [ global; local ]
;;

let statement =
  let label_def =
    let%map label_def in
    Ast.Statement.Label_def label_def
  in
  let instruction =
    let%map opcode = loc opcode
    and operands =
      option (some_same_line_ws *> list operand ~sep:(same_line_ws *> char ',' <* ws))
    in
    Ast.Statement.Instruction { opcode; operands = Option.value operands ~default:[] }
  in
  loc (choice [ label_def; instruction ])
;;

let toplevel =
  let%map l =
    ws *> list statement ~sep:(same_line_ws *> newline <* ws) <* ws <* option comment
  in
  { Ast.statements = Iarray.of_list l }
;;

let run src =
  let prev = !current_src in
  current_src := src;
  protect
    ~finally:(fun () -> current_src := prev)
    ~f:(fun () ->
      Parse.run_string toplevel src.content
      |> Result.map_error ~f:(fun { pos; expected } ->
        let loc = Location.at pos ~src in
        Problems.create (Syntax_error { loc; expected })))
;;
