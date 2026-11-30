open! Core
open! Wisc
open Or_problems.Let_syntax

module Operand_shape = struct
  type no_rest = [ `no_rest ]
  type rest = [ `rest ]

  module Part = struct
    type (_, _, _) t =
      | Required : (Ast.Operand.t, 'a, 'a) t
      | Optional : (Ast.Operand.t option, 'a, 'a) t
      | Rest : (Ast.Operand.t list, no_rest, rest) t
  end

  type (_, _) t' =
    | [] : (unit, no_rest) t'
    | ( :: ) : ('a, 's_in, 's_out) Part.t * ('b, 's_in) t' -> ('a -> 'b, 's_out) t'

  type 'a t = T : ('a, _) t' -> 'a t [@@unboxed]

  let rec min_args : type a s. (a, s) t' -> int = function
    | [] -> 0
    | Required :: rest -> 1 + min_args rest
    | Optional :: rest -> min_args rest
    | Rest :: rest -> min_args rest
  ;;

  let rec max_args_exn : type a s. (a, s) t' -> int = function
    | [] -> 0
    | Required :: rest -> 1 + max_args_exn rest
    | Optional :: rest -> 1 + max_args_exn rest
    | Rest :: _ -> assert false
  ;;

  let max_args : type a. (a, no_rest) t' -> int =
    fun t -> max_args_exn t (* encoding it can't raise in this type case *)
  ;;

  let check (type a) (top : a t) (args : Ast.Operand.t list) ~opcode ~loc
    : a Hlist.t Or_problems.t
    =
    let (T top) = top in
    let too_few () =
      Or_problems.fail
        (Too_few_args
           { opcode; loc; expected_at_least = min_args top; provided = List.length args })
    in
    let rec aux : type a s. (a, s) t' -> Ast.Operand.t list -> a Hlist.t Or_problems.t =
      fun t args ->
      match t with
      | [] ->
        (match args with
         | [] -> Ok []
         | unexpected :: _ ->
           Or_problems.fail
             (Unexpected_arg
                { opcode; loc = Loc.loc unexpected; max_args = max_args_exn top }))
      | elem :: rest ->
        let handle_rest l ~(f : _ -> a Hlist.t) =
          match aux rest l with
          | Error error -> Error error
          | Ok res -> Ok (f res)
        in
        (match elem, args with
         | Required, [] -> too_few ()
         | Optional, [] -> handle_rest [] ~f:(fun res -> None :: res)
         | Rest, [] -> handle_rest [] ~f:(fun res -> [] :: res)
         | Required, arg :: args -> handle_rest args ~f:(fun res -> arg :: res)
         | Optional, arg :: args ->
           let taken, used_later =
             match List.length args > min_args t with
             | true -> Some arg, args
             | false -> None, arg :: args
           in
           handle_rest used_later ~f:(fun res -> taken :: res)
         | Rest, args ->
           let needed_later = max_args rest in
           let to_take = List.length args - needed_later in
           let #(taken, used_later) = List.split_n args to_take in
           handle_rest used_later ~f:(fun res -> taken :: res))
    in
    aux top args
  ;;
end

module Expr = struct
  type t =
    | Parsed of Ast.Expr.t Loc.t
    | Check_range of
        { inner : t Loc.t
        ; min : int
        ; max : int
        }
    | Constant of int
    | Binary of Ast.Expr.Bin_op.t * t * t
    | Unary of Ast.Expr.Unary_op.t * t

  module O = struct
    let ( + ) a b = Binary (Add, a, b)
  end
end

module Entry = struct
  type t =
    | Define of Ast.Label.Name.t * Expr.t
    | Define_local of int
    | Output of Expr.t

  let size = function
    | Define _ | Define_local _ -> 0
    | Output _ -> 1
  ;;
end

module Segment = struct
  type t =
    { start : Expr.t
    ; stop : Expr.t option
    ; entries : Entry.t Queue.t
    ; local_labels : int Queue.t list Int.Table.t
    }
end

module Op_name = struct
  let base_of_string s = [%of_string: Instruction.Op.t] (String.uppercase s)

  type directive =
    [ `dat
    | `alias
    | `define
    ]
  [@@deriving of_string ~case_insensitive]

  type pseudo_comp =
    [ `sgu
    | `sgt
    | `sle
    | `sge
    | `sleu
    | `sgeu
    ]
  [@@deriving of_string ~case_insensitive]

  type pseudo =
    [ pseudo_comp
    | `mov
    | `neg
    | `not
    | `bnz
    | `blez
    | `j
    | `jr
    | `nop
    ]
  [@@deriving of_string ~case_insensitive]

  type t =
    [ Instruction.Op.t
    | directive
    | pseudo
    ]
  [@@deriving of_string]

  let of_opcode opcode =
    match of_string (Ast.Opcode.to_string (Loc.value opcode)) with
    | x -> Ok x
    | exception _ -> Or_problems.fail (Opcode_not_found opcode)
  ;;
end

module Op = struct
  type x = Ast.Operand.t

  type _ t =
    | Arith : Instruction.Op.arith -> (x -> x -> x -> unit) t
    | Branch : Instruction.Op.branch -> (x -> x -> x option -> unit) t
    | Lda : (x -> x -> x option -> unit) t
    | Sto : (x -> x -> x option -> unit) t
    | Jump : Instruction.Op.jump -> (x -> x -> x option -> unit) t
    | Nop : unit t
    | Pseudo_comp : Op_name.pseudo_comp -> (x -> x -> x -> unit) t
    | Bnz : (x -> x -> unit) t
    | Blez : (x -> x -> unit) t
    | Mov : (x -> x -> unit) t
    | Neg : (x -> x -> unit) t
    | Not : (x -> x -> unit) t
    | Jr : (x -> x option -> unit) t
    | J : (x -> x option -> unit) t
    | Alias : (x -> x -> unit) t
    | Define : (x -> x -> unit) t
    | Dat : (x -> x list -> unit) t

  type packed = Packed : _ t -> packed

  let of_op_name : Op_name.t -> packed = function
    | #Instruction.Op.arith as op -> Packed (Arith op)
    | #Instruction.Op.branch as op -> Packed (Branch op)
    | `LDA -> Packed Lda
    | `STO -> Packed Sto
    | #Instruction.Op.jump as op -> Packed (Jump op)
    | `nop -> Packed Nop
    | #Op_name.pseudo_comp as op -> Packed (Pseudo_comp op)
    | `bnz -> Packed Bnz
    | `blez -> Packed Blez
    | `mov -> Packed Mov
    | `neg -> Packed Neg
    | `not -> Packed Not
    | `jr -> Packed Jr
    | `j -> Packed J
    | `alias -> Packed Alias
    | `define -> Packed Define
    | `dat -> Packed Dat
  ;;

  let shape : type a. a t -> a Operand_shape.t = function
    | Arith _ -> T [ Required; Required; Required ]
    | Branch _ -> T [ Required; Required; Optional ]
    | Lda -> T [ Required; Required; Optional ]
    | Sto -> T [ Required; Required; Optional ]
    | Jump _ -> T [ Required; Required; Optional ]
    | Nop -> T []
    | Pseudo_comp _ -> T [ Required; Required; Required ]
    | Bnz -> T [ Required; Required ]
    | Blez -> T [ Required; Required ]
    | Mov -> T [ Required; Required ]
    | Neg -> T [ Required; Required ]
    | Not -> T [ Required; Required ]
    | Jr -> T [ Required; Optional ]
    | J -> T [ Required; Optional ]
    | Alias -> T [ Required; Required ]
    | Define -> T [ Required; Required ]
    | Dat -> T [ Required; Rest ]
  ;;
end

type t =
  { declared_labels : Location.t Ast.Label.Name.Table.t
  ; prev_segments : Segment.t Queue.t
  ; cur_segment : Segment.t
  ; mutable cur_offset : int
  }

let enqueue t entry =
  Queue.enqueue t.cur_segment.entries entry;
  t.cur_offset <- t.cur_offset + Entry.size entry
;;

let define_label t ~label ~loc ~value =
  enqueue t (Define (label, value));
  match Hashtbl.find t.declared_labels label with
  | Some existing_definition ->
    Or_problems.fail (Label_already_defined { label = label, ~loc; existing_definition })
  | None ->
    Hashtbl.set t.declared_labels ~key:label ~data:loc;
    Ok ()
;;

let handle_op _t op args ~loc =
  let rec aux : type a. a Op.t -> a Hlist.t -> unit Or_problems.t =
    fun op args ->
    match op, args with
    | J, [ rs1; rs2 ] ->
      aux
        (Jump `JLR)
        [ Loc.create (Ast.Operand.Register (Ast.Register.of_string "%0")) ~loc; rs1; rs2 ]
    | _ -> assert false
  in
  aux op args
;;

let handle_statement t ((statement, ~loc) : Ast.Statement.t) =
  match statement with
  | Label_def (Global label) ->
    define_label t ~label ~loc ~value:Expr.O.(t.cur_segment.start + Constant t.cur_offset)
  | Label_def (Local _) -> assert false
  | Instruction { opcode; operands } ->
    let%bind op_name = Op_name.of_opcode opcode in
    let (Packed op) = Op.of_op_name op_name in
    let shape = Op.shape op in
    let%bind args = Operand_shape.check shape operands ~opcode ~loc in
    handle_op t op args ~loc
;;
