module Stable = struct
  open Core.Core_stable

  module V1 = struct
    type t =
      { id : int
      ; name : string
      }
    [@@deriving bin_io, compare ~localize, hash, sexp]

    let%expect_test _ =
      print_endline [%bin_digest: t];
      [%expect {| b5ed661012a1a9fe37defb5a85a5dcf0 |}]
    ;;
  end
end

open Core
include Stable.V1

let id_is_user_facing id = Int.( >= ) id 0
let name_is_user_facing name = not (String.is_prefix name ~prefix:"!")

let validate_name name =
  if String.mem name '.'
  then raise_s [%message "name may not contain '.'" (name : string)]
;;

let create_exn ?id ~name () =
  let id =
    match id with
    | Some x -> x
    | None -> Trace_types_pearson_hash.hash name
  in
  validate_name name;
  if not (id_is_user_facing id) then raise_s [%message "id is internal" (id : int)];
  if not (name_is_user_facing name)
  then raise_s [%message "name is internal" (name : string)];
  { id; name }
;;

let create_internal_exn ?id ~name () =
  let id =
    match id with
    | Some x -> x
    | None -> Trace_types_pearson_hash.hash name
  in
  validate_name name;
  if id_is_user_facing id then raise_s [%message "id is user-facing" (id : int)];
  if name_is_user_facing name
  then raise_s [%message "name is user-facing" (name : string)];
  { id; name }
;;
