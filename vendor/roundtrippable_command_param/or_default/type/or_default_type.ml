type 'a t =
  | Custom of 'a
  | Default

let of_option = function
  | Some value -> Custom value
  | None -> Default
;;
