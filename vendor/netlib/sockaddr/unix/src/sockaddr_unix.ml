open! Core

module Addr = struct
  let of_inet_addr (inet_addr : Core_unix.Inet_addr.t) =
    Core_unix.Inet_addr.inet4_addr_to_int63_exn inet_addr |> Sockaddr.Addr.of_int63_exn
  ;;

  let to_inet_addr t = Sockaddr.Addr.to_int63 t |> Core_unix.Inet_addr.inet4_addr_of_int63
end

let to_unix_sockaddr t : Core_unix.sockaddr =
  ADDR_INET (Addr.to_inet_addr (Sockaddr.addr t), Sockaddr.port t)
;;

let of_unix_sockaddr_exn : Core_unix.sockaddr -> Sockaddr.t = function
  | ADDR_INET (a, port) -> Sockaddr.create ~addr:(Addr.of_inet_addr a) ~port
  | ADDR_UNIX _ as a ->
    invalid_argf !"of_unix_sockaddr_exn: not inet: %{sexp:Core_unix.sockaddr}" a ()
;;

module Syscall_result =
  Core_unix.Syscall_result.Make
    (struct
      include Sockaddr

      let to_int = to_int_exn
    end)
    ()
