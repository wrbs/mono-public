open! Core
open! Async
open! Wisc

let command =
  Command.async ~summary:"load a rom file"
  @@
  let%map_open.Command tty_path =
    flag_optional_with_default_doc_string
      "tty"
      string
      [%to_string: string]
      ~default:"/dev/ttyUSB1"
      ~doc:"(path) tty to connect to"
  and rom_path = anon ("ROM_PATH" %: string) in
  fun () ->
    let%bind { sections } = Reader.file_contents rom_path >>| Rom_file.of_string in
    let%bind driver, ~output = Tty_driver.create_exn ~tty_path in
    don't_wait_for (Pipe.drain output);
    let%bind () =
      Deferred.Iarray.iter ~how:`Sequential sections ~f:(fun { start; data } ->
        Tty_driver.write driver ~addr:start ~data)
    in
    Tty_driver.run driver
;;
