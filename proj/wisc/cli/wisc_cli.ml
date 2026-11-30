open! Core

let command =
  Command.group
    ~summary:"wisc stuff"
    [ "fpga", Fpga.command; "driver", Tty_driver.command; "load", Load_rom.command ]
;;

let run () = Command_unix.run command
