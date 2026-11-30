open! Core

open struct
  open Hardcaml_hobby_boards
  module Nexys = Nexys_a7_100t
end

let project_name = "wisc"

let build_command =
  Command.basic ~summary:"generate the toplevel in the directory"
  @@
  let%map_open.Command dir =
    flag [%var_dash_name] (required string) ~doc:"- path to dir to generate"
  in
  fun () ->
    let board = Wisc_hw.Nexys_top.create () in
    let ~verilog, ~xdc = Nexys.generate_files board ~name:project_name in
    let filename ext = dir ^/ [%string "%{project_name}.%{ext}"] in
    Out_channel.write_all (filename "v") ~data:verilog;
    Out_channel.write_all (filename "xdc") ~data:xdc
;;

let command = Command.group ~summary:"the hardware design" [ "build", build_command ]
