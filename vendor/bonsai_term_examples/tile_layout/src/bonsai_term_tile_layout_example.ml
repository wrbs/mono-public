open! Core
module Basic_example = Basic_example
module Workbench_example = Workbench_example

let command =
  Command.group
    ~summary:"Bonsai_term_tile_layout examples"
    [ "basic", Basic_example.command; "workbench", Workbench_example.command ]
;;
