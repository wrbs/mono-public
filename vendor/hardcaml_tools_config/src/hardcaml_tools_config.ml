let iverilog = "iverilog"

(* [vvp] is the runtime half of Icarus Verilog: [iverilog] compiles to a [.vvp] file which
   [vvp] then executes. It comes from the same Nix package as [iverilog]. *)
let vvp = "vvp"
let ghdl = "ghdl"
let verilator = "verilator"
let minisat = "minisat"
let picosat = "picosat"
let z3 = "z3"
let nusmv = "NuSMV"
let yosys = "yosys"
let modelsim_bin = None
let xcelium = "xrun"

(* Extra environment variables passed to external simulators so they can check out
   licenses. *)
let additional_license_servers = []
let ebmc5 = "ebmc"
