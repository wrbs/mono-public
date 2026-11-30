set PROJECT_NAME "wisc"
set FPGA_PART "xc7a100tcsg324-1"
set OUT_DIR "_out"
set DEBUG false

set_part $FPGA_PART
read_verilog ../${PROJECT_NAME}.v
read_xdc ../${PROJECT_NAME}.xdc
# so xpm scoped constraints get applied
auto_detect_xpm
synth_design -top ${PROJECT_NAME}_top -part $FPGA_PART -directive PerformanceOptimized
opt_design -directive Explore
if {$DEBUG} { write_checkpoint -force ${PROJECT_NAME}.synth.dcp }
place_design -directive ExtraTimingOpt
phys_opt_design -directive AggressiveExplore
if {$DEBUG} { write_checkpoint -force ${PROJECT_NAME}.place.dcp }
route_design -directive Explore
phys_opt_design -directive AggressiveExplore
if {$DEBUG} { write_checkpoint -force ${PROJECT_NAME}.route.dcp }
if {$DEBUG} { report_utilization -hierarchical -file ${PROJECT_NAME}.utilization.rpt }
report_timing_summary -file ${PROJECT_NAME}.timing.rpt
write_bitstream -force ${PROJECT_NAME}.bit
set WNS [get_property SLACK [get_timing_paths -max_paths 1 -nworst 1 -setup]]
puts "WNS=$WNS"