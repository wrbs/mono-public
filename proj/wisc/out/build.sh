#!/bin/bash

cd "$(dirname "$0")"

mkdir -p _out/log _out/bits
cd _out
start=$(date +%Y%m%d-%H%M%S)
vivado -mode batch -source ../build.tcl
shopt -s nullglob
mv *.backup.jou log
mv *.backup.log log
shopt -u nullglob

# keep every bitstream, named by build start time and WNS (only if this run wrote one)
if [ wisc.bit -nt ../wisc.v ]; then
  wns=$(grep -m1 '^WNS=' vivado.log | cut -d= -f2)
  cp wisc.bit "bits/wisc_${start}_wns${wns:-unknown}.bit"
  echo "saved bits/wisc_${start}_wns${wns:-unknown}.bit"
fi
