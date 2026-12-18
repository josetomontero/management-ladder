#!/bin/bash
# Runs all 08 scripts for one series: ./run_08_all.sh FAOmar|SAU
export SRC=$1; cd "$(dirname "$0")"
for s in 2_3 4 5 6 7_Sx 8 supp; do Rscript 08_fig_original_$s.R > ../results/log_08_${s}_$SRC.txt 2>&1 || echo "FAILED $s $SRC"; done
echo "finished $SRC"
