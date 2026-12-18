#!/bin/bash
cd "$(dirname "$0")"; for S in FAOmar SAU; do SRC=$S Rscript 08_fig_original_supp.R > ../results/log_08_supp_$S.txt 2>&1 || echo "FAILED supp $S"; done; echo done
