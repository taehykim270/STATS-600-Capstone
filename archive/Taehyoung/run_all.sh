#!/bin/sh
# Run every step in order, each in a fresh R session (run from the Taehyoung folder).
# Each script saves its results in results/, so you can also run them one at a time.
# Fewer cores = less memory:  ANALYSIS_CORES=2 sh run_all.sh
set -e
for step in step1 step2 step3 step4 step5 step6 step6_older step7 step7_inputs step7_weather step7_average step7_missing; do
  echo "== $step: started $(date +%H:%M)"
  Rscript "R/$step.R"
done
echo "== all done $(date +%H:%M). Now render analysis.qmd."
