#!/bin/sh
# Rebuild everything, in order (run from the top folder). Takes about 1 hour.
# Each script runs in a fresh R session and saves its results, so you can also run them one at a time.
# Fewer cores = less memory:  ANALYSIS_CORES=2 sh run_all.sh
set -e

# Quarto: use the one on the PATH, or the one that comes with RStudio
QUARTO=$(command -v quarto || echo /Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto)
export PATH="/Library/TeX/texbin:$PATH"      # LaTeX, for the slides

echo "== preprocess: started $(date +%H:%M)"
"$QUARTO" render preprocess.qmd --quiet       # writes data.rda

for step in step1 step2 step3 step4 step5 step6 step6_older \
            step7 step7_inputs step7_weather step7_average step7_missing; do
  echo "== $step: started $(date +%H:%M)"
  Rscript "R/$step.R"
done

echo "== figures and slides: started $(date +%H:%M)"
Rscript R/figures.R
"$QUARTO" render slides.qmd --quiet

echo "== all done $(date +%H:%M)"
