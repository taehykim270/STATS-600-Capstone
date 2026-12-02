# Forecasting Airport Temperatures (STATS 600 Capstone)

We forecast the daily Max, Mean and Min temperature on days 16-20 of each month at 15 US airports, using days 1-15. The data are daily weather records for 98 airports, 2005-2014. Forecasts are scored by mean squared error (MSE).

**Expected validation MSE: about 35.1** (leave-one-year-out cross-validation).

## Make the forecasts

```sh
Rscript predict.R validation.rda forecasts.csv
```

## Important files

| File | What it is |
|------|------------|
| `predict.R` | Cleans new data and writes the 2,700 forecasts |
| `final_models.rds` | The final model, used by `predict.R` |
| `preprocess.qmd` | Cleans `weather.rda` (raw data) into `data.rda` |
| `R/` | One script per step of the model selection |
| `slides.qmd` | Slides that explain the whole analysis |
| `archive/` | Each team member's original work |
