# Step 1: baseline regression on the last 15 days.  Saves results/step1.rds.
source("R/common.R")

model_rows <- build_model_rows()

# Two simple rules (nothing is fitted)
rules <- model_rows |>
  mutate(Persistence   = lag0,
         `15-day mean` = rowMeans(across(all_of(lag_cols)))) |>
  pivot_longer(c(Persistence, `15-day mean`), names_to = "method", values_to = "pred")

# Baseline regression, and the same with an intercept for each airport
baseline    <- run_cv(lm_forecaster(mlr_formula, "Baseline regression", model_rows))
baseline_ap <- run_cv(lm_forecaster(update(mlr_formula, . ~ . + airport),
                                    "Baseline + airport intercepts", model_rows))
cells <- make_cells(bind_rows(rules, baseline, baseline_ap))

# Weights of the regression for the daily mean, fitted on all ten years
fit_mean <- model_rows |>
  filter(target == "Mean") |>
  group_by(lead) |>
  group_modify(\(d, key) {
    fit <- lm(mlr_formula, data = d)
    tibble(term = names(coef(fit)), estimate = unname(coef(fit)))
  }) |>
  ungroup()

# Residuals (daily mean, lead 3, all ten years) at four example airports
lead3 <- filter(model_rows, target == "Mean", lead == 3, !is.na(actual))
lead3$residual <- residuals(lm(mlr_formula, data = lead3))
resid <- lead3 |>
  filter(airport %in% c("DLH", "DEN", "SFO", "EYW")) |>
  select(airport, day_of_year, residual)

# Numbers about the scoring set and the 30-day gap
train_2010 <- training_origins(2010)
setup <- list(
  start_days_per_year = round(nrow(origins) / 10),
  start_days_day15    = sum(origins$day15),
  forecasts_all       = nrow(truth),
  forecasts_day15     = sum(truth$day15),
  missing_targets     = sum(is.na(truth$actual)),
  train_2010_n        = length(train_2010),
  train_2010_before   = max(train_2010[train_2010 < as.Date("2010-01-01")]),
  train_2010_after    = min(train_2010[train_2010 > as.Date("2010-12-31")]),
  windows_missing     = sum(!complete.cases(inputs[lag_cols])),
  windows_total       = nrow(inputs)
)

saveRDS(list(cells = cells, fit_mean = fit_mean, resid = resid, setup = setup),
        "results/step1.rds")
cat("Step 1 done\n")
