# Step 2: seasonality.  Needs results/step1.rds.  Saves results/step2.rds.
source("R/common.R")

model_rows <- build_model_rows()

comparisons <- tibble(
  simpler  = c("M0", "M1", "M1", "M3"),
  new      = c("M1", "M2", "M3", "M4"),
  question = c("Is there a seasonal cycle?",
               "Is the shared cycle asymmetric?",
               "Does the cycle differ by airport?",
               "Is each airport's cycle asymmetric?")
)

# Robust Wald tests (standard errors clustered by calendar month), one per temperature type and lead
wald_tests <- model_rows |>
  filter(!is.na(actual)) |>
  group_split(target, lead) |>
  lapply(\(d) {
    fits <- lapply(season_formulas, lm, data = d)
    bind_rows(lapply(seq_len(nrow(comparisons)), \(i) {
      small <- fits[[comparisons$simpler[i]]]
      big   <- fits[[comparisons$new[i]]]
      w <- waldtest(small, big, vcov = vcovCL(big, cluster = d$month_cluster), test = "F")
      tibble(new = comparisons$new[i], df = w$Df[2], F = w$F[2], p = w$`Pr(>F)`[2])
    }))
  }) |>
  bind_rows()

# Cross-validation (M0 is the Step 1 baseline)
cells <- bind_rows(
  readRDS("results/step1.rds")$cells |> filter(method == "Baseline regression") |> mutate(method = "M0"),
  lapply(c("M1", "M2", "M3", "M4"), \(m) make_cells(run_cv(lm_forecaster(season_formulas[[m]], m, model_rows))))
)

results <- comparisons |>
  left_join(wald_tests |> group_by(new) |> summarize(df = first(df), F_min = min(F), p_max = max(p)),
            by = "new") |>
  bind_cols(bind_rows(lapply(seq_len(nrow(comparisons)), \(i) {
    compare(cells, comparisons$simpler[i], comparisons$new[i])
  })))

# Residuals of M0 and M4 (daily mean, lead 3, all ten years) at four example airports
lead3 <- filter(model_rows, target == "Mean", lead == 3, !is.na(actual))
lead3$M0 <- residuals(lm(season_formulas$M0, data = lead3))
lead3$M4 <- residuals(lm(season_formulas$M4, data = lead3))
resid <- lead3 |>
  filter(airport %in% c("DLH", "DEN", "SFO", "EYW")) |>
  select(airport, day_of_year, M0, M4)

saveRDS(list(cells = cells, results = results, resid = resid), "results/step2.rds")
cat("Step 2 done\n")
