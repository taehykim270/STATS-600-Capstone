# Step 7 check: fit every input's seasonal curve inside each fold.
# Steps 3-5 compute the input departures (local weather, other airports) from curves fitted
# on all ten years. Here each held-out year gets curves fitted on its training days only,
# and the final model (Step 5, same lambda) is refitted.
# Needs results/step3.rds, step5.rds and step5_forecasts.rds.  Saves results/step7_inputs.rds.
source("R/common.R")
source("R/spatial.R")

s5 <- readRDS("results/step5.rds")
best_method <- s5$best_method
model_rows <- build_model_rows()
base_rows  <- build_step3_rows(model_rows, build_daily_weather())$rows
source("R/penalized.R")                       # model_keys, train_sets, penalized_data(), ...
lams <- lambda_grid[seq_len(s5$chosen[best_method])]

# One fold: the 225 models, trained and tested with this fold's inputs
fit_fold <- function(i, yr) {
  d  <- penalized_data(i)
  g  <- d$g
  X  <- d$X
  y  <- g$actual
  pf <- as.numeric(!colnames(X) %in% season_cols)
  train <- g$origin %in% train_sets[[as.character(yr)]]
  test  <- g$year == yr
  used  <- apply(X[train, ], 2, sd) > 0
  mu <- mean(y[train]); s <- sd(y[train])
  fit <- glmnet(X[train, used], (y[train] - mu) / s, alpha = alphas[[best_method]],
                lambda = lams, penalty.factor = pf[used], standardize = TRUE)
  mutate(select(g[test, ], origin, airport, target, lead, year, month, day15, actual),
         pred = mu + s * predict(fit, X[test, used, drop = FALSE])[, length(lams)])
}

forecasts <- bind_rows(lapply(cv_years, \(yr) {
  use <- is_training_day(all_dates, yr)
  # Rebuild the inputs with this fold's curves (penalized_data() reads these globals)
  base_rows <<- build_step3_rows(model_rows, build_daily_weather(all_dates[use]))$rows
  dt <- departures(raw_temp, use)
  dp <- departures(raw_press, use)
  chg_temp  <<- fill_zero(day_change(dt));  dep_temp  <<- fill_zero(dt)
  chg_press <<- fill_zero(day_change(dp));  dep_press <<- fill_zero(dp)
  invisible(gc())
  out <- bind_rows(mclapply(seq_len(nrow(model_keys)), fit_fold, yr = yr, mc.cores = n_cores))
  cat("fold", yr, "done\n")
  out
}))

key     <- \(d) paste(d$origin, d$airport, d$target, d$lead)
current <- readRDS("results/step5_forecasts.rds")
stopifnot(nrow(forecasts) == nrow(current), setequal(key(forecasts), key(current)))
cells <- make_cells(bind_rows(mutate(current, method = "Current model"),
                              mutate(forecasts, method = "Input curves per fold")))

check <- bind_rows(lapply(c(0, 1:5), \(h) {
  cl <- if (h == 0) cells else filter(cells, lead == h)
  bind_cols(tibble(lead = if (h == 0) "All" else as.character(h)),
            compare(cl, "Current model", "Input curves per fold"))
}))
m <- match(key(current), key(forecasts))
saveRDS(list(cells = cells, check = check,
             max_change = max(abs(current$pred - forecasts$pred[m])),
             mean_change = mean(abs(current$pred - forecasts$pred[m]))),
        "results/step7_inputs.rds")
print(score(cells))
print(check)
cat("Step 7 (input curves) done\n")
