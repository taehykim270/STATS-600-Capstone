# Step 6: final checks, and the final model for predict.R.
# Needs results/step3.rds, step4.rds, step5.rds and step5_forecasts.rds.
# Saves results/step6.rds and final_models.rds.
source("R/common.R")
source("R/spatial.R")

s4 <- readRDS("results/step4.rds")
s5 <- readRDS("results/step5.rds")
stopifnot(s5$step5_final != "Step 4 model")     # predict.R is written for the penalized models
best_method <- s5$best_method

base_rows <- build_step3_rows(build_model_rows(), build_daily_weather())$rows
source("R/penalized.R")

# ---------------------------------------------------------------------------
# Forward and backward checks
# ---------------------------------------------------------------------------

scheme_years <- list(Forward = 2010:2014, Backward = 2005:2009)
scheme_keep  <- list(Forward = \(d, yr) year_of(d) < yr, Backward = \(d, yr) year_of(d) > yr)

scheme_train <- lapply(names(scheme_years), \(s) setNames(lapply(scheme_years[[s]], \(yr) {
  train <- training_origins(yr)
  train[scheme_keep[[s]](train, yr)]
}), scheme_years[[s]])) |> setNames(names(scheme_years))

scheme_cells <- list()

# Step 4 model (national components refitted on each fold's training days)
step4_rows <- base_rows |> left_join(build_spatial(), by = c("origin", "airport"))
s4_formula <- add_terms(add_terms(season_formulas$M4, local_cols), s4$step4_terms)
for (s in names(scheme_years)) {
  extra <- NULL
  if (s4$uses_pcs) {
    pcs <- setNames(lapply(scheme_years[[s]], \(yr) {
      national_components(is_training_day(all_dates, yr) & scheme_keep[[s]](all_dates, yr))[, pc_names(s4$n_J), drop = FALSE]
    }), scheme_years[[s]])
    extra <- \(yr) pcs[[as.character(yr)]]
  }
  scheme_cells[[s]] <- make_cells(run_cv_ols(s4_formula, "Step 4 model", step4_rows, daily_extra = extra,
                                             years = scheme_years[[s]],
                                             train_fun = \(yr) scheme_train[[s]][[as.character(yr)]]))
}
rm(step4_rows); invisible(gc())

# Best penalized model, with lambda fixed at the Step 5 choice
best_lambdas <- lambda_grid[seq_len(s5$chosen[best_method])]
for (s in names(scheme_years)) {
  fits_s <- mclapply(seq_len(nrow(model_keys)), fit_penalized,
                     years = scheme_years[[s]], sets = scheme_train[[s]],
                     methods = alphas[best_method], lambdas = best_lambdas, mc.cores = n_cores)
  pen_s <- bind_rows(lapply(fits_s, \(f) mutate(f$rows, pred = f$preds[[1]][, length(best_lambdas)]))) |>
    filter(year %in% scheme_years[[s]]) |>
    mutate(method = best_method)
  scheme_cells[[s]] <- bind_rows(scheme_cells[[s]], make_cells(pen_s))
}
rm(fits_s, pen_s); invisible(gc())

# ---------------------------------------------------------------------------
# Two extra checks on the final model's forecasts
# ---------------------------------------------------------------------------

final_fc <- readRDS("results/step5_forecasts.rds")
triplets <- final_fc |>
  select(origin, airport, lead, year, month, day15, target, actual, pred) |>
  pivot_wider(names_from = target, values_from = c(actual, pred)) |>
  filter(if_all(starts_with("pred_"), \(x) !is.na(x)), if_all(starts_with("actual_"), \(x) !is.na(x)))

# 1. Order: move out-of-order triplets to the closest ordered values (isotonic regression)
out_of_order <- with(triplets, !(pred_Min <= pred_Mean & pred_Mean <= pred_Max))
pred_cols <- c("pred_Min", "pred_Mean", "pred_Max")
m <- as.matrix(triplets[, pred_cols])
if (any(out_of_order)) m[out_of_order, ] <- t(apply(m[out_of_order, , drop = FALSE], 1, \(z) isoreg(z)$yf))
fixed <- triplets
fixed[, pred_cols] <- as.data.frame(m)

to_long <- function(d, name) {
  d |>
    pivot_longer(c(starts_with("actual_"), starts_with("pred_")),
                 names_to = c(".value", "target"), names_sep = "_") |>
    mutate(method = name)
}
order_check <- compare(make_cells(bind_rows(to_long(triplets, "As forecast"), to_long(fixed, "Order fixed"))),
                       "As forecast", "Order fixed")

# 2. Mean from max and min
mean_rows <- triplets |>
  transmute(origin, airport, lead, year, month, day15, target = "Mean", actual = actual_Mean,
            Direct = pred_Mean, `From max and min` = (pred_Max + pred_Min) / 2) |>
  pivot_longer(c(Direct, `From max and min`), names_to = "method", values_to = "pred")
mean_check <- compare(make_cells(mean_rows), "Direct", "From max and min")

use_order_fix          <- order_check$decision == "keep new terms"
use_mean_from_extremes <- mean_check$decision == "keep new terms"

# ---------------------------------------------------------------------------
# Final model on all ten years, saved for predict.R
# ---------------------------------------------------------------------------

final_fits <- mclapply(seq_len(nrow(model_keys)), \(i) {
  d  <- penalized_data(i)
  X  <- d$X
  y  <- d$g$actual
  used <- apply(X, 2, sd) > 0
  pf   <- as.numeric(!colnames(X) %in% season_cols)
  mu <- mean(y); s <- sd(y)
  fit <- glmnet(X[, used], (y - mu) / s, alpha = alphas[[best_method]], lambda = best_lambdas,
                penalty.factor = pf[used], standardize = TRUE)
  b <- as.matrix(coef(fit))[, length(best_lambdas)]
  list(airport = model_keys$airport[i], target = model_keys$target[i], lead = model_keys$lead[i],
       mu = mu, s = s, coef = b[b != 0 | names(b) == "(Intercept)"])
}, mc.cores = n_cores)

# Seasonal curves (5 coefficients per airport) used to compute departures
normal_coefs <- function(raw) {
  out <- sapply(seq_len(ncol(raw)), \(j) {
    ok <- !is.na(raw[, j])
    if (sum(ok) < 10) rep(NA_real_, ncol(season_x)) else qr.coef(qr(season_x[ok, ]), raw[ok, j])
  })
  colnames(out) <- colnames(raw)
  out
}
wc <- weather_clean |>
  mutate(wind_u = Mean.Wind.SpeedMPH * sin(WindDirDegrees * pi / 180),
         wind_v = Mean.Wind.SpeedMPH * cos(WindDirDegrees * pi / 180))
local_sources <- c(t_Max = "Max.TemperatureF", t_Mean = "Mean.TemperatureF", t_Min = "Min.TemperatureF",
                   pressure = "Mean.Sea.Level.PressureIn", dew_point = "Mean.DewPointF",
                   humidity = "Mean.Humidity", wind_u = "wind_u", wind_v = "wind_v",
                   cloud = "CloudCover", visibility = "Mean.VisibilityMiles", precip = "PrecipitationIn")

saveRDS(list(
  models          = final_fits,
  method          = best_method,
  lambda          = lambda_grid[s5$chosen[best_method]],
  normals_local   = lapply(local_sources, \(v) normal_coefs(wide_matrix(v, wc)[, airports])),
  normals_temp    = normal_coefs(raw_temp),
  normals_press   = normal_coefs(raw_press),
  airports        = airports,
  has_press       = has_press,
  target_airports = target_airports,
  omega           = omega,
  use_order_fix          = use_order_fix,
  use_mean_from_extremes = use_mean_from_extremes
), "final_models.rds")

saveRDS(list(scheme_cells = scheme_cells, scheme_years = scheme_years,
             order_check = order_check, mean_check = mean_check,
             n_out_of_order = sum(out_of_order), n_triplets = nrow(triplets),
             use_order_fix = use_order_fix, use_mean_from_extremes = use_mean_from_extremes,
             n_final = length(final_fits),
             mean_kept = mean(sapply(final_fits, \(f) length(f$coef) - 1))),
        "results/step6.rds")
cat("Step 6 done\n")
