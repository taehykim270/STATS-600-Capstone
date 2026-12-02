# Step 7 check: more weather fields from other airports (Rumi's design).
#   Lead 1:    moisture, pressure/wind, sky, rain/events (27 fields), airports within 1,500 km
#   Lead 2:    moisture, pressure/wind, sky (17 fields), airports within 3,000 km
#   Leads 3-4: moisture, pressure/wind (13 fields), all airports
#   Lead 5:    moisture, pressure/wind, sky (17 fields), all airports
# Each field enters as its departure from normal on the start day and its 1-day change
# (missing = 0, as in Step 4). At leads 3-5 the target airport enters without the change.
# Added to the final model's inputs. Two separate decisions, each with its own lambda and
# our 2-SE rule: leads 1-2 and leads 3-5.
# "trace_seen" (trace of rain seen so far this year) counts days 1-15 of each month only,
# because the validation data has only those days.
# Needs results/step3.rds, step5.rds, step5_forecasts.rds and final_models.rds (from step6.R).
# Saves results/step7_weather.rds and results/step7_weather_forecasts.rds;
# refits the models of each winning group on all years and updates final_models.rds.
source("R/common.R")
source("R/spatial.R")

s5 <- readRDS("results/step5.rds")
best_method <- s5$best_method
base_rows <- build_step3_rows(build_model_rows(), build_daily_weather())$rows
invisible(gc())
source("R/penalized.R")
lams <- lambda_grid[1:16]          # as in step6_older.R: smaller lambdas are slow and worse

fields <- list(
  moisture = c("Max.DewPointF", "Mean.DewPointF", "Min.DewPointF", "Max.Humidity", "Mean.Humidity", "Min.Humidity"),
  dynamics = c("Max.Sea.Level.PressureIn", "Min.Sea.Level.PressureIn", "Max.Wind.SpeedMPH",
               "Mean.Wind.SpeedMPH", "Max.Gust.SpeedMPH", "wind_sin", "wind_cos"),
  sky      = c("Max.VisibilityMiles", "Mean.VisibilityMiles", "Min.VisibilityMiles", "CloudCover"),
  wet      = c("PrecipitationIn", "Precipitation", "trace_seen", "ev_none", "ev_rain", "ev_snow",
               "ev_fog", "ev_thunder", "ev_hail", "ev_tornado"))
design <- list(
  `1` = list(groups = c("moisture", "dynamics", "sky", "wet"), radius = 1500, target_change = TRUE),
  `2` = list(groups = c("moisture", "dynamics", "sky"),        radius = 3000, target_change = TRUE),
  `3` = list(groups = c("moisture", "dynamics"),               radius = Inf,  target_change = FALSE),
  `4` = list(groups = c("moisture", "dynamics"),               radius = Inf,  target_change = FALSE),
  `5` = list(groups = c("moisture", "dynamics", "sky"),        radius = Inf,  target_change = FALSE))
groups <- list(`Leads 1-2` = 1:2, `Leads 3-5` = 3:5)

# Daily departures and 1-day changes of every field at all 98 airports (date x airport)
wc <- weather_clean |>
  arrange(airport, date) |>
  mutate(wind_sin = sin(WindDirDegrees * pi / 180), wind_cos = cos(WindDirDegrees * pi / 180),
         across(c(Precipitation, starts_with("ev_")), as.numeric),
         trace = as.numeric((Precipitation == 1 & PrecipitationIn == 0) %in% TRUE &
                              as.integer(format(date, "%d")) <= 15),
         year = year_of(date)) |>
  group_by(airport, year) |>
  mutate(trace_seen = cummax(trace)) |>
  ungroup()
lev <- chg <- normals_w <- list()
for (f in unlist(fields)) {
  raw <- wide_matrix(f, wc)[, airports]
  normals_w[[f]] <- sapply(airports, \(a) {                # seasonal curve, as in departures()
    ok <- !is.na(raw[, a])
    if (any(ok)) qr.coef(qr(season_x[ok, ]), raw[ok, a]) else rep(NA_real_, ncol(season_x))
  })
  dm <- departures(raw)
  chg[[f]] <- fill_zero(day_change(dm))
  lev[[f]] <- fill_zero(dm)
}
rm(wc); invisible(gc())

weather_inputs <- function(g, a, lead) {
  dz  <- design[[as.character(lead)]]
  i   <- match(a, airports)
  ext <- setdiff(seq_along(airports), i)
  ext <- ext[distance_km(i, ext) <= dz$radius]
  day <- match(g$origin, all_dates)
  fs  <- unlist(fields[dz$groups])
  X <- do.call(cbind, lapply(fs, \(f) {
    m <- cbind(lev[[f]][day, c(i, ext), drop = FALSE], chg[[f]][day, if (dz$target_change) c(i, ext) else ext, drop = FALSE])
    colnames(m) <- c(paste0("w_", f, "_", airports[c(i, ext)]),
                     paste0("wc_", f, "_", airports[if (dz$target_change) c(i, ext) else ext]))
    m
  }))
  X
}

fit_weather <- function(i) {
  d  <- penalized_data(i)
  g  <- d$g
  X  <- cbind(d$X, weather_inputs(g, model_keys$airport[i], model_keys$lead[i]))
  y  <- g$actual
  pf <- as.numeric(!colnames(X) %in% season_cols)
  P  <- matrix(NA_real_, nrow(g), length(lams))
  for (yr in cv_years) {
    train <- g$origin %in% train_sets[[as.character(yr)]]
    test  <- g$year == yr
    used  <- apply(X[train, ], 2, sd) > 0
    mu <- mean(y[train]); s <- sd(y[train])
    fit <- glmnet(X[train, used], (y[train] - mu) / s, alpha = alphas[[best_method]],
                  lambda = lams, penalty.factor = pf[used], standardize = TRUE)
    P[test, ] <- mu + s * predict(fit, X[test, used, drop = FALSE])
  }
  list(rows = select(g, origin, airport, target, lead, year, month, day15, actual), pred = P,
       n_inputs = ncol(X))
}

fits <- mclapply(seq_len(nrow(model_keys)), fit_weather, mc.cores = n_cores)
rows <- bind_rows(lapply(fits, `[[`, "rows"))
P    <- do.call(rbind, lapply(fits, `[[`, "pred"))
n_inputs <- tibble(lead = model_keys$lead, n = sapply(fits, `[[`, "n_inputs"))
rm(fits); invisible(gc())

# Lambda for each group of leads, with our rule
chosen <- c(); paths <- list()
new_fc <- mutate(rows, pred = NA_real_)
for (gname in names(groups)) {
  k <- rows$lead %in% groups[[gname]]
  Y <- apply(P[k, ], 2, \(p) yearly_mse(rows$actual[k], p, rows$year[k]))
  pooled <- colMeans((rows$actual[k] - P[k, ])^2)
  chosen[gname] <- choose_lambda(Y, pooled)
  paths[[gname]] <- tibble(group = gname, lambda = lams, mse = pooled)
  new_fc$pred[k] <- P[k, chosen[gname]]
}
rm(P); invisible(gc())

# Compare with the current model on the same forecasts, for each group of leads
current <- readRDS("results/step5_forecasts.rds")
key <- \(d) paste(d$origin, d$airport, d$target, d$lead)
new_fc <- new_fc[match(key(current), key(new_fc)), ]
stopifnot(!anyNA(new_fc$pred))
cells_all <- make_cells(bind_rows(mutate(current, method = "Current model"),
                                  mutate(new_fc, method = "More weather")))
check <- bind_rows(lapply(names(groups), \(gname) {
  bind_rows(lapply(c(0, groups[[gname]]), \(h) {
    cl <- filter(cells_all, lead %in% (if (h == 0) groups[[gname]] else h))
    bind_cols(tibble(group = gname, lead = if (h == 0) "All in group" else as.character(h)),
              compare(cl, "Current model", "More weather"))
  }))
}))
use_weather <- sapply(names(groups), \(gname)
  check$decision[check$group == gname & check$lead == "All in group"] == "keep new terms")

# Final model: the new inputs for the winning groups only
final_fc <- current
win <- current$lead %in% unlist(groups[use_weather])
final_fc$pred[win] <- new_fc$pred[win]
cells <- bind_rows(cells_all, make_cells(mutate(final_fc, method = "Final model")))

mean_kept <- c()
if (any(use_weather)) {
  refit <- which(model_keys$lead %in% unlist(groups[use_weather]))
  group_of <- \(h) names(groups)[sapply(groups, \(l) h %in% l)]
  final_fits <- mclapply(refit, \(i) {
    d  <- penalized_data(i)
    X  <- cbind(d$X, weather_inputs(d$g, model_keys$airport[i], model_keys$lead[i]))
    y  <- d$g$actual
    used <- apply(X, 2, sd) > 0
    pf   <- as.numeric(!colnames(X) %in% season_cols)
    mu <- mean(y); s <- sd(y)
    final_lams <- lams[seq_len(chosen[group_of(model_keys$lead[i])])]
    fit <- glmnet(X[, used], (y - mu) / s, alpha = alphas[[best_method]], lambda = final_lams,
                  penalty.factor = pf[used], standardize = TRUE)
    b <- as.matrix(coef(fit))[, length(final_lams)]
    list(airport = model_keys$airport[i], target = model_keys$target[i], lead = model_keys$lead[i],
         mu = mu, s = s, coef = b[b != 0 | names(b) == "(Intercept)"])
  }, mc.cores = n_cores)
  kept <- sapply(final_fits, \(f) length(f$coef) - 1)
  mean_kept <- tapply(kept, sapply(final_fits, \(f) group_of(f$lead)), mean)

  final <- readRDS("final_models.rds")
  slot  <- match(paste(model_keys$airport[refit], model_keys$target[refit], model_keys$lead[refit]),
                 sapply(final$models, \(m) paste(m$airport, m$target, m$lead)))
  stopifnot(!anyNA(slot))
  if (is.null(final$models_step5)) final$models_step5 <- final$models     # kept for averaging (step7_average.R)
  final$models[slot] <- final_fits
  final$weather <- list(fields = unlist(fields), normals = normals_w,
                        lambda = setNames(lams[chosen], names(groups))[use_weather])
  saveRDS(final, "final_models.rds")
}

saveRDS(new_fc, "results/step7_weather_forecasts.rds")
saveRDS(list(cells = cells, check = check, use_weather = use_weather, groups = groups,
             lambda_path = bind_rows(paths), chosen_lambda = setNames(lams[chosen], names(groups)),
             current_lambda = lambda_grid[s5$chosen[best_method]],
             n_inputs = n_inputs, mean_kept = mean_kept, design = design, fields = fields),
        "results/step7_weather.rds")
print(score(cells, lead), n = 20)
print(check)
print(setNames(lams[chosen], names(groups)))
print(use_weather)
cat("Step 7 (more weather) done\n")
