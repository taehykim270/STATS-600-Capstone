# Departure design (Step 7). Source after R/penalized.R.

lag_names <- paste0("lag", 0:14)

# Seasonal curve (5 coefficients) of each target airport and temperature type,
# fitted on each fold's training days ("2005", ...) and on all days ("all")
types <- c(Max = "Max.TemperatureF", Mean = "Mean.TemperatureF", Min = "Min.TemperatureF")
raw_local <- lapply(types, \(v) wide_matrix(v)[, target_airports])
curve <- function(raw, use) apply(raw, 2, \(y) { ok <- use & !is.na(y); qr.coef(qr(season_x[ok, ]), y[ok]) })
normals <- lapply(setNames(cv_years, cv_years), \(yr) lapply(raw_local, curve, use = is_training_day(all_dates, yr)))
normals$all <- lapply(raw_local, curve, use = rep(TRUE, length(all_dates)))

season_at <- function(d) {
  doy <- as.integer(format(d, "%j"))
  cbind(1, sin(omega * doy), cos(omega * doy), sin(2 * omega * doy), cos(2 * omega * doy))
}

# Inputs and target offset (the normal on the target day) for one model and one curve b
departure_inputs <- function(g, X, b) {
  for (k in 0:14) X[, lag_names[k + 1]] <- X[, lag_names[k + 1]] - drop(season_at(g$origin - k) %*% b)
  list(X = X[, !colnames(X) %in% season_cols], normal = drop(season_at(g$origin + g$lead) %*% b))
}
