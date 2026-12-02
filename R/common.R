# Shared setup for the step scripts. Run the scripts from the top folder of the project.

suppressMessages({
  library(dplyr)
  library(tidyr)
  library(sandwich)  # robust standard errors
  library(lmtest)    # Wald tests
  library(glmnet)    # ridge, Lasso and elastic net
  library(parallel)  # fitting many models at once
})
source("R/helpers.R")
dir.create("results", showWarnings = FALSE)

# Cores used to fit many models at once. More cores = faster, but more memory.
# Change with, for example: ANALYSIS_CORES=2 Rscript R/step5.R
n_cores <- if (.Platform$OS.type == "windows") 1L else as.integer(Sys.getenv("ANALYSIS_CORES", "3"))

load("data.rda")

target_airports <- c("ABQ", "ATL", "BOS", "DEN", "DFW", "DLH", "DTW", "EYW",
                     "IAD", "LAN", "LAX", "SEA", "SFO", "SLC", "TVC")
cv_years <- 2005:2014
gap_days <- 30
omega    <- 2 * pi / 365.25
year_of  <- function(d) as.integer(format(d, "%Y"))
all_dates <- sort(unique(weather_clean$date))

# ---------------------------------------------------------------------------
# Step 0: the scoring set
# ---------------------------------------------------------------------------

# Daily temperature at the 15 target airports, one row per airport, type and day
temps <- weather_clean |>
  filter(airport %in% target_airports) |>
  select(date, airport, Max = Max.TemperatureF, Mean = Mean.TemperatureF, Min = Min.TemperatureF) |>
  pivot_longer(c(Max, Mean, Min), names_to = "target", values_to = "temp") |>
  arrange(airport, target, date)

# Start days: the whole window (14 days before to 5 days after) stays inside one year
origins <- tibble(origin = all_dates) |>
  filter(year_of(origin - 14) == year_of(origin + 5)) |>
  mutate(year  = year_of(origin),
         month = as.integer(format(origin, "%m")),
         day15 = format(origin, "%d") == "15")

# Known at the start day: lag0 = start day, ..., lag14 = 14 days before.
# The dates have no gaps, so a row shift is a day shift.
inputs <- temps |> group_by(airport, target)
for (k in 0:14) inputs <- inputs |> mutate("lag{k}" := lag(temp, k))
inputs <- inputs |>
  ungroup() |>
  select(-temp) |>
  rename(origin = date) |>
  semi_join(origins, by = "origin")

# To be forecast: the temperature 1 to 5 days after the start day
truth <- bind_rows(lapply(1:5, function(h) {
  temps |>
    group_by(airport, target) |>
    mutate(actual = lead(temp, h)) |>
    ungroup() |>
    transmute(origin = date, airport, target, lead = h, actual)
})) |>
  inner_join(origins, by = "origin")

# Leave one year out, with a 30-day gap on each side of the held-out year
is_training_day <- function(dates, test_year, gap = gap_days) {
  gap_start <- as.Date(sprintf("%d-01-01", test_year)) - gap
  gap_end   <- as.Date(sprintf("%d-12-31", test_year)) + gap
  dates < gap_start | dates > gap_end
}
training_origins <- function(test_year) {
  origins |>
    filter(is_training_day(origin - 14, test_year), is_training_day(origin + 5, test_year)) |>
    pull(origin)
}

# Run a method through all ten folds. forecast_year(train, test) returns forecasts.
run_cv <- function(forecast_year) {
  bind_rows(lapply(cv_years, function(y) {
    forecast_year(train = training_origins(y), test = origins$origin[origins$year == y])
  }))
}

# ---------------------------------------------------------------------------
# Steps 1-2: model rows, baseline and seasonal formulas
# ---------------------------------------------------------------------------

lag_cols <- paste0("lag", 0:14)

# One row per forecast, with its 15 inputs (dropped if any input day is missing)
# and the seasonal terms of the target day
build_model_rows <- function() {
  truth |>
    inner_join(inputs, by = c("origin", "airport", "target")) |>
    filter(if_all(all_of(lag_cols), \(x) !is.na(x))) |>
    mutate(day_of_year   = as.integer(format(origin + lead, "%j")),
           sin1 = sin(omega * day_of_year),     cos1 = cos(omega * day_of_year),
           sin2 = sin(2 * omega * day_of_year), cos2 = cos(2 * omega * day_of_year),
           month_cluster = format(origin, "%Y-%m"))
}

# One OLS model per temperature type and lead, for run_cv()
lm_forecaster <- function(formula, name, data) {
  function(train, test) {
    train_rows <- filter(data, origin %in% train)
    test_rows  <- filter(data, origin %in% test)
    bind_rows(lapply(split(test_rows, list(test_rows$target, test_rows$lead)), function(te) {
      tr  <- filter(train_rows, target == te$target[1], lead == te$lead[1])
      fit <- lm(formula, data = tr)
      te |>
        transmute(origin, airport, target, lead, year, month, day15, actual,
                  pred = predict(fit, newdata = te), method = name)
    }))
  }
}

mlr_formula <- reformulate(lag_cols, response = "actual")
season_formulas <- list(
  M0 = mlr_formula,
  M1 = update(mlr_formula, . ~ . + sin1 + cos1),
  M2 = update(mlr_formula, . ~ . + sin1 + cos1 + sin2 + cos2),
  M3 = update(mlr_formula, . ~ . + sin1 + cos1 + airport + airport:(sin1 + cos1)),
  M4 = update(mlr_formula, . ~ . + sin1 + cos1 + sin2 + cos2 +
                airport + airport:(sin1 + cos1 + sin2 + cos2))
)

add_terms <- function(formula, new_terms) {
  update(formula, reformulate(c(".", new_terms), response = "."))
}

# The same OLS fit as lm(), computed with the normal equations: X'X and X'y are
# computed once per temperature type and lead, and each fold subtracts its
# held-out year and gap. Exactly collinear columns are dropped, as lm() does.
#   daily_extra: function of the held-out year returning columns with one row per
#                date that change from fold to fold (national components, Step 4)
#   years, train_fun: which years are held out and which start days each trains on (Step 6)
run_cv_ols <- function(formula, name, data, daily_extra = NULL,
                       years = cv_years, train_fun = training_origins) {
  rhs <- delete.response(terms(formula))
  bind_rows(lapply(split(data, list(data$target, data$lead), drop = TRUE), \(g) {
    g   <- filter(g, !is.na(actual))
    y   <- g$actual
    X   <- model.matrix(rhs, g)
    qx  <- qr(X)
    X   <- X[, sort(qx$pivot[seq_len(qx$rank)]), drop = FALSE]
    XtX <- crossprod(X)
    Xty <- crossprod(X, y)
    bind_rows(lapply(years, \(yr) {
      out  <- !(g$origin %in% train_fun(yr))
      test <- g$year == yr
      A    <- XtX - crossprod(X[out, , drop = FALSE])
      b    <- Xty - crossprod(X[out, , drop = FALSE], y[out])
      if (is.null(daily_extra)) {
        pred <- drop(X[test, , drop = FALSE] %*% solve(A, b))
      } else {
        # Daily columns are the same for every airport on a date, so their
        # cross-products can be built from daily sums
        P   <- daily_extra(yr)
        day <- match(g$origin, all_dates)
        tr  <- !out
        Xs  <- rowsum(X[tr, , drop = FALSE], day[tr])
        Pd  <- P[as.integer(rownames(Xs)), , drop = FALSE]
        nd  <- drop(rowsum(rep(1, sum(tr)), day[tr]))
        XtP <- crossprod(Xs, Pd)
        A   <- rbind(cbind(A, XtP), cbind(t(XtP), crossprod(Pd * sqrt(nd))))
        b   <- c(b, crossprod(Pd, rowsum(y[tr], day[tr])))
        pred <- drop(cbind(X[test, , drop = FALSE], P[day[test], , drop = FALSE]) %*% solve(A, b))
      }
      transmute(g[test, ], origin, airport, target, lead, year, month, day15, actual,
                pred = pred, method = name)
    }))
  }))
}

# ---------------------------------------------------------------------------
# Step 3: other weather at the target airport
# ---------------------------------------------------------------------------

# Departure from each airport's seasonal curve (2 harmonics), fitted on the `use` days
departure <- function(x, d, use = TRUE) {
  force(x); force(d)
  if (all(use)) {
    return(residuals(lm(x ~ sin(omega * d) + cos(omega * d) + sin(2 * omega * d) + cos(2 * omega * d),
                        na.action = na.exclude)))
  }
  S  <- cbind(1, sin(omega * d), cos(omega * d), sin(2 * omega * d), cos(2 * omega * d))
  ok <- use & !is.na(x)
  x - drop(S %*% qr.coef(qr(S[ok, ]), x[ok]))
}

# Average of days 2-14 before, over the available days
older_mean <- function(x) {
  m <- rowMeans(sapply(2:14, function(k) dplyr::lag(x, k)), na.rm = TRUE)
  replace(m, is.nan(m), NA)
}

# train_dates: fit the seasonal curves on these days only (default: all days)
build_daily_weather <- function(train_dates = NULL) {
  weather_clean |>
    filter(airport %in% target_airports) |>
    arrange(airport, date) |>
    mutate(d = as.integer(format(date, "%j")), wind_dir = WindDirDegrees * pi / 180,
           use = if (is.null(train_dates)) TRUE else date %in% train_dates) |>
    group_by(airport) |>
    transmute(
      date,
      t_Max  = departure(Max.TemperatureF, d, use),
      t_Mean = departure(Mean.TemperatureF, d, use),
      t_Min  = departure(Min.TemperatureF, d, use),
      pressure        = departure(Mean.Sea.Level.PressureIn, d, use),
      pressure_change = Mean.Sea.Level.PressureIn - lag(Mean.Sea.Level.PressureIn),
      dew_point  = departure(Mean.DewPointF, d, use),
      humidity   = departure(Mean.Humidity, d, use),
      wind_u     = departure(Mean.Wind.SpeedMPH * sin(wind_dir), d, use),
      wind_v     = departure(Mean.Wind.SpeedMPH * cos(wind_dir), d, use),
      cloud      = departure(CloudCover, d, use),
      visibility = departure(Mean.VisibilityMiles, d, use),
      precip     = departure(PrecipitationIn, d, use),
      rain = as.numeric(ev_rain), snow = as.numeric(ev_snow),
      fog  = as.numeric(ev_fog),  thunder = as.numeric(ev_thunder)
    ) |>
    mutate(across(-date, \(x) lag(x, 1), .names = "{.col}_d1"),
           across(-c(date, ends_with("_d1")), older_mean, .names = "{.col}_old")) |>
    ungroup()
}

blocks <- list(
  A = c("other_1", "other_2"),
  B = c("pressure", "pressure_change"),
  C = c("dew_point", "humidity"),
  D = c("wind_u", "wind_v"),
  E = c("cloud", "visibility", "precip", "rain", "snow", "fog", "thunder")
)

# Model rows with the Step 3 inputs. Drops forecasts with a missing input.
# The other two temperature types: Max -> (Mean, Min), Mean -> (Max, Min), Min -> (Max, Mean)
build_step3_rows <- function(model_rows, daily_weather) {
  rows <- model_rows |>
    left_join(daily_weather, by = c("origin" = "date", "airport")) |>
    mutate(other_1     = if_else(target == "Max", t_Mean,     t_Max),
           other_2     = if_else(target == "Min", t_Mean,     t_Min),
           other_1_d1  = if_else(target == "Max", t_Mean_d1,  t_Max_d1),
           other_2_d1  = if_else(target == "Min", t_Mean_d1,  t_Min_d1),
           other_1_old = if_else(target == "Max", t_Mean_old, t_Max_old),
           other_2_old = if_else(target == "Min", t_Mean_old, t_Min_old))
  all_inputs  <- unlist(blocks)
  used_inputs <- c(all_inputs, paste0(setdiff(all_inputs, "pressure"), "_d1"), paste0(all_inputs, "_old"))
  list(rows = filter(rows, if_all(all_of(used_inputs), \(x) !is.na(x))), rows_before = nrow(rows))
}
