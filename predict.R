# Forecast days 16-20 of every month for the validation year.
#
# Usage (run from the top folder of the project, after run_all.sh has made final_models.rds):
#   Rscript predict.R validation.rda forecasts.csv
#
# Input:  an .rda file with one data frame in the same format as weather.rda
#         (one row per day, dates in the row names or in a `date` column,
#         columns like DTW_Max.TemperatureF), holding days 1-15 of each month.
# Output: a CSV with 2,700 forecasts (15 airports x 3 temperatures x 12 months x 5 days).

suppressMessages({
  library(dplyr)
  library(tidyr)
})

args   <- commandArgs(trailingOnly = TRUE)
input  <- if (length(args) >= 1) args[1] else "validation.rda"
output <- if (length(args) >= 2) args[2] else "forecasts.csv"

final <- readRDS("final_models.rds")
omega <- final$omega

# ---------------------------------------------------------------------------
# 1. Read and clean (the general rules of preprocess.qmd)
# ---------------------------------------------------------------------------

env <- new.env()
load(input, envir = env)
raw <- Filter(is.data.frame, mget(ls(env), envir = env))[[1]]

clean_weather <- function(raw) {
  dates <- if ("date" %in% names(raw)) as.Date(raw$date) else as.Date(rownames(raw))
  raw   <- raw[, setdiff(names(raw), "date"), drop = FALSE]
  raw[] <- lapply(raw, \(x) if (is.factor(x)) as.character(x) else x)

  w <- raw |>
    mutate(across(ends_with("_PrecipitationIn"), as.character),
           across(ends_with("_Events"), as.character),
           date = dates) |>
    pivot_longer(-date, names_to = c("airport", ".value"),
                 names_pattern = "^([A-Z]{3})_(.*)$") |>
    rename(any_of(c(Max.DewPointF = "Max.Dew.PointF",
                    Mean.DewPointF = "MeanDew.PointF",
                    Min.DewPointF = "Min.DewpointF")))

  # Temperature: values above 1000 are a temperature with other digits stuck on.
  # Keep the leading digits that agree with the mean; otherwise set to NA.
  leading <- \(x) if (!is.na(x) && x > 1000) as.integer(substr(rep(as.character(x), 3), 1, 1:3)) else x
  for (r in which(w$Max.TemperatureF > 1000 | w$Min.TemperatureF > 1000)) {
    grid <- expand.grid(mx = leading(w$Max.TemperatureF[r]), mn = leading(w$Min.TemperatureF[r]))
    ok   <- abs((grid$mx + grid$mn) / 2 - w$Mean.TemperatureF[r]) <= 1 & grid$mx >= grid$mn
    ok[is.na(ok)] <- FALSE
    w$Max.TemperatureF[r] <- if (any(ok)) grid$mx[ok][1] else NA
    w$Min.TemperatureF[r] <- if (any(ok)) grid$mn[ok][1] else NA
  }
  temp_bad <- with(w, Max.TemperatureF > 120 | Min.TemperatureF > 100 | Min.TemperatureF < -50 |
                      Min.TemperatureF > Mean.TemperatureF | Mean.TemperatureF > Max.TemperatureF |
                      Max.TemperatureF - Min.TemperatureF > 65 |
                      abs(Mean.TemperatureF - (Max.TemperatureF + Min.TemperatureF) / 2) >= 10)
  max_temp <- replace(w$Max.TemperatureF, temp_bad %in% TRUE, NA)            # after its own cleaning
  dew_bad  <- with(w, Min.DewPointF < -60 | Max.DewPointF > max_temp + 5)
  hum_bad  <- with(w, Min.Humidity == 0 | Min.Humidity > Mean.Humidity | Mean.Humidity > Max.Humidity)
  wind_bad <- with(w, Mean.Wind.SpeedMPH > Max.Wind.SpeedMPH)
  wind_max_bad <- with(w, Max.Wind.SpeedMPH > 75 |
                          (Max.Gust.SpeedMPH > 0 & Max.Gust.SpeedMPH < 100 & Max.Wind.SpeedMPH > Max.Gust.SpeedMPH + 15))
  max_wind <- replace(w$Max.Wind.SpeedMPH, (wind_bad | wind_max_bad) %in% TRUE, NA)   # after its own cleaning
  gust_bad <- with(w, Max.Gust.SpeedMPH > 100 | Max.Gust.SpeedMPH > max_wind + 40 |
                      (Max.Gust.SpeedMPH == 0 & !(max_wind %in% 0)))
  slp_up   <- with(w, round(Max.Sea.Level.PressureIn - Mean.Sea.Level.PressureIn, 2))
  slp_down <- with(w, round(Mean.Sea.Level.PressureIn - Min.Sea.Level.PressureIn, 2))
  precip   <- na_if(as.character(w$PrecipitationIn), "")
  precip_bad <- (w$airport == "MYR" & w$date >= as.Date("2010-01-01")) | w$airport == "LCK"
  event <- \(pattern) replace(as.numeric(grepl(pattern, w$Events)), is.na(w$Events), NA)

  w |>
    mutate(
      across(c(Max.TemperatureF, Mean.TemperatureF, Min.TemperatureF), \(x) replace(x, temp_bad %in% TRUE, NA)),
      across(c(Max.DewPointF, Mean.DewPointF, Min.DewPointF), \(x) replace(x, dew_bad %in% TRUE, NA)),
      across(c(Max.Humidity, Mean.Humidity, Min.Humidity), \(x) replace(x, hum_bad %in% TRUE, NA)),
      Max.Sea.Level.PressureIn = replace(Max.Sea.Level.PressureIn,
                                         ((slp_up > 0.85 & slp_down < 0.3) | slp_up > 1.5) %in% TRUE, NA),
      Min.Sea.Level.PressureIn = replace(Min.Sea.Level.PressureIn, (slp_down > 0.85 & slp_up < 0.3) %in% TRUE, NA),
      Max.Wind.SpeedMPH  = replace(Max.Wind.SpeedMPH, (wind_bad | wind_max_bad) %in% TRUE, NA),
      Mean.Wind.SpeedMPH = replace(Mean.Wind.SpeedMPH, wind_bad %in% TRUE, NA),
      Max.Gust.SpeedMPH  = replace(Max.Gust.SpeedMPH, gust_bad %in% TRUE, NA),
      WindDirDegrees     = na_if(WindDirDegrees, -1),
      CloudCover         = replace(CloudCover, !(CloudCover %in% 0:8), NA),
      across(c(Max.VisibilityMiles, Mean.VisibilityMiles, Min.VisibilityMiles), \(x) pmin(x, 10)),
      PrecipitationIn    = suppressWarnings(as.numeric(replace(precip, precip == "T", "0"))),
      Precipitation      = as.numeric(precip == "T" | PrecipitationIn > 0),
      across(c(PrecipitationIn, Precipitation), \(x) replace(x, (precip_bad | PrecipitationIn >= 999) %in% TRUE, NA)),
      rain    = as.numeric(grepl("Rain", Events)),
      snow    = as.numeric(grepl("Snow", Events)),
      fog     = as.numeric(grepl("Fog", Events)),
      thunder = as.numeric(grepl("Thunderstorm", Events)),
      ev_none = replace(as.numeric(Events == ""), is.na(Events), NA),
      ev_rain = event("Rain"), ev_snow = event("Snow"), ev_fog = event("Fog"),
      ev_thunder = event("Thunderstorm"), ev_hail = event("Hail"), ev_tornado = event("Tornado"),
      wind_sin = sin(WindDirDegrees * pi / 180),
      wind_cos = cos(WindDirDegrees * pi / 180),
      wind_u  = Mean.Wind.SpeedMPH * wind_sin,
      wind_v  = Mean.Wind.SpeedMPH * wind_cos
    ) |>
    # Trace of rain seen so far this year (days 1-15 of each month, as in training)
    arrange(airport, date) |>
    group_by(airport, year = format(date, "%Y")) |>
    mutate(trace_seen = cummax(as.numeric((Precipitation == 1 & PrecipitationIn == 0) %in% TRUE &
                                            as.integer(format(date, "%d")) <= 15))) |>
    ungroup() |>
    select(-year)
}

w <- clean_weather(raw)

# ---------------------------------------------------------------------------
# 2. Daily matrices (date x airport) on a complete calendar of days 1-15
# ---------------------------------------------------------------------------

year <- as.integer(names(which.max(table(format(w$date, "%Y")))))
days <- as.Date(unlist(lapply(1:12, \(m) as.character(as.Date(sprintf("%d-%02d-%02d", year, m, 1:15))))))
airports <- final$airports

wide <- function(variable) {
  m <- matrix(NA_real_, length(days), length(airports), dimnames = list(as.character(days), airports))
  v <- w |> filter(date %in% days, airport %in% airports)
  m[cbind(match(as.character(v$date), rownames(m)), match(v$airport, airports))] <- as.numeric(v[[variable]])
  m
}
season_x <- function(d) cbind(1, sin(omega * d), cos(omega * d), sin(2 * omega * d), cos(2 * omega * d))
day_of_year <- as.integer(format(days, "%j"))
normal_of <- function(coefs) season_x(day_of_year) %*% coefs       # date x airport
departure <- function(raw, coefs) raw - normal_of(coefs)[, colnames(raw), drop = FALSE]

# Fill missing temperatures at the target airports (within days 1-15 of each month; Step 7):
#   gap between two observed days -> straight line
#   gap at the start              -> first observed value
#   gap at the end: 1 day         -> last observed value
#                   2+ days       -> halfway between the last observed value and the normal
#   nothing observed              -> normal
fill_month <- function(x, normal) {
  ok <- which(!is.na(x))
  if (length(ok) == 0) return(normal)
  first <- min(ok); last <- max(ok)
  if (length(ok) >= 2) x[first:last] <- approx(ok, x[ok], xout = first:last)$y
  if (first > 1) x[1:(first - 1)] <- x[first]
  n <- length(x)
  if (last < n) {
    after <- (last + 1):n
    x[after] <- if (length(after) == 1) x[last] else (x[last] + normal[after]) / 2
  }
  x
}
interpolate_month <- function(x, normal) {
  for (m in 1:12) {
    i <- which(as.integer(format(days, "%m")) == m)
    x[i] <- fill_month(x[i], normal[i])
  }
  x
}

temps <- list(Max = wide("Max.TemperatureF"), Mean = wide("Mean.TemperatureF"), Min = wide("Min.TemperatureF"))
for (tt in names(temps)) {
  nrm <- normal_of(final$normals_local[[paste0("t_", tt)]])
  for (a in final$target_airports) temps[[tt]][, a] <- interpolate_month(temps[[tt]][, a], nrm[, a])
}

# Local weather departures (missing -> 0, i.e. normal)
fill0 <- \(m) replace(m, is.na(m), 0)
local_dep <- list(
  t_Max = departure(temps$Max, final$normals_local$t_Max),
  t_Mean = departure(temps$Mean, final$normals_local$t_Mean),
  t_Min = departure(temps$Min, final$normals_local$t_Min)
)
for (v in c("pressure", "dew_point", "humidity", "wind_u", "wind_v", "cloud", "visibility", "precip")) {
  source_col <- c(pressure = "Mean.Sea.Level.PressureIn", dew_point = "Mean.DewPointF",
                  humidity = "Mean.Humidity", wind_u = "wind_u", wind_v = "wind_v",
                  cloud = "CloudCover", visibility = "Mean.VisibilityMiles", precip = "PrecipitationIn")[[v]]
  local_dep[[v]] <- fill0(departure(wide(source_col), final$normals_local[[v]]))
}
press_dep_raw <- departure(wide("Mean.Sea.Level.PressureIn"), final$normals_local$pressure)
flags <- lapply(c(rain = "rain", snow = "snow", fog = "fog", thunder = "thunder"), \(v) fill0(wide(v)))

# Other airports: departures of mean temperature and pressure, and their 1-day change
dep_temp  <- departure(wide("Mean.TemperatureF"), final$normals_temp)
raw_press <- wide("Mean.Sea.Level.PressureIn")
raw_press[, !final$has_press] <- NA
dep_press <- departure(raw_press, final$normals_press)
change    <- \(m) rbind(NA, m[-1, , drop = FALSE] - m[-nrow(m), , drop = FALSE])
chg_temp  <- fill0(change(dep_temp));  dep_temp  <- fill0(dep_temp)
chg_press <- fill0(change(dep_press)); dep_press <- fill0(dep_press)

# More weather fields at all airports (Step 7, leads 1-2): departure and 1-day change
w_dep <- w_chg <- list()
for (f in final$weather$fields) {
  dm <- departure(wide(f), final$weather$normals[[f]])
  w_chg[[f]] <- fill0(change(dm))
  w_dep[[f]] <- fill0(dm)
}

# ---------------------------------------------------------------------------
# 3. Inputs for each start day (the 15th) and forecasts
# ---------------------------------------------------------------------------

forecast_one <- function(model, m) {
  a  <- model$airport
  tt <- model$target
  h  <- model$lead
  i  <- which(days == as.Date(sprintf("%d-%02d-15", year, m)))   # start day row
  x  <- c()
  # Departure design (Step 7): past temperatures and the target are departures from the normal
  departure_design <- identical(final$design, "departure")
  if (departure_design) {
    nb <- final$normals_target[[tt]][, a]
    normal_at <- \(r) drop(season_x(day_of_year[r]) %*% nb)
    normal_target <- drop(season_x(as.integer(format(days[i] + h, "%j"))) %*% nb)
  }
  for (k in 0:14) {
    x[paste0("lag", k)] <- temps[[tt]][i - k, a] - (if (departure_design) normal_at(i - k) else 0)
  }
  other <- switch(tt, Max = c("t_Mean", "t_Min"), Mean = c("t_Max", "t_Min"), Min = c("t_Max", "t_Mean"))
  for (day in c(0, 1)) {
    sfx <- if (day == 0) "" else "_d1"
    r   <- i - day
    x[paste0("other_1", sfx)] <- local_dep[[other[1]]][r, a]
    x[paste0("other_2", sfx)] <- local_dep[[other[2]]][r, a]
    for (v in c("pressure", "dew_point", "humidity", "wind_u", "wind_v", "cloud", "visibility", "precip"))
      x[paste0(v, sfx)] <- local_dep[[v]][r, a]
    for (v in names(flags)) x[paste0(v, sfx)] <- flags[[v]][r, a]
    # Pressure change (raw); if missing, use the normal change (departure change 0)
    pc <- press_dep_raw[r, a] - press_dep_raw[r - 1, a]
    x[paste0("pressure_change", sfx)] <- (if (is.na(pc)) 0 else pc) +
      normal_of(final$normals_local$pressure)[r, a] - normal_of(final$normals_local$pressure)[r - 1, a]
  }
  d <- as.integer(format(days[i] + h, "%j"))
  x[c("sin1", "cos1", "sin2", "cos2")] <- c(sin(omega * d), cos(omega * d), sin(2 * omega * d), cos(2 * omega * d))
  others <- setdiff(airports, a)
  press  <- setdiff(airports[final$has_press], a)
  x[paste0("t_", others)]  <- dep_temp[i, others]
  x[paste0("tc_", others)] <- chg_temp[i, others]
  x[paste0("p_", press)]   <- dep_press[i, press]
  x[paste0("pc_", press)]  <- chg_press[i, press]

  b    <- model$coef
  vars <- setdiff(names(b), "(Intercept)")
  # More weather: names like w_Max.DewPointF_DEN (departure) or wc_Max.DewPointF_DEN (1-day change)
  for (v in grep("^wc?_", vars, value = TRUE)) {
    ap <- substring(v, nchar(v) - 2)
    f  <- sub("_[A-Z]{3}$", "", sub("^wc?_", "", v))
    x[v] <- if (startsWith(v, "wc_")) w_chg[[f]][i, ap] else w_dep[[f]][i, ap]
  }
  stopifnot(all(vars %in% names(x)))
  (if (departure_design) normal_target else 0) +
    model$mu + model$s * (b[["(Intercept)"]] + sum(b[vars] * x[vars]))
}

# At the leads in final$average_leads (Step 7), average with the Step 5 model (weights 1/2)
forecasts <- bind_rows(lapply(seq_along(final$models), \(j) {
  model <- final$models[[j]]
  f <- sapply(1:12, \(m) forecast_one(model, m))
  if (model$lead %in% final$average_leads) {
    old <- final$models_step5[[j]]
    stopifnot(old$airport == model$airport, old$target == model$target, old$lead == model$lead)
    f <- (f + sapply(1:12, \(m) forecast_one(old, m))) / 2
  }
  tibble(airport = model$airport, temperature = model$target, lead = model$lead, month = 1:12, forecast = f)
}))

# Extra rules chosen in Step 6 of analysis.qmd
wide_fc <- forecasts |> pivot_wider(names_from = temperature, values_from = forecast)
if (final$use_mean_from_extremes) wide_fc$Mean <- (wide_fc$Max + wide_fc$Min) / 2
if (final$use_order_fix) {
  bad <- !(wide_fc$Min <= wide_fc$Mean & wide_fc$Mean <= wide_fc$Max)
  if (any(bad)) {
    fixed <- t(apply(as.matrix(wide_fc[bad, c("Min", "Mean", "Max")]), 1, \(z) isoreg(z)$yf))
    wide_fc[bad, c("Min", "Mean", "Max")] <- as.data.frame(fixed)
  }
}

out <- wide_fc |>
  pivot_longer(c(Max, Mean, Min), names_to = "temperature", values_to = "forecast") |>
  mutate(year = year, day = 15L + lead, date = as.Date(sprintf("%d-%02d-%02d", year, month, day))) |>
  select(date, year, month, day, airport, temperature, forecast) |>
  arrange(date, airport, temperature)

stopifnot(nrow(out) == 2700, !anyNA(out$forecast))
write.csv(out, output, row.names = FALSE)
cat("Wrote", nrow(out), "forecasts for", year, "to", output, "\n")
