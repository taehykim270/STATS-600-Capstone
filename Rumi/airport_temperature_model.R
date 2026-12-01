# Daily airport temperature forecasts for leads 1 through 5.
# Input: the project-cleaned daily station data frame, with Fahrenheit temperatures.
# Fit: model <- fit_airport_weather(weather_clean)
# Forecast from the last available day: predict(model)
# Forecast with new observations: predict(model, newdata = updated_weather, issue_dates = dates)
# The optional issue_dates vector contains forecast origins, not target dates.
# Only fitting requires the glmnet package. Sourcing this file does not run a fit.

# For immediate prediction, source this script and run predict(readRDS('airport_temperature_fit.rds'), newdata).
# For a fresh search: run <- search_and_fit_airport_weather(weather_clean, workers = 2).
# Inspect run$selection$comparisons and run$selection$decisions to trace the selection.
# Each policy row is shared across target airports; station-level coefficients are fitted separately.
aw_policy <- read.csv(text = "lead,design,target,lambda,scope,method,engine,response,local_change,remote_change,remove_moisture,legacy,ordered,midpoint,arm,local_history_days
1,radius_ElasticNet,Min,0.0125,r1500,ElasticNet,regional,raw,TRUE,TRUE,FALSE,FALSE,FALSE,0,1,15
1,radius_ElasticNet,Mean,0.008838835,r1500,ElasticNet,regional,raw,TRUE,TRUE,FALSE,FALSE,FALSE,0,2,15
1,radius_ElasticNet,Max,0.0125,r1500,ElasticNet,regional,raw,TRUE,TRUE,FALSE,FALSE,FALSE,0,1,15
2,radius_ElasticNet,Min,0.01767767,r3000,ElasticNet,regional,raw,TRUE,TRUE,FALSE,FALSE,FALSE,0,3,15
2,radius_ElasticNet,Mean,0.01767767,r3000,ElasticNet,regional,raw,TRUE,TRUE,FALSE,FALSE,FALSE,0,3,15
2,radius_ElasticNet,Max,0.01767767,r3000,ElasticNet,regional,raw,TRUE,TRUE,FALSE,FALSE,FALSE,0,3,15
3,all97_Lasso,Min,0.025,all97,Lasso,regional,anomaly,FALSE,TRUE,FALSE,FALSE,TRUE,0,4,15
3,all97_Lasso,Mean,0.025,all97,Lasso,regional,anomaly,FALSE,TRUE,FALSE,FALSE,TRUE,0,4,15
3,all97_Lasso,Max,0.025,all97,Lasso,regional,anomaly,FALSE,TRUE,FALSE,FALSE,TRUE,0,4,15
4,all97_Lasso,Min,0.025,all97,Lasso,regional,anomaly,FALSE,TRUE,FALSE,FALSE,TRUE,0,5,15
4,all97_Lasso,Mean,0.025,all97,Lasso,regional,anomaly,FALSE,TRUE,FALSE,FALSE,TRUE,0,5,15
4,all97_Lasso,Max,0.025,all97,Lasso,regional,anomaly,FALSE,TRUE,FALSE,FALSE,TRUE,0,5,15
5,all97_Lasso,Min,0.03535534,all97,Lasso,regional,anomaly,FALSE,TRUE,FALSE,FALSE,TRUE,0,6,15
5,all97_Lasso,Mean,0.03535534,all97,Lasso,regional,anomaly,FALSE,TRUE,FALSE,FALSE,TRUE,0,6,15
5,all97_Lasso,Max,0.03535534,all97,Lasso,regional,anomaly,FALSE,TRUE,FALSE,FALSE,TRUE,0,6,15")

# Airport coordinates in degrees (OurAirports; airport locations approximate instrument locations).
aw_locations <- read.csv(text = "airport,latitude,longitude
DTW,42.21377,-83.353786
BHM,33.562877,-86.750712
MOB,30.6912,-88.242798
LIT,34.729222,-92.223591
FLG,35.139757,-111.669826
PHX,33.435302,-112.005905
TUS,32.115004,-110.938053
BFL,35.433601,-119.056999
LAX,33.942501,-118.407997
OAK,37.720085,-122.221184
SAN,32.733601,-117.190002
SFO,37.619806,-122.374821
COS,38.805801,-104.700996
DEN,39.860027,-104.673792
GJT,39.126663,-108.529387
HFD,41.736698150635,-72.649398803711
IAD,38.9445,-77.455803
ILG,39.678699,-75.606499
FLL,26.072599,-80.152702
GNV,29.6900997162,-82.2717971802
EYW,24.556119,-81.759579
MIA,25.796011,-80.289751
MCO,28.4293994903564,-81.3089981079102
TLH,30.401209,-84.35433
ATL,33.6367,-84.428101
SAV,32.126591,-81.19998
DSM,41.534027,-93.656719
SUX,42.397605,-96.382237
CMI,40.039819,-88.276249
ORD,41.9786,-87.9048
RFD,42.1954,-89.097198
BMG,39.1459999084473,-86.61669921875
IND,39.7173,-86.294403
FOE,38.950901,-95.663597
SDF,38.1706,-85.735076
BTR,30.533199,-91.149597
BOS,42.36197,-71.0079
BWI,39.1754,-76.668297
FNT,42.969294,-83.743355
GRR,42.880798,-85.522797
LAN,42.777582,-84.585721
TVC,44.741402,-85.582199
DLH,46.841873,-92.198746
MSP,44.880081,-93.221741
MCI,39.301699,-94.713893
STL,38.748697,-90.370003
BZN,45.778853,-111.153711
CLT,35.2140007019043,-80.9430999755859
RDU,35.878659,-78.7873
BIS,46.772734,-100.746874
FAR,46.9207,-96.815804
MOT,48.25801,-101.279123
LNK,40.844882,-96.76178
OMA,41.3032,-95.894096
AIY,39.360001,-74.4561
TTN,40.276699,-74.813499
ABQ,35.039976,-106.608925
EKO,40.8249015808105,-115.791999816895
LAS,36.083361,-115.151817
RNO,39.4991,-119.767998
ALB,42.748299,-73.801697
BUF,42.940498,-78.732201
LGA,40.777199,-73.872597
CVG,39.048801,-84.667801
CLE,41.411701,-81.8498
LCK,39.813801,-82.927803
OKC,35.393388,-97.598248
TUL,36.197084,-95.886225
EUG,44.124599,-123.211998
PDX,45.588699,-122.598
PHL,39.871899,-75.241096
PIT,40.491501,-80.232903
UNV,40.849374,-77.84852
PVD,41.725038,-71.425668
CHS,32.896159,-80.038151
MYR,33.679699,-78.928299
RAP,44.0452995300293,-103.056999206543
FSD,43.585463,-96.741152
CHA,35.035301,-85.203796
MEM,35.043845,-89.97634
BNA,36.1245,-86.6782
AMA,35.217857,-101.706444
AUS,30.197535,-97.662015
CLL,30.5886,-96.3638
DFW,32.896801,-97.038002
ELP,31.809908,-106.375607
HOU,29.645336,-95.276812
MAF,31.942499,-102.202003
SAT,29.533701,-98.469803
SLC,40.78886,-111.979866
RIC,37.505199,-77.319702
OLM,46.969399,-122.903
SEA,47.447943,-122.310276
GEG,47.6199,-117.533997
GRB,44.483459,-88.130805
MSN,43.1399,-89.337502
MKE,42.947201,-87.896599
CRW,38.3731,-81.593201")

aw_types <- c("Min", "Mean", "Max")
aw_targets <- strsplit("ABQ ATL BOS DEN DFW DLH DTW EYW IAD LAN LAX SEA SFO SLC TVC", " ")[[1]]
aw_fields <- list(
  moisture = c("Max.DewPointF", "Mean.DewPointF", "Min.DewPointF",
               "Max.Humidity", "Mean.Humidity", "Min.Humidity"),
  sky = c("Max.VisibilityMiles", "Mean.VisibilityMiles", "Min.VisibilityMiles", "CloudCover"),
  dynamics = c("Max.Sea.Level.PressureIn", "Min.Sea.Level.PressureIn", "Max.Wind.SpeedMPH",
               "Mean.Wind.SpeedMPH", "Max.Gust.SpeedMPH", "wind_sin", "wind_cos"),
  wet = c("PrecipitationIn", "Precipitation", "trace_seen", "ev_none", "ev_rain", "ev_snow",
          "ev_fog", "ev_thunder", "ev_hail", "ev_tornado")
)

aw_harmonics <- function(date, calendar = FALSE) {
  phase <- if (calendar) {
    2 * pi * as.integer(format(date, "%j")) / 365.25
  } else {
    2 * pi * as.numeric(date - as.Date("2005-01-01")) / 365.2425
  }
  if (calendar) return(cbind(sin(phase), cos(phase), sin(2 * phase), cos(2 * phase)))
  cbind(1, sin(phase), sin(2 * phase), cos(phase), cos(2 * phase))
}

aw_lag <- function(x, k) {
  x <- as.matrix(x)
  i <- seq_len(nrow(x)) - k
  x[ifelse(i > 0, i, NA_integer_), , drop = FALSE]
}

aw_panel <- function(data, stations, cover_dates = NULL) {
  required <- unique(c("date", "airport", paste0(aw_types, ".TemperatureF"), "WindDirDegrees",
                       "Mean.Sea.Level.PressureIn", setdiff(unlist(aw_fields), c("trace_seen","wind_sin","wind_cos"))))
  missing <- setdiff(required, names(data))
  if (length(missing)) stop("Missing cleaned weather columns: ", paste(missing, collapse = ", "))
  data$date <- as.Date(data$date)
  data$airport <- as.character(data$airport)
  if (anyNA(data$date) || anyNA(data$airport) || anyDuplicated(data[c("date", "airport")])) {
    stop("Expected one record per airport and calendar day, with nonmissing keys.")
  }
  data <- data[data$airport %in% stations, , drop = FALSE]
  if (!nrow(data)) stop("No observations from the station network.")
  date_range <- range(c(data$date, cover_dates))
  dates <- seq(date_range[1], date_range[2], by = "day")
  ij <- cbind(match(data$date, dates), match(data$airport, stations))
  data$wind_sin <- sin(data$WindDirDegrees * pi / 180)
  data$wind_cos <- cos(data$WindDirDegrees * pi / 180)
  trace <- as.integer((data$Precipitation & data$PrecipitationIn == 0) %in% TRUE)
  ix <- order(data$airport, data$date)
  group <- interaction(data$airport, format(data$date, "%Y"), drop = TRUE)
  data$trace_seen <- numeric(nrow(data))
  data$trace_seen[ix] <- ave(trace[ix], group[ix], FUN = cummax)
  # An airport-date placeholder with no measurements is equivalent to an absent row.
  measured <- rowSums(!is.na(data[setdiff(required, c("date", "airport"))])) > 0L
  data$trace_seen[!measured] <- NA_real_
  columns <- unique(c(paste0(aw_types, ".TemperatureF"), "Mean.Sea.Level.PressureIn", unlist(aw_fields)))
  mat <- lapply(setNames(columns, columns), function(name) {
    m <- matrix(NA_real_, length(dates), length(stations), dimnames = list(NULL, stations))
    m[ij] <- as.numeric(data[[name]])
    m
  })
  list(dates = dates, observed = dates %in% data$date[measured], stations = stations, mat = mat)
}

aw_medians <- function(x) {
  m <- apply(x, 2L, median, na.rm = TRUE)
  replace(m, !is.finite(m), 0)
}

aw_fill <- function(x, m) {
  bad <- which(!is.finite(x), arr.ind = TRUE)
  if (nrow(bad)) x[bad] <- m[bad[, 2]]
  x
}

aw_scaler <- function(x) {
  m <- aw_medians(x)
  z <- aw_fill(x, m)
  s <- apply(z, 2L, sd)
  list(m = m, center = colMeans(z), sd = replace(s, !is.finite(s) | s == 0, 1))
}

aw_scale <- function(x, sc) sweep(sweep(aw_fill(x, sc$m), 2, sc$center), 2, sc$sd, "/")

aw_environment <- function(p, training = NULL, state = NULL) {
  X <- aw_harmonics(p$dates)
  temp <- unname(p$mat[paste0(aw_types, ".TemperatureF")])
  press <- p$mat[["Mean.Sea.Level.PressureIn"]]
  if (is.null(state)) {
    normals <- lapply(temp, function(m) apply(m, 2L, function(y) {
      ok <- training[is.finite(y[training])]
      if (length(ok) < ncol(X)) stop("Insufficient data for a station's seasonal temperature curve.")
      qr.solve(X[ok, , drop = FALSE], y[ok])
    }))
  } else normals <- state$normals
  norm <- lapply(normals, function(b) X %*% b)
  anomaly <- Map("-", temp, norm)
  if (is.null(state)) {
    state <- list(normals = normals, temp = aw_scaler(anomaly[[2]][training, , drop = FALSE]),
                  pressure = aw_scaler(press[training, , drop = FALSE]))
  }
  list(state = state, temp = temp, anomaly = anomaly, pressure = press,
       national_temp = aw_scale(anomaly[[2]], state$temp), national_pressure = aw_scale(press, state$pressure))
}

aw_base <- function(p, e, a) {
  others <- setdiff(p$stations, a)
  t <- e$national_temp[, others, drop = FALSE]
  b <- e$national_pressure[, others, drop = FALSE]
  local <- cbind(sapply(e$anomaly, function(m) m[, a]), e$pressure[, a])
  recent <- lapply(0:4, function(k) {
    m <- aw_lag(local, k)
    colnames(m) <- paste("local", c(aw_types, "pressure"), k, sep = ".")
    m
  })
  cbind(do.call(cbind, recent), t, t - aw_lag(t, 1),
        b, b - aw_lag(b, 1))
}

aw_neighbors <- function(a, stations, scope) {
  loc <- aw_locations[match(stations, aw_locations$airport), ]
  if (anyNA(loc)) stop("Missing airport coordinates.")
  origin <- loc[loc$airport == a, ]
  ext <- loc[loc$airport != a, ]
  rad <- pi / 180
  dx <- (ext$longitude - origin$longitude) * cos(origin$latitude * rad)
  dy <- ext$latitude - origin$latitude
  ext <- ext[order(dx^2 + dy^2, ext$airport), ]
  if (scope == "mean8") return(head(ext$airport, 8))
  if (scope == "local") return(character())
  if (scope %in% c("all97", "mean_all97")) return(ext$airport)
  cutoff <- if (scope %in% c("r1500", "mean_r1500")) 1500 else 3000
  arc <- sin((ext$latitude - origin$latitude) * rad / 2)^2 +
    cos(origin$latitude * rad) * cos(ext$latitude * rad) *
    sin((ext$longitude - origin$longitude) * rad / 2)^2
  km <- 2 * 6371.0088 * asin(sqrt(pmin(1, arc)))
  ext$airport[km <= cutoff]
}

aw_extra <- function(p, a, r) {
  groups <- switch(as.character(r$lead), "1" = c("moisture","sky","dynamics","wet"),
                   "2" = c("moisture","sky","dynamics"), "3" = c("moisture","dynamics"),
                   "4" = c("moisture","dynamics"), "5" = c("moisture","sky","dynamics"))
  vars <- unname(unlist(aw_fields[groups]))
  local <- sapply(vars, function(f) p$mat[[f]][, a])
  stations <- aw_neighbors(a, p$stations, r$scope)
  if (!length(stations)) return(cbind(local, local - aw_lag(local, 1)))
  distal <- if (r$remove_moisture) setdiff(vars, aw_fields$moisture) else vars
  if (startsWith(r$scope, "mean")) {
    external <- sapply(distal, function(f) rowMeans(p$mat[[f]][, stations, drop = FALSE], na.rm = TRUE))
  } else {
    external <- do.call(cbind, lapply(distal, function(f) p$mat[[f]][, stations, drop = FALSE]))
  }
  x <- cbind(local, external)
  if (r$local_change) x <- cbind(x, local - aw_lag(local, 1))
  if (r$remote_change) x <- cbind(x, external - aw_lag(external, 1))
  x
}

aw_design <- function(p, e, a, j, r, base, extra) {
  older <- do.call(cbind, lapply(5:13, function(k) aw_lag(e$anomaly[[j]][, a], k)))
  colnames(older) <- paste("local", aw_types[j], 5:13, sep = ".")
  x <- if (r$lead <= 2) cbind(base, older, extra) else cbind(base, extra, older)
  if (r$response == "raw") x <- cbind(aw_harmonics(p$dates + r$lead, TRUE), x)
  # Older saved fits used 14 days. Appending the fifteenth day preserves their column indices.
  if (isTRUE(r$local_history_days == 15L)) {
    oldest <- aw_lag(e$anomaly[[j]][, a], 14L)
    colnames(oldest) <- paste("local", aw_types[j], 14L, sep = ".")
    x <- cbind(x, oldest)
  }
  x
}

# The short-lead controlled comparison used the same complete local windows for all models.
aw_complete_local <- function(p, e, a) {
  get <- function(n) p$mat[[n]][, a]
  daily <- cbind(sapply(e$temp, function(m) m[, a]), get("Mean.Sea.Level.PressureIn"),
                 get("Mean.Sea.Level.PressureIn") - aw_lag(get("Mean.Sea.Level.PressureIn"), 1),
                 get("Mean.DewPointF"), get("Mean.Humidity"), get("Mean.Wind.SpeedMPH") * get("wind_sin"),
                 get("Mean.Wind.SpeedMPH") * get("wind_cos"), get("CloudCover"), get("Mean.VisibilityMiles"),
                 get("PrecipitationIn"), get("ev_rain"), get("ev_snow"), get("ev_fog"), get("ev_thunder"))
  valid <- complete.cases(daily, aw_lag(daily[, -4, drop = FALSE], 1))
  for (j in seq_len(ncol(daily))) {
    past <- sapply(2:14, function(k) is.finite(aw_lag(daily[, j], k)[, 1]))
    valid <- valid & rowSums(past) > 0
  }
  temperature_ok <- complete.cases(daily[, 1:3, drop = FALSE])
  for (k in 0:14) valid <- valid & (aw_lag(temperature_ok, k)[, 1] %in% TRUE)
  valid
}

aw_lambda_path <- function(r) {
  g <- if (r$engine == "reference") 10^seq(0, -4, length.out = 25) else if (r$lead <= 2) {
    c(.1,.07,.05,.03535534,.025,.01767767,.0125,.008838835,.00625,.004419417,
      .003125,.002209709,.0015625,.001104854,.00078125,.000390625,.0001953125)
  } else c(.16,.1,.07,.05,.03535534,.025,.01767767,.0125,.008838835,.00625,.004419417,.003125)
  sort(unique(c(g[g > r$lambda], r$lambda)), decreasing = TRUE)
}

aw_regression <- function(x, y, origins, response_ok, r) {
  used <- origins[response_ok[origins] & is.finite(y[origins])]
  if (length(used) < 20) stop("Insufficient usable training windows.")
  fill_rows <- if (r$response == "raw") used else origins
  m <- aw_medians(x[fill_rows, , drop = FALSE])
  xt <- aw_fill(x[used, , drop = FALSE], m)
  response <- y[used]
  mu <- mean(response)
  sy <- sd(response)
  if (r$legacy) {
    sc <- aw_scaler(x[origins, , drop = FALSE])
    xt <- aw_scale(xt, sc)
    xb <- colMeans(xt)
    xt <- sweep(xt, 2, xb)
    if (r$method == "Ridge") {
      gram <- crossprod(xt) / nrow(xt)
      diag(gram) <- diag(gram) + r$lambda
      b <- drop(solve(gram, crossprod(xt, response - mu) / nrow(xt)))
    } else {
      fit <- glmnet::glmnet(xt, (response - mu) / sy, alpha = 1, lambda = aw_lambda_path(r),
                            standardize = FALSE, control = list(thresh = 1e-12))
      b <- as.numeric(coef(fit, s = r$lambda))[-1] * sy
    }
    intercept <- mu - sum((xb + sc$center / sc$sd) * b)
    b <- b / sc$sd
  } else {
    pf <- rep(1, ncol(xt))
    if (r$response == "raw") pf[1:4] <- 0
    alpha <- switch(r$method, Lasso = 1, ElasticNet = .5, Ridge = 0)
    fit <- glmnet::glmnet(xt, (response - mu) / sy, alpha = alpha, lambda = aw_lambda_path(r),
                          type.gaussian = "naive", penalty.factor = pf, standardize = TRUE)
    if (fit$jerr != 0) stop("The regression did not converge along the requested penalty path.")
    cf <- as.numeric(coef(fit, s = r$lambda))
    intercept <- mu + sy * cf[1]
    b <- sy * cf[-1]
  }
  active <- which(b != 0)
  list(intercept = intercept, columns = active, beta = b[active], medians = m[active])
}

aw_order <- function(x) {
  lo <- x[, 1]; mid <- x[, 2]; hi <- x[, 3]
  lower <- lo > mid
  upper <- !lower & mid > hi
  avg <- (mid + ifelse(lower, lo, hi)) / 2
  all_three <- (lower & avg > hi) | (upper & avg < lo)
  joint <- (lo + mid + hi) / 3
  cbind(ifelse(all_three, joint, ifelse(lower, avg, lo)),
        ifelse(all_three, joint, ifelse(lower | upper, avg, mid)),
        ifelse(all_three, joint, ifelse(upper, avg, hi)))
}

aw_window <- function(dates, day_ok) {
  i <- seq_along(dates)
  a <- pmax(1L, i - 14L)
  b <- pmin(length(i), i + 5L)
  bad <- c(0L, cumsum(!day_ok))
  which(i >= 15 & i + 5 <= length(i) & format(dates[a], "%Y") == format(dates[b], "%Y") &
          bad[b + 1L] == bad[a])
}

aw_arm <- function(p, e, a, r, train, base, complete_local) {
  if (r$engine[1] != "regional") return(aw_reference_arm(p, e, a, r, train, complete_local))
  recipe <- r[1, ]
  extra <- aw_extra(p, a, recipe)
  outcome <- function(j) {
    ix <- seq_along(p$dates) + recipe$lead
    source <- if (recipe$response == "raw") e$temp[[j]] else e$anomaly[[j]]
    source[cbind(ifelse(ix <= nrow(source), ix, NA_integer_), match(a, p$stations))]
  }
  ys <- lapply(seq_along(aw_types), outcome)
  valid <- rep(TRUE, length(p$dates))
  if (recipe$response == "raw") valid <- complete_local & complete.cases(do.call(cbind, ys))
  # An ordered model needs all three component forecasts, even when a cell uses just one.
  indices <- if (recipe$ordered) 1:3 else which(aw_types %in% r$target)
  fits <- setNames(vector("list", 3), aw_types)
  for (j in indices) {
    x <- aw_design(p, e, a, j, r[1, ], base, extra)
    fits[[j]] <- aw_regression(x, ys[[j]], train, valid, r[1, ])
  }
  fits
}

aw_fit_core <- function(p, training, recipes) {
  e <- aw_environment(p, training = which(training))
  if (any(recipes$engine != "regional")) e$reference <- aw_reference(p, which(training))
  origins <- aw_window(p$dates, training)
  arms <- split(recipes, recipes$arm)
  fits <- setNames(lapply(aw_targets, function(a) {
    base <- aw_base(p, e, a)
    complete <- aw_complete_local(p, e, a)
    lapply(arms, function(r) aw_arm(p, e, a, r, origins, base, complete))
  }), aw_targets)
  list(state = e$state, reference_state = e$reference$state, recipes = recipes, fits = fits)
}

fit_airport_weather <- function(weather_clean, training_end = max(as.Date(weather_clean$date)), policy = aw_policy) {
  if (!requireNamespace("glmnet", quietly = TRUE)) stop("Install the R package 'glmnet' to fit the model.")
  training_end <- as.Date(training_end)
  weather_clean$date <- as.Date(weather_clean$date)
  data <- weather_clean[weather_clean$date <= training_end, , drop = FALSE]
  stations <- sort(unique(as.character(data$airport)))
  if (!setequal(stations, aw_locations$airport)) stop("Training requires the project station network.")
  p <- aw_panel(data, stations)
  model <- aw_fit_core(p, rep(TRUE, length(p$dates)), policy)
  end <- max(p$dates)
  start <- min(as.Date(format(end, "%Y-01-01")), end - 14L)
  model$history <- data[data$date >= start, , drop = FALSE]
  model$stations <- stations
  model$training_end <- end
  class(model) <- "airport_weather_fit"
  model
}

# Interpolation is local to one station, temperature type and forecast origin.
# External stations retain their fitted missing-value rules.
aw_temperature_fills <- function(p, e, airport, origins, mode) {
  if (mode == "median") return(NULL)
  days <- outer(origins, 0:14, "-")
  calendar_gap <- matrix(!p$observed[days], nrow = length(origins))
  if (mode == "calendar" && !any(calendar_gap)) return(NULL)
  pieces <- vector("list", length(aw_types))
  for (j in seq_along(aw_types)) {
    raw <- matrix(e$temp[[j]][, airport][days], nrow = length(origins))
    missing <- !is.finite(raw)
    if (mode == "calendar") missing <- missing & calendar_gap
    if (!any(missing)) next
    normal <- drop(aw_harmonics(p$dates) %*% e$state$normals[[j]][, airport])
    replacement <- matrix(NA_real_, nrow(raw), ncol(raw),
                          dimnames = list(NULL, paste("local", aw_types[j], 0:14, sep = ".")))
    for (i in which(rowSums(missing) > 0)) {
      eligible <- missing[i, ]
      if (mode == "short_gaps") {
        runs <- rle(eligible)
        # Leave longer runs for the fitted median of each model input.
        eligible <- rep(runs$values & runs$lengths <= 2L, runs$lengths)
      }
      gaps <- which(eligible)
      if (!length(gaps)) next
      known <- which(is.finite(raw[i, ]))
      normal_at_gap <- normal[days[i, gaps]]
      filled <- if (length(known) >= 2L) {
        approx(known, raw[i, known], xout = gaps, rule = 2)$y
      } else if (length(known) == 1L) raw[i, known] else normal_at_gap
      replacement[i, gaps] <- filled - normal_at_gap
    }
    pieces[[j]] <- replacement
  }
  do.call(cbind, pieces)
}

aw_predict_panel <- function(model, p, ix, local_temperature_fill = "short_gaps") {
  e <- aw_environment(p, state = model$state)
  if (!is.null(model$reference_state)) e$reference <- aw_reference(p, integer(), model$reference_state)
  arms <- split(model$recipes, model$recipes$arm)
  out <- list()
  for (a in names(model$fits)) {
    base <- aw_base(p, e, a)
    local_fills <- aw_temperature_fills(p, e, a, ix, local_temperature_fill)
    for (id in names(arms)) {
      r <- arms[[id]]
      h <- r$lead[1]
      extra <- if (r$engine[1] == "regional") aw_extra(p, a, r[1, ]) else NULL
      pred <- matrix(NA_real_, length(ix), 3)
      for (j in 1:3) {
        fit <- model$fits[[a]][[id]][[j]]
        if (is.null(fit)) next
        design <- if (r$engine[1] == "regional") aw_design(p, e, a, j, r[1, ], base, extra) else
          aw_reference_design(p, e, a, j, h, r$engine[1] == "matched_reference")$x
        x <- design[ix, fit$columns, drop = FALSE]
        if (!is.null(local_fills) && r$engine[1] == "regional") {
          cols <- intersect(colnames(local_fills), colnames(x))
          for (col in cols) {
            take <- is.finite(local_fills[, col]) & !is.finite(x[, col])
            x[take, col] <- local_fills[take, col]
          }
        }
        pred[, j] <- fit$intercept + drop(aw_fill(x, fit$medians) %*% fit$beta)
        if (r$response[1] == "anomaly") {
          pred[, j] <- pred[, j] + drop(aw_harmonics(p$dates[ix] + h) %*% model$state$normals[[j]][, a])
        }
      }
      if (r$ordered[1]) pred <- aw_order(pred)
      if (r$midpoint[1] > 0) {
        w <- r$midpoint[1]
        pred[, 2] <- (1 - w) * pred[, 2] + w * (pred[, 1] + pred[, 3]) / 2
      }
      for (target in r$target) {
        out[[length(out) + 1L]] <- data.frame(airport = a, origin = p$dates[ix],
          forecast_date = p$dates[ix] + h, lead = h, target = target,
          prediction_F = pred[, match(target, aw_types)])
      }
    }
  }
  ans <- do.call(rbind, out)
  ans[order(ans$origin, ans$airport, ans$lead, match(ans$target, aw_types)), , drop = FALSE]
}

# Within each 15-day window, interpolate gaps of 1–2 days, using the nearest
# observation at an edge. For runs of 3+ days, use the fitted predictor medians.
predict.airport_weather_fit <- function(object, newdata = NULL, issue_dates = NULL, ...,
                                        local_temperature_fill = c("short_gaps", "median", "interpolate", "calendar")) {
  local_temperature_fill <- match.arg(local_temperature_fill)
  history <- object$history
  if (!is.null(newdata)) {
    if (!all(c("date", "airport") %in% names(newdata))) stop("New observations require date and airport columns.")
    newdata$date <- as.Date(newdata$date)
    if (anyNA(newdata$date) || anyNA(newdata$airport)) stop("New observations require nonmissing dates and airports.")
    if (anyDuplicated(newdata[c("airport","date")])) stop("Duplicate airport-date keys in newdata.")
    keys <- function(x) paste(x$airport, x$date)
    known <- match(keys(newdata), keys(history))
    for (name in setdiff(names(history), names(newdata))) newdata[[name]] <- history[[name]][known]
    history <- rbind(history[!keys(history) %in% keys(newdata), , drop = FALSE],
                     newdata[, names(history), drop = FALSE])
  }
  if (is.null(issue_dates)) issue_dates <- max(history$date)
  issue_dates <- sort(unique(as.Date(issue_dates)), na.last = TRUE)
  if (!length(issue_dates) || anyNA(issue_dates) || any(issue_dates < object$training_end)) {
    stop("Use forecast origins on or after the end of training.")
  }
  p <- aw_panel(history[history$date <= max(issue_dates), , drop = FALSE], object$stations,
                c(min(issue_dates)-14L, max(issue_dates)))
  i <- match(issue_dates, p$dates)
  aw_predict_panel(object, p, i, local_temperature_fill)
}

# The reference family uses 15 raw target lags, two other local temperature types,
# local weather today and yesterday, and national temperature/pressure departures.
aw_reference <- function(p, training, state = NULL) {
  m <- p$mat
  raw <- c(m[paste0(aw_types, ".TemperatureF")],
           list(pressure = m$Mean.Sea.Level.PressureIn, dew = m$Mean.DewPointF,
                humidity = m$Mean.Humidity, wind_u = m$Mean.Wind.SpeedMPH * m$wind_sin,
                wind_v = m$Mean.Wind.SpeedMPH * m$wind_cos, cloud = m$CloudCover,
                visibility = m$Mean.VisibilityMiles, precip = m$PrecipitationIn))
  basis <- cbind(1, aw_harmonics(p$dates, TRUE))
  if (is.null(state)) {
    state <- lapply(raw, function(mat) apply(mat, 2L, function(y) {
      use <- training[is.finite(y[training])]
      if (length(use) < 5) return(rep(NA_real_, 5))
      qr.coef(qr(basis[use, , drop = FALSE]), y[use])
    }))
  }
  residuals <- Map(function(x, b) x - basis %*% b, raw, state)
  list(state = state, residuals = residuals)
}

aw_reference_design <- function(p, e, a, j, h, controlled) {
  ref <- e$reference$residuals
  alt <- list(c(3,2), c(3,1), c(2,1))[[j]]
  raw <- p$mat
  pressure <- raw$Mean.Sea.Level.PressureIn[, a]
  local <- cbind(ref[[alt[1]]][, a], ref[[alt[2]]][, a], ref$pressure[, a],
                 pressure - aw_lag(pressure, 1),
                 sapply(ref[c("dew","humidity","wind_u","wind_v","cloud","visibility","precip")],
                        function(m) m[, a]),
                 sapply(raw[c("ev_rain","ev_snow","ev_fog","ev_thunder")], function(m) m[, a]))
  previous <- aw_lag(local[, -3, drop = FALSE], 1)
  recent <- do.call(cbind, lapply(0:14, function(k) aw_lag(e$temp[[j]][, a], k)))
  eligible <- complete.cases(recent, local, previous)
  for (k in seq_len(ncol(local))) {
    past <- sapply(2:14, function(lag) is.finite(aw_lag(local[, k], lag)[, 1]))
    eligible <- eligible & rowSums(past) > 0
  }
  external <- setdiff(aw_locations$airport, a)
  tp <- ref$Mean.TemperatureF[, external, drop = FALSE]
  bp <- ref$pressure[, setdiff(external, c("ORD","TTN")), drop = FALSE]
  net <- cbind(tp, tp - aw_lag(tp, 1), bp, bp - aw_lag(bp, 1))
  net[!is.finite(net)] <- 0
  calendar <- aw_harmonics(p$dates + h, TRUE)
  inputs <- cbind(recent, local, previous)
  if (controlled) {
    x <- cbind(calendar, inputs, net)
    free <- 1:4
  } else {
    x <- cbind(inputs, calendar, net)
    free <- ncol(inputs) + 1:4
  }
  list(x = x, free = free, eligible = eligible)
}

aw_reference_fit <- function(design, y, origins, r, lambdas) {
  x <- design$x[origins, , drop = FALSE]
  used <- if (r$engine == "reference") apply(x, 2, sd) > 0 else rep(TRUE, ncol(x))
  response <- y[origins]
  mu <- mean(response)
  sy <- sd(response)
  pf <- as.numeric(!seq_len(ncol(x)) %in% design$free)
  fit <- glmnet::glmnet(x[, used, drop = FALSE], (response - mu) / sy,
                        alpha = switch(r$method, Ridge = 0, ElasticNet = .5, Lasso = 1),
                        lambda = lambdas, standardize = TRUE, penalty.factor = pf[used],
                        type.gaussian = if (r$engine == "reference") "covariance" else "naive")
  if (fit$jerr != 0 || length(fit$lambda) != length(lambdas)) stop("Incomplete reference path.")
  list(fit = fit, used = used, mu = mu, sy = sy)
}

aw_reference_arm <- function(p, e, a, r, origins, complete_local) {
  fits <- setNames(vector("list", 3), aw_types)
  for (j in which(aw_types %in% r$target)) {
    recipe <- r[1, ]
    design <- aw_reference_design(p, e, a, j, recipe$lead, recipe$engine == "matched_reference")
    y <- e$temp[[j]][, a]
    valid <- if (recipe$engine == "reference") design$eligible[origins] else complete_local[origins] &
      complete.cases(sapply(e$temp, function(m) m[origins + recipe$lead, a]))
    use <- origins[valid & is.finite(y[origins + recipe$lead])]
    aligned <- rep(NA_real_, length(y))
    aligned[use] <- y[use + recipe$lead]
    f <- aw_reference_fit(design, aligned, use, recipe, aw_lambda_path(recipe))
    cf <- as.numeric(coef(f$fit, s = recipe$lambda))
    cols <- which(f$used)[cf[-1] != 0]
    fits[[j]] <- list(intercept = f$mu + f$sy * cf[1], columns = cols,
                      beta = f$sy * cf[-1][cf[-1] != 0],
                      medians = aw_medians(design$x[use, cols, drop = FALSE]))
  }
  fits
}

# Candidate construction. Start with the current forecast and test new external weather
# representations while retaining the local history and national temperature/pressure block.
aw_candidates <- function() {
  menu <- list()
  add <- function(h, id, scope, method, engine = "regional", legacy = FALSE) {
    r <- data.frame(lead = h, design = id, scope = scope, method = method, engine = engine,
      response = if (engine != "regional" || (h <= 2 && !legacy)) "raw" else "anomaly",
      local_change = h <= 2, remote_change = !grepl("no_change", id) && !(legacy && h >= 3),
      remove_moisture = grepl("no_moisture", id), legacy = legacy, ordered = engine == "regional" && (legacy || h >= 3),
      midpoint = if (legacy && h <= 2) c(.5,.25)[h] else 0)
    menu[[length(menu) + 1L]] <<- r
  }
  for (h in 1:5) {
    radius <- if (h == 1) "r1500" else "r3000"
    add(h, "existing", if (h <= 2) radius else "mean8", if (h == 4) "Ridge" else "Lasso", legacy = TRUE)
    for (method in c("Lasso","ElasticNet","Ridge")) {
      add(h, paste0("reference_", method), "all97", method, "reference")
    }
    if (h <= 2) {
      for (method in c("Lasso","ElasticNet")) {
        add(h, paste0("matched_reference_",method), "all97", method, "matched_reference")
        add(h, paste0("local_extra_",method), "local", method)
        add(h, paste0("all97_",method), "all97", method)
        add(h, paste0("radius_",method), radius, method)
      }
      add(h, "radius_no_change_ElasticNet", radius, "ElasticNet")
      add(h, "radius_no_moisture_ElasticNet", radius, "ElasticNet")
    } else for (scope in c("mean8","r1500","r3000","all97","mean_r1500","mean_r3000","mean_all97")) {
      add(h, paste0(scope,"_Lasso"), scope, "Lasso")
    }
  }
  do.call(rbind, menu)
}

aw_grid <- function(r) {
  if (r$legacy) return(c(.0176776695,.025,.0125,.8,.025)[r$lead])
  if (r$engine == "reference") return(10^seq(0, -4, length.out = 25))
  if (r$lead > 2) return(c(.16,.1,.07,.05,.03535534,.025,.01767767,.0125,.008838835,.00625,.004419417,.003125))
  grid <- c(.1,.07,.05,.03535534,.025,.01767767,.0125,.008838835,.00625,.004419417)
  if (r$engine == "matched_reference" || r$scope == "local") {
    grid <- c(grid,.003125,.002209709,.0015625,.001104854,.00078125,.000390625,.0001953125)
  }
  grid
}

aw_cv_design <- function(p, e, a, r, base, local_ok, train, test) {
  h <- r$lead
  grid <- aw_grid(r)
  response <- if (r$response == "raw") e$temp else e$anomaly
  obs <- sapply(e$temp, function(m) m[test+h, a])
  valid <- complete.cases(obs) & local_ok[test]
  complete_train <- local_ok[train] & complete.cases(sapply(e$temp, function(m) m[train+h, a]))
  if (r$engine == "regional") extra <- aw_extra(p, a, r)
  pred <- array(NA_real_, c(length(test), 3, length(grid)))
  for (j in 1:3) {
    y <- rep(NA_real_, length(p$dates))
    y[train] <- response[[j]][train+h, a]
    if (r$engine != "regional") {
      d <- aw_reference_design(p, e, a, j, h, r$engine == "matched_reference")
      ok <- if (r$engine == "reference") d$eligible[train] else complete_train
      use <- train[ok & is.finite(y[train])]
      fit <- aw_reference_fit(d, y, use, r, grid)
      # Noneligible test windows can contain missing local observations and are excluded from scoring.
      pred[valid,j,] <- fit$mu + fit$sy * predict(fit$fit, d$x[test[valid], fit$used, drop = FALSE])
    } else {
      x <- aw_design(p, e, a, j, r, base, extra)
      if (r$legacy) {
        r$lambda <- grid[1]
        fit <- aw_regression(x, y, train, rep(TRUE, length(y)), r)
        xt <- aw_fill(x[test, fit$columns, drop = FALSE], fit$medians)
        pred[,j,1] <- fit$intercept + drop(xt %*% fit$beta)
      } else {
        ok <- is.finite(y[train])
        if (r$response == "raw") ok <- ok & complete_train
        use <- train[ok]
        fill_rows <- if (r$response == "raw") use else train
        m <- aw_medians(x[fill_rows, , drop = FALSE])
        mu <- mean(y[use]); sy <- sd(y[use])
        pf <- rep(1, ncol(x))
        if (r$response == "raw") pf[1:4] <- 0
        fit <- glmnet::glmnet(aw_fill(x[use,,drop=FALSE],m), (y[use]-mu)/sy,
               alpha = if(r$method == "Lasso") 1 else .5, lambda = grid, penalty.factor = pf, type.gaussian = "naive")
        if (fit$jerr != 0 || length(fit$lambda) != length(grid)) stop("Incomplete regional CV path.")
        pred[,j,] <- mu + sy * predict(fit, aw_fill(x[test,,drop=FALSE],m))
      }
      if (r$response == "anomaly") {
        offset <- drop(aw_harmonics(p$dates[test]+h) %*% e$state$normals[[j]][,a])
        for (k in seq_along(grid)) pred[,j,k] <- pred[,j,k] + offset
      }
    }
  }
  do.call(rbind,lapply(seq_along(grid),function(k){
    z <- pred[valid,,k,drop=FALSE]
    dim(z) <- c(sum(valid),3L)
    if (r$ordered) z <- aw_order(z)
    if (r$midpoint > 0) z[,2] <- (1-r$midpoint)*z[,2] + r$midpoint*(z[,1]+z[,3])/2
    stopifnot(all(is.finite(z)))
    data.frame(lead=h,target=aw_types,model=r$design,lambda=grid[k],
               n=sum(valid),sse=colSums((z-obs[valid,,drop=FALSE])^2))
  }))
}

compare_airport_models <- function(weather_clean, years = 2005:2014, workers = 1L) {
  if (!requireNamespace("glmnet",quietly=TRUE)) stop("Install the R package 'glmnet' to run CV.")
  stations <- sort(unique(as.character(weather_clean$airport)))
  if (!setequal(stations,aw_locations$airport)) stop("CV requires the project station network.")
  p <- aw_panel(weather_clean, stations)
  years <- sort(unique(as.integer(years)))
  if (length(years)<3 || any(!years %in% as.integer(format(p$dates,"%Y")))) stop("Supply at least three observed fold years.")
  menu <- aw_candidates()
  all_days <- aw_window(p$dates,rep(TRUE,length(p$dates)))
  folds <- lapply(years,function(yr){
    message("Scoring held-out year ", yr)
    allow <- p$dates < as.Date(sprintf("%d-01-01",yr))-30 | p$dates > as.Date(sprintf("%d-12-31",yr))+30
    train <- aw_window(p$dates,allow)
    test <- all_days[format(p$dates[all_days],"%Y")==yr]
    e <- aw_environment(p,which(allow))
    e$reference <- aw_reference(p,which(allow))
    run <- function(a){
      base <- aw_base(p,e,a)
      local_ok <- aw_complete_local(p,e,a)
      do.call(rbind,lapply(seq_len(nrow(menu)),function(i)aw_cv_design(p,e,a,menu[i,],base,local_ok,train,test)))
    }
    ncores <- if (.Platform$OS.type=="windows") 1L else max(1L,as.integer(workers))
    res <- parallel::mclapply(aw_targets,run,mc.cores=ncores)
    if (!all(vapply(res,is.data.frame,logical(1)))) stop("A station fit failed.")
    z <- aggregate(cbind(n,sse)~lead+target+model+lambda,do.call(rbind,res),sum)
    data.frame(year=yr,z)
  })
  do.call(rbind,folds)
}

# Tune each family with paired annual losses. A positive gain favors the challenger.
select_airport_policy <- function(scores) {
  required <- c("year","lead","target","model","lambda","n","sse")
  if (!all(required %in% names(scores)) || any(!is.finite(scores$sse)) || any(scores$n<=0)) stop("Invalid CV scores.")
  if (anyDuplicated(scores[c("year","lead","target","model","lambda")])) stop("Duplicate CV score keys.")
  scores$mse <- scores$sse/scores$n
  menu <- aw_candidates()
  years <- sort(unique(scores$year))
  se <- function(x) sd(x)/sqrt(length(x))
  tune <- function(z){
    p <- aggregate(cbind(sse,n)~lambda,z,sum)
    p <- p[order(p$lambda,decreasing=TRUE),]
    p$mse <- p$sse/p$n
    best <- which.min(p$mse)
    annual <- sapply(p$lambda,function(l){
      a <- z[z$lambda==l,]
      a$mse[order(a$year)]
    })
    diff <- sweep(annual,1,annual[,best])
    k <- which(colMeans(diff)<=2*apply(diff,2,se))[1]
    data.frame(model=z$model[1],lambda=p$lambda[k],mse=p$mse[k],min_mse=p$mse[best])
  }
  rank <- function(z){
    tab <- do.call(rbind,lapply(split(z,z$model),tune))
    tab[order(tab$mse,tab$model),]
  }
  lookup <- function(z,w){
    a <- subset(z,model==w$model[1] & lambda==w$lambda[1])
    a[order(a$year),]
  }
  # Choose the lead-wide design by pooled daily CV MSE after tuning each penalty.
  shared <- function(z) rank(z)[1, , drop = FALSE]
  ranks <- decisions <- contrasts <- list()
  for(h in 1:5){
    z <- subset(scores,lead==h)
    if(!all(tapply(z$n,z[c("target","year")],function(x)length(unique(x))==1))) stop("Mismatched evaluation rows.")
    p <- aggregate(cbind(sse,n)~year+model+lambda,z,sum)
    p$mse <- p$sse/p$n
    common <- shared(p)
    annual_common <- lapply(years,function(y) shared(subset(p,year!=y)))
    tab <- rank(p)
    pair <- function(first,second,question){
      a <- lookup(p,subset(tab,model==first))
      b <- lookup(p,subset(tab,model==second))
      gain <- b$mse-a$mse
      data.frame(lead=h,question,challenger=first,reference=second,
        gain=sum(b$sse-a$sse)/sum(b$n),annual_se=se(gain),years_better=sum(gain>0),
        passes_two_se=mean(gain)>2*se(gain))
    }
    if(h<=2){
      for(method in c("Lasso","ElasticNet")){
        labels <- paste0(c("radius_","all97_","local_extra_","matched_reference_"),method)
        contrasts[[length(contrasts)+1L]] <- pair(labels[1],labels[3],"Add weather from individual external stations")
        contrasts[[length(contrasts)+1L]] <- pair(labels[1],labels[2],"Limit the external weather radius")
        contrasts[[length(contrasts)+1L]] <- pair(labels[1],labels[4],"Change the weather design at fixed regression family")
      }
      contrasts[[length(contrasts)+1L]] <- pair("radius_ElasticNet","radius_Lasso","Change the penalty family")
      contrasts[[length(contrasts)+1L]] <- pair("radius_ElasticNet","radius_no_change_ElasticNet","Keep external weather changes")
      contrasts[[length(contrasts)+1L]] <- pair("radius_ElasticNet","radius_no_moisture_ElasticNet","Keep external moisture")
    } else {
      for(scope in c("r1500","r3000","all97")){
        first <- paste0(scope,"_Lasso")
        contrasts[[length(contrasts)+1L]] <- pair(first,paste0("mean_",scope,"_Lasso"),"Use individual stations at the same range")
        contrasts[[length(contrasts)+1L]] <- pair(first,"existing","Replace the existing lead forecast")
        if(scope!="all97") contrasts[[length(contrasts)+1L]] <- pair(first,"all97_Lasso","Limit the external weather radius")
      }
    }
    for(t in aw_types){
      v <- subset(z,target==t)
      ranking <- rank(v)
      ranks[[length(ranks)+1L]] <- cbind(lead=h,target=t,ranking)
      winner <- ranking[1,]
      fixed <- lookup(v,common)
      best <- lookup(v,winner)
      gain <- fixed$mse-best$mse
      held <- do.call(rbind,lapply(seq_along(years),function(i){
        y <- years[i]
        choice <- rank(subset(v,year!=y))[1,]
        a <- lookup(subset(v,year==y),choice)
        b <- lookup(subset(v,year==y),annual_common[[i]])
        data.frame(choice=choice$model,gain=b$mse-a$mse)
      }))
      agree <- sum(held$choice==winner$model)
      adopt <- mean(gain)>2*se(gain) && mean(held$gain)>2*se(held$gain) && agree>=ceiling(.8*length(years))
      chosen <- if(adopt) winner else common
      decisions[[length(decisions)+1L]] <- data.frame(lead=h,target=t,shared=common$model,shared_lambda=common$lambda,
         cell_winner=winner$model,cell_lambda=winner$lambda,agreement=agree,years=length(years),
         gain_vs_shared=mean(gain),annual_se=se(gain),omitted_gain=mean(held$gain),omitted_se=se(held$gain),
         specialize=adopt,design=chosen$model,lambda=chosen$lambda,
         mse=sum(lookup(v,chosen)$sse)/sum(best$n))
    }
  }
  decisions <- do.call(rbind,decisions)
  policy <- merge(decisions[c("lead","target","design","lambda")],menu,by=c("lead","design"),sort=FALSE)
  policy <- policy[order(policy$lead,match(policy$target,aw_types)),]
  key <- paste(policy$lead,policy$design,policy$lambda)
  policy$arm <- match(key,unique(key))
  # Spatial designs and penalties were selected with 14 days before fixing 15 for final fitting.
  policy$local_history_days <- 15L
  list(policy=policy,decisions=decisions,comparisons=do.call(rbind,contrasts),rankings=do.call(rbind,ranks))
}

# Run the complete path from cleaned observations through selection and full-data fitting.
# To inspect selection without refitting, use compare_airport_models() then select_airport_policy().
search_and_fit_airport_weather <- function(weather_clean, years=2005:2014, workers=1L) {
  scores <- compare_airport_models(weather_clean, years, workers)
  selection <- select_airport_policy(scores)
  model <- fit_airport_weather(weather_clean, policy=selection$policy)
  list(model=model, selection=selection, scores=scores)
}
# Refit the frozen specification in each held-year fold. Return compact score summaries.
score_airport_policy <- function(weather_clean, recipes = aw_policy, years = 2005:2014) {
  stations <- sort(unique(as.character(weather_clean$airport)))
  p <- aw_panel(weather_clean, stations)
  temps <- unname(p$mat[paste0(aw_types, ".TemperatureF")])
  local_ok <- setNames(lapply(aw_targets, function(a) aw_complete_local(p, list(temp = temps), a)), aw_targets)
  all_origins <- aw_window(p$dates, rep(TRUE, length(p$dates)))
  fold_scores <- lapply(years, function(y) {
    first <- as.Date(sprintf("%d-01-01", y))
    last <- as.Date(sprintf("%d-12-31", y))
    allowed <- p$dates < first - 30 | p$dates > last + 30
    fit <- aw_fit_core(p, allowed, recipes)
    test <- all_origins[p$dates[all_origins] >= first & p$dates[all_origins] <= last]
    prediction <- aw_predict_panel(fit, p, test)
    prediction$actual <- NA_real_
    for (a in aw_targets) {
      for (h in 1:5) {
        valid <- local_ok[[a]][test] & complete.cases(sapply(temps, function(m) m[test + h, a]))
        for (j in seq_along(aw_types)) {
          rows <- which(prediction$airport == a & prediction$lead == h & prediction$target == aw_types[j])
          k <- match(prediction$origin[rows], p$dates[test])
          prediction$actual[rows[valid[k]]] <- temps[[j]][test[k[valid[k]]] + h, a]
        }
      }
    }
    z <- prediction[is.finite(prediction$actual), ]
    stopifnot(all(is.finite(z$prediction_F)))
    z$n <- 1L
    z$error <- z$actual - z$prediction_F
    z$sse <- z$error^2
    by <- function(df, schedule) {
      ans <- aggregate(cbind(n, sse, error) ~ lead + target, df, sum)
      data.frame(year = y, schedule = schedule, ans)
    }
    rbind(by(z, "Daily"), by(z[format(z$origin, "%d") == "15", ], "Day 15"))
  })
  do.call(rbind, fold_scores)
}
