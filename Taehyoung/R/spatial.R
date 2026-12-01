# Inputs from other airports (Steps 4-6). Source after R/common.R.

coords <- read.csv("../Rumi/common_design/resources/coordinates.csv") |>
  select(airport = code, lat, lon) |>
  # AIY is blank in this file; values from OurAirports (as in Qingyuan's airport_metadata.csv)
  mutate(lat = if_else(airport == "AIY", 39.360001, lat),
         lon = if_else(airport == "AIY", -74.4561, lon))
stopifnot(!anyNA(coords$lat), !anyNA(coords$lon))

# Daily values at all 98 airports: one row per date, one column per airport
wide_matrix <- function(variable, data = weather_clean) {
  m <- data |>
    select(date, airport, value = all_of(variable)) |>
    pivot_wider(names_from = airport, values_from = value) |>
    arrange(date)
  as.matrix(select(m, -date))
}
raw_temp  <- wide_matrix("Mean.TemperatureF")
raw_press <- wide_matrix("Mean.Sea.Level.PressureIn")
raw_press[, c("TTN", "ORD")] <- NA                 # long gaps: left out
airports  <- colnames(raw_temp)
coords    <- coords[match(airports, coords$airport), ]
has_press <- !airports %in% c("TTN", "ORD")

# Departures from each airport's seasonal curve, fitted on the `use` days
season_x <- with(list(d = as.integer(format(all_dates, "%j"))),
                 cbind(1, sin(omega * d), cos(omega * d), sin(2 * omega * d), cos(2 * omega * d)))
departures <- function(raw, use = rep(TRUE, nrow(raw))) {
  for (j in seq_len(ncol(raw))) {
    ok <- use & !is.na(raw[, j])
    raw[, j] <- raw[, j] - drop(season_x %*% qr.coef(qr(season_x[ok, ]), raw[ok, j]))
  }
  raw
}
fill_zero  <- function(m) replace(m, is.na(m), 0)   # missing = normal for that day
day_change <- function(m) rbind(NA, m[-1, ] - m[-nrow(m), ])

dep_temp  <- departures(raw_temp)
dep_press <- departures(raw_press)
chg_temp  <- fill_zero(day_change(dep_temp))
chg_press <- fill_zero(day_change(dep_press))
dep_temp  <- fill_zero(dep_temp)
dep_press <- fill_zero(dep_press)

# Distance (km) and bearing (degrees from north) from airport a to airports b
rad <- pi / 180
distance_km <- function(a, b) {
  la1 <- coords$lat[a] * rad; la2 <- coords$lat[b] * rad; dl <- (coords$lon[b] - coords$lon[a]) * rad
  6371 * 2 * asin(sqrt(sin((la2 - la1) / 2)^2 + cos(la1) * cos(la2) * sin(dl / 2)^2))
}
bearing <- function(a, b) {
  la1 <- coords$lat[a] * rad; la2 <- coords$lat[b] * rad; dl <- (coords$lon[b] - coords$lon[a]) * rad
  (atan2(sin(dl) * cos(la2), cos(la1) * sin(la2) - sin(la1) * cos(la2) * cos(dl)) / rad) %% 360
}
band_mean <- function(m, cols) if (length(cols) > 0) rowMeans(m[, cols, drop = FALSE]) else rep(0, nrow(m))

# Step 4 inputs for each target airport and date
build_spatial <- function() {
  bind_rows(lapply(target_airports, function(a) {
    i      <- match(a, airports)
    others <- setdiff(seq_along(airports), i)
    dist   <- distance_km(i, others)
    near_t <- others[order(dist)][1:10]
    with_p <- others[has_press[others]]
    near_p <- with_p[order(distance_km(i, with_p))][1:10]
    f <- list(origin = all_dates, airport = a)

    # G. Nearest airports
    for (k in 1:10) {
      f[[paste0("n", k, "_t")]]  <- dep_temp[, near_t[k]]
      f[[paste0("n", k, "_tc")]] <- chg_temp[, near_t[k]]
      f[[paste0("n", k, "_p")]]  <- dep_press[, near_p[k]]
      f[[paste0("n", k, "_pc")]] <- chg_press[, near_p[k]]
    }

    # I. Pressure gradient: plane through the target and its 5 nearest airports
    sites <- c(i, near_p[1:5])
    east  <- (coords$lon[sites] - coords$lon[i]) * cos(coords$lat[i] * rad) * 111.32 / 100
    north <- (coords$lat[sites] - coords$lat[i]) * 110.57 / 100
    A <- cbind(1, east, north)
    W <- solve(crossprod(A), t(A))           # rows 2-3: slope per 100 km east and north
    f$grad_E     <- drop(dep_press[, sites] %*% W[2, ])
    f$grad_N     <- drop(dep_press[, sites] %*% W[3, ])
    f$grad_E_chg <- drop(chg_press[, sites] %*% W[2, ])
    f$grad_N_chg <- drop(chg_press[, sites] %*% W[3, ])

    # H. Upwind airports: west of the target, averaged in distance bands
    west  <- between(bearing(i, others), 225, 315)
    bands <- list(c(0, 750), c(750, 1500), c(1500, 3000))
    for (j in 1:3) {
      in_band   <- others[west & dist >= bands[[j]][1] & dist < bands[[j]][2]]
      in_band_p <- in_band[has_press[in_band]]
      f[[paste0("up", j, "_t")]]  <- band_mean(dep_temp, in_band)
      f[[paste0("up", j, "_tc")]] <- band_mean(chg_temp, in_band)
      f[[paste0("up", j, "_p")]]  <- band_mean(dep_press, in_band_p)
      f[[paste0("up", j, "_pc")]] <- band_mean(chg_press, in_band_p)
    }
    as_tibble(f)
  }))
}

# J. National components, fitted on the `use` days only (a fold's training days)
national_components <- function(use = rep(TRUE, length(all_dates)), n_max = 16) {
  dt <- departures(raw_temp, use)
  dp <- departures(raw_press, use)[, has_press]
  mats <- list(t = fill_zero(dt), tc = fill_zero(day_change(dt)),
               p = fill_zero(dp), pc = fill_zero(day_change(dp)))
  do.call(cbind, lapply(names(mats), function(name) {
    pca <- prcomp(mats[[name]][use, ], center = TRUE, scale. = TRUE)
    s   <- scale(mats[[name]], pca$center, pca$scale) %*% pca$rotation[, 1:n_max]
    colnames(s) <- paste0("pc_", name, 1:n_max)
    s
  }))
}
pc_names <- function(n) as.vector(outer(c("pc_t", "pc_tc", "pc_p", "pc_pc"), 1:n, paste0))

near_terms     <- function(k) as.vector(outer(paste0("n", 1:k), c("_t", "_tc", "_p", "_pc"), paste0))
gradient_terms <- c("grad_E", "grad_N", "grad_E_chg", "grad_N_chg")
upwind_terms   <- as.vector(outer(paste0("up", 1:3), c("_t", "_tc", "_p", "_pc"), paste0))
