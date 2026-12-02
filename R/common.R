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
