# Step 7 check: average the Step 5 model and the more-weather model (fixed weights 1/2).
# One decision for each group of leads with our 2-SE rule, against the more-weather model.
# Needs results/step5_forecasts.rds, step7_weather.rds and step7_weather_forecasts.rds,
# and final_models.rds from step7_weather.R.  Saves results/step7_average.rds and
# records the averaged leads in final_models.rds.
suppressMessages({
  library(dplyr)
  library(tidyr)
})
source("R/helpers.R")

s7w     <- readRDS("results/step7_weather.rds")
current <- readRDS("results/step5_forecasts.rds")
weather <- readRDS("results/step7_weather_forecasts.rds")
key     <- \(d) paste(d$origin, d$airport, d$target, d$lead)
weather <- weather[match(key(current), key(weather)), ]
average <- mutate(current, pred = (current$pred + weather$pred) / 2)

cells <- make_cells(bind_rows(mutate(current, method = "Step 5 model"),
                              mutate(weather, method = "More weather"),
                              mutate(average, method = "Average")))

groups <- s7w$groups
check <- bind_rows(lapply(names(groups), \(gname) {
  bind_rows(lapply(c(0, groups[[gname]]), \(h) {
    cl <- filter(cells, lead %in% (if (h == 0) groups[[gname]] else h))
    bind_cols(tibble(group = gname, lead = if (h == 0) "All in group" else as.character(h)),
              compare(cl, "More weather", "Average"))
  }))
}))
# Averaging is an option only where the more-weather model was adopted
use_average <- sapply(names(groups), \(gname) s7w$use_weather[[gname]] &&
  check$decision[check$group == gname & check$lead == "All in group"] == "keep new terms")

# Day-15 check: yearly day-15 MSE differences
day15 <- bind_rows(lapply(names(groups), \(gname) {
  y <- cells |>
    filter(lead %in% groups[[gname]]) |>
    group_by(method, year) |>
    summarise(mse = sum(sse15) / sum(n15), .groups = "drop") |>
    pivot_wider(names_from = method, values_from = mse)
  g <- y$`More weather` - y$Average
  tibble(group = gname, gain = mean(g), se = sd(g) / sqrt(length(g)), years_better = sum(g > 0))
}))

# Final forecasts: for each group, the Step 5 model, the more-weather model or the average
final_fc <- current
for (gname in names(groups)) {
  k <- current$lead %in% groups[[gname]]
  if (use_average[[gname]])        final_fc$pred[k] <- average$pred[k]
  else if (s7w$use_weather[[gname]]) final_fc$pred[k] <- weather$pred[k]
}
cells <- bind_rows(cells, make_cells(mutate(final_fc, method = "Final model")))

final <- readRDS("final_models.rds")
final$average_leads <- unlist(groups[use_average], use.names = FALSE)
if (length(final$average_leads) > 0) {
  stopifnot(!is.null(final$models_step5),
            identical(sapply(final$models, \(m) paste(m$airport, m$target, m$lead)),
                      sapply(final$models_step5, \(m) paste(m$airport, m$target, m$lead))))
}
saveRDS(final, "final_models.rds")

saveRDS(list(cells = cells, check = check, use_average = use_average, day15 = day15, groups = groups),
        "results/step7_average.rds")
print(score(cells, lead), n = 25)
print(check)
print(day15)
print(use_average)
cat("Step 7 (average) done\n")
