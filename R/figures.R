# Figures for slides.qmd. Reads data and saved results only; fits no models.
# Run from the top folder:  Rscript R/figures.R   (saves PDFs in figures/)
suppressMessages({
  library(dplyr)
  library(ggplot2)
})
dir.create("figures", showWarnings = FALSE)

load("data.rda")                          # weather_clean
coords <- read.csv("coordinates.csv")     # code, name, lat, lon for the 98 airports
source("R/helpers.R")                     # score(), compare()
results_dir <- "results"

target_airports <- c("ABQ", "ATL", "BOS", "DEN", "DFW", "DLH", "DTW", "EYW",
                     "IAD", "LAN", "LAX", "SEA", "SFO", "SLC", "TVC")

# Colors and theme shared by all figures
ink    <- "#191919"   # main text
ink2   <- "#666666"   # secondary text, axes
rule   <- "#e5e5e5"   # grid lines, map borders
accent <- "#257de0"   # the series we want the eye on
muted  <- "#9c9c9c"   # everything else

theme_slides <- theme_minimal(base_size = 12) +
  theme(text = element_text(color = ink),
        axis.text = element_text(color = ink2),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = rule, linewidth = 0.3),
        legend.position = "top",
        legend.justification = "left",
        plot.title.position = "plot")

save_figure <- function(plot, name, width = 6.3, height = 3.4) {
  ggsave(file.path("figures", paste0(name, ".pdf")), plot, width = width, height = height,
         device = cairo_pdf)   # cairo handles symbols such as λ and °
}

# 1. The 98 airports, with the 15 targets marked ------------------------------
states <- map_data("state")
airports <- coords |>
  mutate(role = if_else(code %in% target_airports, "Target airport (15)", "Other airport (83)"),
         # Labels go above the point, except LAN (left) and DTW (right), which are close together
         hjust = case_when(code == "LAN" ~ 1.25, code == "DTW" ~ -0.25, TRUE ~ 0.5),
         vjust = if_else(code %in% c("LAN", "DTW"), 0.5, -0.9))

map_plot <- ggplot() +
  geom_polygon(data = states, aes(long, lat, group = group),
               fill = "white", color = rule, linewidth = 0.3) +
  geom_point(data = filter(airports, role != "Target airport (15)"),
             aes(lon, lat, color = role), size = 1.6) +
  geom_point(data = filter(airports, role == "Target airport (15)"),
             aes(lon, lat, color = role), size = 2.6) +
  geom_text(data = filter(airports, role == "Target airport (15)"),
            aes(lon, lat, label = code, hjust = hjust, vjust = vjust),
            size = 3.3, color = ink, fontface = "bold") +
  scale_color_manual(values = c("Target airport (15)" = accent, "Other airport (83)" = muted),
                      breaks = c("Target airport (15)", "Other airport (83)"), name = NULL) +
  coord_quickmap() +
  theme_void(base_size = 12) +
  theme(legend.position = "top", legend.justification = "left",
        text = element_text(color = ink))
save_figure(map_plot, "airports_map")

# 2. Real or error: two sudden temperature changes (raw data) -----------------
load("weather.rda")                       # weather (raw, wide)
raw_dates <- as.Date(rownames(weather))
raw_series <- function(airport, variable, from, to) {
  tibble(date = raw_dates, value = weather[[paste0(airport, "_", variable)]]) |>
    filter(date >= as.Date(from), date <= as.Date(to))
}

# (a) Error: FLG's Min drops to 19F for one day in June; the Mean does not follow
flg <- bind_rows(
  mutate(raw_series("FLG", "Max.TemperatureF", "2006-06-01", "2006-06-13"), series = "Max"),
  mutate(raw_series("FLG", "Min.TemperatureF", "2006-06-01", "2006-06-13"), series = "Min"))
flg_bad <- filter(flg, series == "Min", date == as.Date("2006-06-07"))

error_plot <- ggplot(flg, aes(date, value, group = series)) +
  geom_line(color = muted, linewidth = 0.8) +
  geom_point(color = muted, size = 1.6) +
  geom_point(data = flg_bad, color = accent, fill = "white", shape = 21, stroke = 1.2, size = 3) +
  annotate("text", x = flg_bad$date + 0.4, y = flg_bad$value,
           label = "Min 19°F: error", hjust = 0, size = 3.6, color = ink) +
  annotate("text", x = as.Date("2006-06-01"), y = c(88, 58), label = c("Max", "Min"),
           hjust = 0, size = 3.6, color = ink2) +
  scale_x_date(date_breaks = "4 days", date_labels = "%b %d") +
  scale_y_continuous(limits = c(15, 95)) +
  labs(x = NULL, y = "Temperature (°F)", subtitle = "Error: FLG, June 2006") +
  theme_slides

# (b) Real: a one-day warm spike at three nearby Michigan airports (a front)
michigan <- bind_rows(lapply(c("LAN", "GRR", "FNT"), \(a)
  mutate(raw_series(a, "Max.TemperatureF", "2008-04-06", "2008-04-16"), airport = a)))
real_plot <- ggplot(michigan, aes(date, value, color = airport)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.6) +
  annotate("text", x = as.Date("2008-04-11"), y = 82, label = "same day at all three",
           size = 3.6, color = ink) +
  scale_color_manual(values = c(LAN = "#257de0", GRR = "#f47230", FNT = "#00b894"),
                      breaks = c("LAN", "GRR", "FNT"), name = NULL) +
  scale_x_date(date_breaks = "4 days", date_labels = "%b %d") +
  scale_y_continuous(limits = c(15, 95)) +
  labs(x = NULL, y = NULL, subtitle = "Real: Michigan, April 2008 (Max)") +
  theme_slides +
  theme(legend.position = c(0.02, 0.02), legend.justification = c(0, 0),
        legend.direction = "horizontal", legend.background = element_rect(fill = "white", color = NA))

save_figure(patchwork::wrap_plots(error_plot, real_plot, nrow = 1), "real_or_error", height = 2.9)

# 3. Where the data is missing: share of NA by variable and year (cleaned data) --
missing_vars <- c("Temperature" = "Mean.TemperatureF", "Dew point" = "Mean.DewPointF",
                  "Humidity" = "Mean.Humidity", "Pressure" = "Mean.Sea.Level.PressureIn",
                  "Visibility" = "Mean.VisibilityMiles", "Wind speed" = "Mean.Wind.SpeedMPH",
                  "Gust" = "Max.Gust.SpeedMPH", "Precipitation" = "PrecipitationIn",
                  "Cloud cover" = "CloudCover", "Wind direction" = "WindDirDegrees",
                  "Events" = "ev_rain")
missing_share <- weather_clean |>
  mutate(year = format(date, "%Y")) |>
  group_by(year) |>
  summarize(across(all_of(unname(missing_vars)), \(x) 100 * mean(is.na(x)))) |>
  tidyr::pivot_longer(-year, names_to = "column", values_to = "pct") |>
  mutate(variable = names(missing_vars)[match(column, missing_vars)])
# Most-missing variable on top, temperature (the target) at the bottom
row_order <- missing_share |>
  group_by(variable) |>
  summarize(total = mean(pct)) |>
  arrange(total) |>
  pull(variable)

missing_plot <- ggplot(missing_share, aes(year, factor(variable, levels = row_order), fill = pct)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = if_else(pct < 0.05, "0", sprintf("%.1f", pct)),
                color = pct > 10), size = 2.9) +
  scale_fill_gradientn(colors = c("#ffffff", "#cce3fd", "#6aabf1", "#1b64be", "#0e3d7e"),
                       values = c(0, 0.02, 0.15, 0.5, 1), limits = c(0, 21),
                       name = "% missing") +
  scale_color_manual(values = c(`FALSE` = ink, `TRUE` = "white"), guide = "none") +
  scale_x_discrete(labels = \(y) paste0("'", substr(y, 3, 4))) +
  labs(x = NULL, y = NULL) +
  theme_slides +
  theme(panel.grid.major = element_blank(), legend.position = "none")
save_figure(missing_plot, "missing_by_year", width = 4.1, height = 3.4)

# 4. Scoring: the forecast window (15 days in, 5 days out) ---------------------
# Row 1 is the task (start day = the 15th); rows 2-4 slide the same window along.
window_rows <- tibble(row = c("Day-15 score\n(the task)", "All start days", " ", "  "),
                      start = c(15, 9, 10, 11))
window_days <- window_rows |>
  rowwise() |>
  reframe(row, start, day = (start - 14):(start + 5)) |>
  mutate(part = case_when(day < start ~ "Input (15 days)",
                          day == start ~ "Input (15 days)",
                          TRUE ~ "Forecast (leads 1-5)"),
         row = factor(row, levels = rev(window_rows$row)))
window_plot <- ggplot(window_days, aes(day, row)) +
  geom_tile(aes(fill = part), color = "white", linewidth = 0.8, height = 0.7) +
  geom_tile(data = filter(window_days, day == start), fill = NA, color = ink,
            linewidth = 0.6, height = 0.7) +
  geom_text(data = filter(window_days, day > start), aes(label = day - start),
            size = 3, color = "white") +
  annotate("text", x = 15, y = 4.62, label = "start day", size = 3.4, color = ink, vjust = 0) +
  scale_fill_manual(values = c("Input (15 days)" = "#c8c8c8", "Forecast (leads 1-5)" = accent),
                    breaks = c("Input (15 days)", "Forecast (leads 1-5)"), name = NULL) +
  scale_x_continuous(breaks = c(1, 5, 10, 15, 20, 25), name = "Day of the month") +
  coord_cartesian(xlim = c(-5, 26), ylim = c(0.6, 4.9), clip = "off") +
  labs(y = NULL) +
  theme_slides +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(color = ink))
save_figure(window_plot, "score_windows", height = 2.6)

# 5. Scoring: leave one year out, with a 30-day gap (2010 held out) -----------
cv_days <- tibble(date = seq(as.Date("2008-07-01"), as.Date("2012-06-30"), by = "day")) |>
  mutate(role = case_when(format(date, "%Y") == "2010" ~ "Held out: scored",
                          date >= as.Date("2009-12-02") & date <= as.Date("2011-01-30") ~ "Gap: not used",
                          TRUE ~ "Training"),
         role = factor(role, levels = c("Training", "Gap: not used", "Held out: scored")))
cv_plot <- ggplot(cv_days, aes(date, 1, fill = role)) +
  geom_tile(height = 0.5) +
  annotate("text", x = as.Date("2009-11-15"), y = 1.45, label = "30 days", size = 3.4, hjust = 1, color = ink) +
  annotate("text", x = as.Date("2011-02-15"), y = 1.45, label = "30 days", size = 3.4, hjust = 0, color = ink) +
  scale_fill_manual(values = c("Training" = "#c8c8c8", "Gap: not used" = "#f2f2f2",
                               "Held out: scored" = accent), name = NULL) +
  scale_x_date(date_breaks = "1 year", date_labels = "Jan %Y") +
  scale_y_continuous(limits = c(0.6, 1.6)) +
  labs(x = NULL, y = NULL) +
  theme_slides +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())
save_figure(cv_plot, "score_cv", height = 1.6)

# 6. Scoring: yearly MSE under the two scores (Step 1 baseline regression) -----
s1 <- readRDS(file.path(results_dir, "step1.rds"))
yearly <- s1$cells |>
  group_by(method, year) |>
  summarize(`All start days` = sum(sse) / sum(n), `Day 15 only` = sum(sse15) / sum(n15),
            .groups = "drop")
noise_plot <- yearly |>
  filter(method == "Baseline regression") |>
  tidyr::pivot_longer(c(`All start days`, `Day 15 only`), names_to = "score", values_to = "mse") |>
  ggplot(aes(year, mse, color = score)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  scale_color_manual(values = c("All start days" = accent, "Day 15 only" = "#f47230"), name = NULL) +
  scale_x_continuous(breaks = seq(2005, 2014, 3)) +
  labs(x = NULL, y = "MSE in that year") +
  theme_slides
save_figure(noise_plot, "score_noise", width = 3.5, height = 3.0)

# 7. Scoring: compare() pairs the two methods year by year ---------------------
pair <- yearly |>
  filter(method %in% c("15-day mean", "Baseline regression")) |>
  select(method, year, mse = `All start days`)
pair_gain <- pair |>
  tidyr::pivot_wider(names_from = method, values_from = mse) |>
  mutate(gain = `15-day mean` - `Baseline regression`)
pair_left <- ggplot(pair, aes(year, mse, color = method)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  scale_color_manual(values = c("15-day mean" = muted, "Baseline regression" = accent),
                      name = NULL) +
  scale_x_continuous(breaks = seq(2005, 2014, 3)) +
  scale_y_continuous(limits = c(45, 75)) +
  labs(x = NULL, y = "MSE in that year", subtitle = "1. Score each year") +
  theme_slides
pair_right <- ggplot(pair_gain, aes(year, gain)) +
  geom_col(fill = accent, width = 0.6) +
  geom_hline(yintercept = mean(pair_gain$gain), color = ink, linewidth = 0.5, linetype = "dashed") +
  annotate("text", x = 2014.6, y = mean(pair_gain$gain) + 1.3,
           label = sprintf("mean %.1f", mean(pair_gain$gain)), hjust = 1, size = 3.4, color = ink) +
  scale_x_continuous(breaks = seq(2005, 2014, 3)) +
  scale_y_continuous(limits = c(0, 15)) +
  labs(x = NULL, y = "Gain (lower MSE)", subtitle = "2. Gain in each year") +
  theme_slides
save_figure(patchwork::wrap_plots(pair_left, pair_right, nrow = 1), "score_compare", height = 2.8)

# 8. Step 1: MSE by lead for the two rules and the baseline regression ---------
step1_methods <- c("Persistence", "15-day mean", "Baseline regression")
step1_colors <- c("Persistence" = "#f47230", "15-day mean" = muted, "Baseline regression" = accent)
step1_lead <- score(filter(s1$cells, method %in% step1_methods), lead) |>
  mutate(method = factor(method, levels = step1_methods))
step1_lead_plot <- ggplot(step1_lead, aes(lead, mse, color = method)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  scale_color_manual(values = step1_colors, name = NULL) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Lead (days ahead)", y = "MSE (°F²)") +
  theme_slides +
  theme(legend.direction = "vertical")
save_figure(step1_lead_plot, "step1_lead", width = 3.3, height = 3.2)

# 9. Step 1: weights of the regression for the daily mean (all ten years) ----
step1_weights <- s1$fit_mean |>
  filter(term != "(Intercept)") |>
  mutate(days_before = as.integer(sub("lag", "", term)))
step1_weights_plot <- ggplot(step1_weights, aes(days_before, estimate)) +
  geom_hline(yintercept = 0, color = muted, linewidth = 0.4) +
  geom_col(fill = accent, width = 0.7) +
  facet_wrap(~ lead, nrow = 1, labeller = labeller(lead = \(x) paste("Lead", x))) +
  scale_x_continuous(breaks = c(0, 7, 14)) +
  labs(x = "Days before the start day (0 = start day)", y = "Weight") +
  theme_slides +
  theme(panel.grid.major.x = element_blank())
save_figure(step1_weights_plot, "step1_weights", height = 2.3)

# 10. Step 1: residuals against the day of the year at four airports ----------
example_airports <- c(DLH = "Duluth (DLH)", DEN = "Denver (DEN)",
                      SFO = "San Francisco (SFO)", EYW = "Key West (EYW)")
step1_resid_plot <- s1$resid |>
  mutate(airport = factor(example_airports[airport], levels = example_airports)) |>
  ggplot(aes(day_of_year, residual)) +
  geom_point(color = "#c8c8c8", size = 0.3, alpha = 0.5) +
  geom_hline(yintercept = 0, color = ink2, linewidth = 0.4) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = accent, linewidth = 1) +
  facet_wrap(~ airport, nrow = 1) +
  scale_x_continuous(breaks = c(1, 91, 182, 274), labels = c("Jan", "Apr", "Jul", "Oct")) +
  coord_cartesian(ylim = c(-20, 20)) +
  labs(x = "Day of the year (target day)", y = "Residual (°F)") +
  theme_slides
save_figure(step1_resid_plot, "step1_residuals", height = 2.3)

# 11. Step 2: what the harmonics do (seasonal curves at two target airports) --
omega <- 2 * pi / 365.25
cycle_airports <- c(DLH = "Duluth (DLH): large cycle", SFO = "San Francisco (SFO): small, asymmetric")
cycles <- weather_clean |>
  filter(airport %in% names(cycle_airports), !is.na(Mean.TemperatureF)) |>
  mutate(d = as.integer(format(date, "%j")))
cycle_curves <- bind_rows(lapply(names(cycle_airports), \(a) {
  x  <- filter(cycles, airport == a)
  f1 <- lm(Mean.TemperatureF ~ sin(omega * d) + cos(omega * d), data = x)
  f2 <- lm(Mean.TemperatureF ~ sin(omega * d) + cos(omega * d) + sin(2 * omega * d) + cos(2 * omega * d), data = x)
  grid <- tibble(d = 1:366)
  bind_rows(mutate(grid, temp = predict(f1, grid), curve = "1st harmonic"),
            mutate(grid, temp = predict(f2, grid), curve = "1st + 2nd harmonic")) |>
    mutate(airport = a)
}))
cycle_means <- cycles |>
  group_by(airport, d) |>
  summarize(temp = mean(Mean.TemperatureF), .groups = "drop")
label_cycle <- \(x) factor(cycle_airports[x], levels = cycle_airports)
harmonics_plot <- ggplot(mapping = aes(d, temp)) +
  geom_point(data = mutate(cycle_means, airport = label_cycle(airport)), color = "#c8c8c8", size = 0.6) +
  geom_line(data = mutate(cycle_curves, airport = label_cycle(airport),
                          curve = factor(curve, levels = c("1st harmonic", "1st + 2nd harmonic"))),
            aes(color = curve, linetype = curve), linewidth = 0.9) +
  facet_wrap(~ airport, nrow = 1, scales = "free_y") +
  scale_color_manual(values = c("1st harmonic" = ink2, "1st + 2nd harmonic" = accent), name = NULL) +
  scale_linetype_manual(values = c("1st harmonic" = "dashed", "1st + 2nd harmonic" = "solid"), name = NULL) +
  scale_x_continuous(breaks = c(1, 91, 182, 274), labels = c("Jan", "Apr", "Jul", "Oct")) +
  labs(x = NULL, y = "Daily mean (°F)") +
  theme_slides
save_figure(harmonics_plot, "step2_harmonics", height = 2.6)

# 12. Step 2: residual trends before (M0) and after (M4) ---------------------
s2 <- readRDS(file.path(results_dir, "step2.rds"))
step2_resid_plot <- s2$resid |>
  tidyr::pivot_longer(c(M0, M4), names_to = "model", values_to = "residual") |>
  mutate(model = factor(model, levels = c("M0", "M4"),
                        labels = c("M0: no season (Step 1)", "M4: each airport's own cycle")),
         airport = factor(example_airports[airport], levels = example_airports)) |>
  ggplot(aes(day_of_year, residual, color = model)) +
  geom_hline(yintercept = 0, color = ink2, linewidth = 0.4) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, linewidth = 1) +
  facet_wrap(~ airport, nrow = 1) +
  scale_color_manual(values = c("M0: no season (Step 1)" = muted, "M4: each airport's own cycle" = accent),
                      name = NULL) +
  scale_x_continuous(breaks = c(1, 91, 182, 274), labels = c("Jan", "Apr", "Jul", "Oct")) +
  labs(x = "Day of the year (target day)", y = "Residual trend (°F)") +
  theme_slides
save_figure(step2_resid_plot, "step2_residuals", height = 2.5)

# 13. Step 3: what "departure from normal" means (pressure at DEN, 2010) -------
den <- weather_clean |>
  filter(airport == "DEN") |>
  mutate(d = as.integer(format(date, "%j")))
den_fit <- lm(Mean.Sea.Level.PressureIn ~ sin(omega * d) + cos(omega * d) +
                sin(2 * omega * d) + cos(2 * omega * d), data = den, na.action = na.exclude)
den <- mutate(den, normal = predict(den_fit, newdata = den),
              departure = Mean.Sea.Level.PressureIn - normal) |>
  filter(format(date, "%Y") == "2010")
departure_top <- ggplot(den, aes(date)) +
  geom_point(aes(y = Mean.Sea.Level.PressureIn), color = "#c8c8c8", size = 0.7) +
  geom_line(aes(y = normal), color = accent, linewidth = 1) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b") +
  labs(x = NULL, y = "Pressure (inHg)",
       subtitle = "Denver 2010: pressure (dots), normal (line)") +
  theme_slides
departure_bottom <- ggplot(den, aes(date, departure)) +
  geom_hline(yintercept = 0, color = ink2, linewidth = 0.4) +
  geom_col(fill = accent, width = 1) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b") +
  labs(x = NULL, y = "Departure", subtitle = "Departure = value - normal") +
  theme_slides
save_figure(patchwork::wrap_plots(departure_top, departure_bottom, ncol = 1), "step3_departure",
            width = 4.4, height = 3.6)

# 14. Step 3: gain of each block (+-2 SE) ---------------------------------------
s3 <- readRDS(file.path(results_dir, "step3.rds"))
block_labels <- c(A = "A. Other temp. types", B = "B. Pressure", C = "C. Dew point, humidity",
                  D = "D. Wind", E = "E. Sky, rain, events", F1 = "F1. Day before",
                  F2 = "F2. Days 2-14 (average)")
step3_gain <- s3$results |>
  mutate(label = factor(block_labels[block], levels = rev(block_labels)),
         kept = if_else(decision == "keep new terms", "Kept (gain > 2 SE)", "Tie: not kept"))
step3_gain_plot <- ggplot(step3_gain, aes(gain, label, color = kept)) +
  geom_vline(xintercept = 0, color = ink2, linewidth = 0.4) +
  geom_errorbar(aes(xmin = gain - 2 * se, xmax = gain + 2 * se), orientation = "y",
                width = 0.25, linewidth = 0.7) +
  geom_point(size = 2.6) +
  scale_color_manual(values = c("Kept (gain > 2 SE)" = accent, "Tie: not kept" = muted), name = NULL) +
  labs(x = "MSE gain over the model before it (°F², ± 2 SE)", y = NULL) +
  theme_slides +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(color = ink))
save_figure(step3_gain_plot, "step3_gain", width = 5.6, height = 2.9)

# 15. Step 4: nearest and upwind airports for one target (DTW) ----------------
rad <- pi / 180
km_from <- \(lat0, lon0, lat, lon) 6371 * 2 * asin(sqrt(sin((lat - lat0) * rad / 2)^2 +
  cos(lat0 * rad) * cos(lat * rad) * sin((lon - lon0) * rad / 2)^2))
bearing_from <- \(lat0, lon0, lat, lon) {
  dl <- (lon - lon0) * rad
  (atan2(sin(dl) * cos(lat * rad), cos(lat0 * rad) * sin(lat * rad) -
           sin(lat0 * rad) * cos(lat * rad) * cos(dl)) / rad) %% 360
}
dtw <- filter(coords, code == "DTW")
neighbors <- coords |>
  filter(code != "DTW") |>
  mutate(km = km_from(dtw$lat, dtw$lon, lat, lon),
         brg = bearing_from(dtw$lat, dtw$lon, lat, lon),
         nearest = rank(km) <= 10,
         band = case_when(brg < 225 | brg > 315 ~ NA_character_,
                          km < 750 ~ "0-750", km < 1500 ~ "750-1,500",
                          km < 3000 ~ "1,500-3,000 km", TRUE ~ NA_character_),
         band = factor(band, levels = c("0-750", "750-1,500", "1,500-3,000 km")))
base_map <- function(title) {
  ggplot() +
    geom_polygon(data = states, aes(long, lat, group = group), fill = "white", color = rule, linewidth = 0.3) +
    coord_quickmap() +
    labs(subtitle = title) +
    theme_void(base_size = 12) +
    theme(legend.position = "bottom", text = element_text(color = ink))
}
nearest_map <- base_map("G. The 10 nearest airports") +
  geom_point(data = neighbors, aes(lon, lat), color = "#c8c8c8", size = 1.2) +
  geom_point(data = filter(neighbors, nearest), aes(lon, lat), color = accent, size = 2.2) +
  geom_point(data = dtw, aes(lon, lat), color = ink, shape = 18, size = 4) +
  annotate("text", x = dtw$lon + 1.5, y = dtw$lat - 0.2, label = "DTW", fontface = "bold", size = 3.4, hjust = 0)
upwind_map <- base_map("H. Upwind (west) airports, in 3 bands") +
  geom_point(data = filter(neighbors, is.na(band)), aes(lon, lat), color = "#c8c8c8", size = 1.2) +
  geom_point(data = filter(neighbors, !is.na(band)), aes(lon, lat, color = band), size = 2.2) +
  geom_point(data = dtw, aes(lon, lat), color = ink, shape = 18, size = 4) +
  annotate("text", x = dtw$lon + 1.5, y = dtw$lat - 0.2, label = "DTW", fontface = "bold", size = 3.4, hjust = 0) +
  scale_color_manual(values = c("0-750" = "#0e3d7e", "750-1,500" = "#2370cd", "1,500-3,000 km" = "#84b9f3"),
                      name = NULL)
save_figure(patchwork::wrap_plots(nearest_map, upwind_map, nrow = 1), "step4_map", height = 2.9)

# 16. Step 4: gain of each block (+-2 SE) --------------------------------------
s4 <- readRDS(file.path(results_dir, "step4.rds"))
block_labels4 <- c(G = "G. 10 nearest airports", I = "I. Pressure gradient",
                   H = "H. Upwind airports", J = "J. 16 national components")
step4_gain <- s4$results |>
  mutate(label = factor(block_labels4[block], levels = rev(block_labels4)))
step4_gain_plot <- ggplot(step4_gain, aes(gain, label)) +
  geom_vline(xintercept = 0, color = ink2, linewidth = 0.4) +
  geom_errorbar(aes(xmin = gain - 2 * se, xmax = gain + 2 * se), orientation = "y",
                width = 0.25, linewidth = 0.7, color = accent) +
  geom_point(size = 2.6, color = accent) +
  labs(x = "MSE gain over the model before it (°F², ± 2 SE)", y = NULL) +
  theme_slides +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(color = ink))
save_figure(step4_gain_plot, "step4_gain", width = 5.2, height = 2.2)

# 17. Step 5: all-start-days MSE against the penalty lambda ------------------
s5 <- readRDS(file.path(results_dir, "step5.rds"))
pen_colors <- c("Ridge" = "#f47230", "Lasso" = "#00b894", "Elastic net" = accent)
pen_chosen <- s5$lambda_path |>
  group_by(method) |>
  filter(row_number() == s5$chosen[[first(method)]]) |>
  ungroup()
lambda_plot <- ggplot(s5$lambda_path, aes(lambda, mse, color = method)) +
  geom_hline(yintercept = score(filter(s5$cells, method == "Step 4 model"))$mse,
             color = muted, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = 1, y = score(filter(s5$cells, method == "Step 4 model"))$mse + 0.35,
           label = "Step 4 model", hjust = 1, size = 3.4, color = ink2) +
  geom_line(linewidth = 0.8) +
  geom_point(data = pen_chosen, size = 3) +
  scale_x_log10(breaks = 10^(-4:0), labels = c("0.0001", "0.001", "0.01", "0.1", "1")) +
  scale_color_manual(values = pen_colors, breaks = names(pen_colors), name = NULL) +
  coord_cartesian(ylim = c(36.5, 44)) +
  labs(x = "Penalty λ (log scale; left = weaker penalty)", y = "MSE (°F²)") +
  theme_slides
save_figure(lambda_plot, "step5_lambda", width = 4.4, height = 3.2)

# 18. Step 7: departure target, gain by lead for the two ways of fitting the normal
s7 <- readRDS(file.path(results_dir, "step7.rds"))
dep_gain <- bind_rows(mutate(s7$check_all, normal = "Normal fitted on all years (leak)"),
                      mutate(s7$check, normal = "Normal fitted inside each fold")) |>
  filter(lead != "All") |>
  mutate(lead = as.integer(lead),
         normal = factor(normal, levels = c("Normal fitted on all years (leak)", "Normal fitted inside each fold")))
dep_plot <- ggplot(dep_gain, aes(lead, gain, color = normal)) +
  geom_hline(yintercept = 0, color = ink2, linewidth = 0.4) +
  geom_errorbar(aes(ymin = gain - 2 * se, ymax = gain + 2 * se), width = 0.15, linewidth = 0.7,
                position = position_dodge(width = 0.3)) +
  geom_point(size = 2.6, position = position_dodge(width = 0.3)) +
  scale_color_manual(values = c("Normal fitted on all years (leak)" = "#f47230",
                                 "Normal fitted inside each fold" = accent), name = NULL) +
  labs(x = "Lead (days ahead)", y = "Gain over current model (± 2 SE)") +
  theme_slides +
  theme(legend.direction = "vertical")
save_figure(dep_plot, "step7_departure", width = 3.9, height = 3.3)

# 19. The whole story: MSE after each step -----------------------------------
s7a <- readRDS(file.path(results_dir, "step7_average.rds"))
story_cells <- list(
  "1. Baseline"           = filter(s1$cells, method == "Baseline regression"),
  "2. Season"             = filter(s2$cells, method == "M4"),
  "3. Local\nweather"     = filter(s3$cells, method == s3$step3_final),
  "4. Other\nairports"    = filter(s4$cells, method == s4$step4_final),
  "5. Penalized"          = filter(s5$cells, method == s5$best_method),
  "7. Refinements"        = filter(s7a$cells, method == "Final model"))
story <- bind_rows(lapply(names(story_cells), \(st) {
  sc <- score(story_cells[[st]])
  tibble(step = st, `All start days` = sc$mse, `Day 15` = sc$mse_day15)
})) |>
  tidyr::pivot_longer(-step, names_to = "score", values_to = "mse") |>
  mutate(step = factor(step, levels = names(story_cells)))
story_plot <- ggplot(story, aes(step, mse, color = score, group = score)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.6) +
  geom_text(data = filter(story, score == "All start days"), aes(label = sprintf("%.1f", mse)),
            vjust = -1.1, hjust = -0.1, size = 3.4, show.legend = FALSE) +
  geom_text(data = filter(story, score == "Day 15"), aes(label = sprintf("%.1f", mse)),
            vjust = 2, hjust = 1.1, size = 3.4, show.legend = FALSE) +
  scale_color_manual(values = c("All start days" = accent, "Day 15" = "#f47230"), name = NULL) +
  scale_y_continuous(limits = c(30, 60)) +
  labs(x = NULL, y = "MSE (°F²)") +
  theme_slides +
  theme(panel.grid.major.x = element_blank())
save_figure(story_plot, "story_mse", height = 3.1)

# 20. Final model: day-15 MSE in each held-out year ---------------------------
final_year <- score(filter(s7a$cells, method == "Final model"), year)
final_all  <- score(filter(s7a$cells, method == "Final model"))
year_plot <- ggplot(final_year, aes(factor(year), mse_day15)) +
  geom_col(fill = accent, width = 0.65) +
  geom_hline(yintercept = final_all$mse_day15, color = ink, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = 0.6, y = final_all$mse_day15 + 1.6, hjust = 0, size = 3.4, color = ink,
           label = sprintf("%.1f", final_all$mse_day15)) +
  scale_x_discrete(labels = \(y) paste0("'", substr(y, 3, 4))) +
  labs(x = NULL, y = "Day-15 MSE (°F²)") +
  theme_slides +
  theme(panel.grid.major.x = element_blank())
save_figure(year_plot, "final_years", width = 3.6, height = 3.0)

# 21. Final model: inputs kept (nonzero coefficients) per model, by input group --
final <- readRDS("final_models.rds")
weather_fields <- final$weather$fields          # names like "moisture1", "dynamics3"
field_group <- c(moisture = "Moisture", dynamics = "Pressure and wind", sky = "Sky", wet = "Rain and events")
input_group <- function(nm) {
  g <- rep("Other", length(nm))
  g[nm %in% c("sin1", "cos1", "sin2", "cos2")] <- "Season"
  g[grepl("^lag|^other_", nm)] <- "Own temperature"
  local_names <- c("pressure", "pressure_change", "dew_point", "humidity", "wind_u", "wind_v",
                   "cloud", "visibility", "precip", "rain", "snow", "fog", "thunder")
  g[nm %in% c(local_names, paste0(local_names, "_d1"))] <- "Local weather"
  g[grepl("^(t|tc|p|pc)_[A-Z]{3}$", nm)] <- "Other airports:\ntemp. and pressure"
  w <- grepl("^wc?_", nm)
  fld <- sub("^wc?_(.*)_[A-Z]{3}$", "\\1", nm[w])
  g[w] <- paste0("More weather:\n", tolower(field_group[sub("[0-9]+$", "", names(weather_fields)[match(fld, weather_fields)])]))
  g
}
kept_inputs <- bind_rows(lapply(final$models, \(m)
  tibble(lead = m$lead, airport = m$airport, target = m$target, name = names(m$coef)[-1]))) |>
  mutate(group = input_group(name))
group_levels <- c("Season", "Own temperature", "Local weather", "Other airports:\ntemp. and pressure",
                  "More weather:\nmoisture", "More weather:\npressure and wind", "More weather:\nsky",
                  "More weather:\nrain and events")
kept_by_group <- kept_inputs |>
  count(lead, group) |>
  tidyr::complete(lead, group, fill = list(n = 0)) |>   # every group gets all 5 leads (0 = not used at that lead)
  mutate(per_model = n / 45, group = factor(group, levels = group_levels),
         lead = factor(paste("Lead", lead)))
kept_plot <- ggplot(kept_by_group, aes(per_model, factor(group, levels = rev(group_levels)), fill = lead)) +
  geom_col(position = position_dodge(width = 0.85, reverse = TRUE), width = 0.8) +
  scale_fill_manual(values = c("Lead 1" = "#0e3d7e", "Lead 2" = "#1b64be", "Lead 3" = "#338ced",
                               "Lead 4" = "#84b9f3", "Lead 5" = "#cce3fd"), name = NULL) +
  labs(x = "Inputs kept per model (average)", y = NULL) +
  guides(fill = guide_legend(nrow = 2)) +
  theme_slides +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(color = ink, size = 9))
save_figure(kept_plot, "final_kept", width = 3.9, height = 3.6)

# 22. Final model: where the Detroit (Mean temperature) model looks, lead 1 vs lead 5
airport_of <- \(nm) ifelse(grepl("_[A-Z]{3}$", nm), sub(".*_([A-Z]{3})$", "\\1", nm), NA)
dtw_kept <- kept_inputs |>
  filter(airport == "DTW", target == "Mean", lead %in% c(1, 5)) |>
  mutate(at = airport_of(name)) |>
  filter(!is.na(at), at != "DTW") |>
  count(lead, at, name = "kept")
dtw_map <- function(h) {
  pts <- coords |>
    left_join(filter(dtw_kept, lead == h), by = c("code" = "at")) |>
    mutate(kept = coalesce(kept, 0L))
  ggplot() +
    geom_polygon(data = states, aes(long, lat, group = group), fill = "white", color = rule, linewidth = 0.3) +
    geom_point(data = filter(pts, kept == 0), aes(lon, lat), color = "#d9d9d9", size = 1.1) +
    geom_point(data = filter(pts, kept > 0), aes(lon, lat, size = kept), color = accent, alpha = 0.8) +
    geom_point(data = filter(coords, code == "DTW"), aes(lon, lat), color = ink, shape = 18, size = 4) +
    scale_size_area(max_size = 5, limits = c(1, max(dtw_kept$kept)), breaks = c(1, 3, 5, 7), name = "Inputs kept") +
    coord_quickmap() +
    labs(subtitle = paste0("Lead ", h, ": ", sum(dtw_kept$kept[dtw_kept$lead == h]), " inputs at ",
                           sum(dtw_kept$lead == h), " airports")) +
    theme_void(base_size = 12) +
    theme(legend.position = "bottom", text = element_text(color = ink))
}
save_figure(patchwork::wrap_plots(dtw_map(1), dtw_map(5), nrow = 1, guides = "collect") &
              theme(legend.position = "bottom"), "final_dtw_map", height = 3.0)

# 23. Final model: MSE by airport and by month --------------------------------
final_cells <- filter(s7a$cells, method == "Final model")
by_airport <- score(final_cells, airport) |> arrange(mse) |> mutate(airport = factor(airport, levels = airport))
airport_plot <- ggplot(by_airport, aes(mse, airport)) +
  geom_col(fill = accent, width = 0.7) +
  labs(x = "MSE (all start days)", y = NULL, subtitle = "By airport") +
  theme_slides +
  theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(color = ink, size = 9))
by_month <- score(final_cells, month, target)
month_plot <- ggplot(by_month, aes(month, mse, color = target)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.8) +
  scale_color_manual(values = c(Max = "#f47230", Mean = accent, Min = "#00b894"),
                      breaks = c("Max", "Mean", "Min"), name = NULL) +
  scale_x_continuous(breaks = c(1, 4, 7, 10), labels = c("Jan", "Apr", "Jul", "Oct")) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Month of the start day", y = "MSE", subtitle = "By month and temperature type") +
  theme_slides
save_figure(patchwork::wrap_plots(airport_plot, month_plot, nrow = 1, widths = c(1, 1.3)),
            "final_breakdown", height = 3.2)

cat("Figures saved in figures/\n")
