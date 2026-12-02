# Figures for slides.qmd. Reads data and saved results only; fits no models.
# Run from the top folder:  Rscript R/figures.R   (saves PDFs in figures/)
suppressMessages({
  library(dplyr)
  library(ggplot2)
})
dir.create("figures", showWarnings = FALSE)

load("data.rda")                          # weather_clean
coords <- read.csv("coordinates.csv")     # code, name, lat, lon for the 98 airports

target_airports <- c("ABQ", "ATL", "BOS", "DEN", "DFW", "DLH", "DTW", "EYW",
                     "IAD", "LAN", "LAX", "SEA", "SFO", "SLC", "TVC")

# Colours and theme shared by all figures
ink    <- "#191919"   # main text
ink2   <- "#666666"   # secondary text, axes
rule   <- "#e5e5e5"   # grid lines, map borders
accent <- "#257de0"   # the series we want the eye on
muted  <- "#9c9c9c"   # everything else

theme_slides <- theme_minimal(base_size = 12) +
  theme(text = element_text(colour = ink),
        axis.text = element_text(colour = ink2),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = rule, linewidth = 0.3),
        legend.position = "top",
        legend.justification = "left",
        plot.title.position = "plot")

save_figure <- function(plot, name, width = 6.3, height = 3.4) {
  ggsave(file.path("figures", paste0(name, ".pdf")), plot, width = width, height = height)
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
               fill = "white", colour = rule, linewidth = 0.3) +
  geom_point(data = filter(airports, role != "Target airport (15)"),
             aes(lon, lat, colour = role), size = 1.6) +
  geom_point(data = filter(airports, role == "Target airport (15)"),
             aes(lon, lat, colour = role), size = 2.6) +
  geom_text(data = filter(airports, role == "Target airport (15)"),
            aes(lon, lat, label = code, hjust = hjust, vjust = vjust),
            size = 3.3, colour = ink, fontface = "bold") +
  scale_colour_manual(values = c("Target airport (15)" = accent, "Other airport (83)" = muted),
                      breaks = c("Target airport (15)", "Other airport (83)"), name = NULL) +
  coord_quickmap() +
  theme_void(base_size = 12) +
  theme(legend.position = "top", legend.justification = "left",
        text = element_text(colour = ink))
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
  geom_line(colour = muted, linewidth = 0.8) +
  geom_point(colour = muted, size = 1.6) +
  geom_point(data = flg_bad, colour = accent, fill = "white", shape = 21, stroke = 1.2, size = 3) +
  annotate("text", x = flg_bad$date + 0.4, y = flg_bad$value,
           label = "Min 19°F: error", hjust = 0, size = 3.6, colour = ink) +
  annotate("text", x = as.Date("2006-06-01"), y = c(88, 58), label = c("Max", "Min"),
           hjust = 0, size = 3.6, colour = ink2) +
  scale_x_date(date_breaks = "4 days", date_labels = "%b %d") +
  scale_y_continuous(limits = c(15, 95)) +
  labs(x = NULL, y = "Temperature (°F)", subtitle = "Error: FLG, June 2006") +
  theme_slides

# (b) Real: a one-day warm spike at three nearby Michigan airports (a front)
michigan <- bind_rows(lapply(c("LAN", "GRR", "FNT"), \(a)
  mutate(raw_series(a, "Max.TemperatureF", "2008-04-06", "2008-04-16"), airport = a)))
real_plot <- ggplot(michigan, aes(date, value, colour = airport)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.6) +
  annotate("text", x = as.Date("2008-04-11"), y = 82, label = "same day at all three",
           size = 3.6, colour = ink) +
  scale_colour_manual(values = c(LAN = "#257de0", GRR = "#f47230", FNT = "#00b894"),
                      breaks = c("LAN", "GRR", "FNT"), name = NULL) +
  scale_x_date(date_breaks = "4 days", date_labels = "%b %d") +
  scale_y_continuous(limits = c(15, 95)) +
  labs(x = NULL, y = NULL, subtitle = "Real: Michigan, April 2008 (Max)") +
  theme_slides +
  theme(legend.position = c(0.02, 0.02), legend.justification = c(0, 0),
        legend.direction = "horizontal", legend.background = element_rect(fill = "white", colour = NA))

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
  summarise(across(all_of(unname(missing_vars)), \(x) 100 * mean(is.na(x)))) |>
  tidyr::pivot_longer(-year, names_to = "column", values_to = "pct") |>
  mutate(variable = names(missing_vars)[match(column, missing_vars)])
# Most-missing variable on top, temperature (the target) at the bottom
row_order <- missing_share |>
  group_by(variable) |>
  summarise(total = mean(pct)) |>
  arrange(total) |>
  pull(variable)

missing_plot <- ggplot(missing_share, aes(year, factor(variable, levels = row_order), fill = pct)) +
  geom_tile(colour = "white", linewidth = 1) +
  geom_text(aes(label = if_else(pct < 0.05, "0", sprintf("%.1f", pct)),
                colour = pct > 10), size = 2.9) +
  scale_fill_gradientn(colours = c("#ffffff", "#cce3fd", "#6aabf1", "#1b64be", "#0e3d7e"),
                       values = c(0, 0.02, 0.15, 0.5, 1), limits = c(0, 21),
                       name = "% missing") +
  scale_colour_manual(values = c(`FALSE` = ink, `TRUE` = "white"), guide = "none") +
  scale_x_discrete(labels = \(y) paste0("'", substr(y, 3, 4))) +
  labs(x = NULL, y = NULL) +
  theme_slides +
  theme(panel.grid.major = element_blank(), legend.position = "none")
save_figure(missing_plot, "missing_by_year", width = 4.1, height = 3.4)

cat("Figures saved in figures/\n")
