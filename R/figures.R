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

theme_slides <- theme_minimal(base_size = 10) +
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

cat("Figures saved in figures/\n")
