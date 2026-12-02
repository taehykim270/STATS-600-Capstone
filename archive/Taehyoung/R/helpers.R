# Small functions used by the step scripts and by analysis.qmd.

# Forecast errors are stored as sums ("cells"): one row per method, held-out year,
# lead, month, airport and temperature type. This keeps the saved results small,
# and gives exactly the same MSEs as the individual forecasts.
make_cells <- function(forecasts) {
  forecasts |>
    filter(!is.na(actual)) |>
    mutate(error = actual - pred) |>
    group_by(method, year, lead, month, airport, target) |>
    summarise(sse   = sum(error^2),
              n     = n(),
              sse15 = sum(error[day15]^2),
              n15   = sum(day15),
              err   = sum(error),
              .groups = "drop")
}

# MSE of each method (optionally by groups such as lead or airport):
# all-start-days MSE, its standard error (from the yearly scores), day-15 MSE and mean error
score <- function(cells, ...) {
  cells |>
    mutate(fold_year = year) |>
    group_by(method, ..., fold_year) |>
    summarise(across(c(sse, n, sse15, n15, err), sum), .groups = "drop") |>
    group_by(method, ...) |>
    summarise(mse       = sum(sse) / sum(n),
              se        = sd(sse / n) / sqrt(n()),
              mse_day15 = sum(sse15) / sum(n15),
              bias      = sum(err) / sum(n),
              n         = sum(n),
              .groups = "drop")
}

# Compare a new model with a simpler one, using yearly MSE differences.
# Keep the new terms only if the gain is larger than 2 standard errors.
compare <- function(cells, simpler, new) {
  yearly <- cells |>
    filter(method %in% c(simpler, new)) |>
    group_by(method, year) |>
    summarise(mse = sum(sse) / sum(n), .groups = "drop") |>
    pivot_wider(names_from = method, values_from = mse)
  yearly_gain <- yearly[[simpler]] - yearly[[new]]
  tibble(gain           = mean(yearly_gain),
         se             = sd(yearly_gain) / sqrt(length(yearly_gain)),
         years_improved = sum(yearly_gain > 0),
         decision       = if_else(gain > 2 * se, "keep new terms", "tie: keep simpler"))
}

# Numbers in the text
fmt  <- \(x, d = 2) sprintf(paste0("%.", d, "f"), x)
pfmt <- \(p) if (p < 1e-16) "p < 1e-16" else paste("p =", signif(p, 2))
