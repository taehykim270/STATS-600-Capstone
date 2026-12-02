# Step 3: other weather at the target airport.  Saves results/step3.rds.
source("R/common.R")

model_rows    <- build_model_rows()
daily_weather <- build_daily_weather()
built         <- build_step3_rows(model_rows, daily_weather)
step3_rows    <- built$rows
rm(model_rows, daily_weather); invisible(gc())

# Add the blocks one at a time; keep a block only if it passes the rule
cells     <- make_cells(run_cv_ols(season_formulas$M4, "M4", step3_rows))
formulas3 <- list(M4 = season_formulas$M4)
added     <- list(M4 = character(0))     # terms added to M4 so far
current   <- "M4"
kept      <- character(0)
results   <- list()

for (b in c(names(blocks), "F1", "F2")) {
  new_terms <- switch(b,
                      F1 = paste0(setdiff(kept, "pressure"), "_d1"),   # pressure on the day before is collinear
                      F2 = paste0(kept, "_old"),
                      blocks[[b]])
  formulas3[[b]] <- add_terms(formulas3[[current]], new_terms)
  added[[b]]     <- c(added[[current]], new_terms)
  cells  <- bind_rows(cells, make_cells(run_cv_ols(formulas3[[b]], b, step3_rows)))
  result <- compare(cells, current, b)
  results[[b]] <- tibble(block = b, simpler = current, n_terms = length(new_terms), result)
  if (result$decision == "keep new terms") {
    current <- b
    if (b %in% names(blocks)) kept <- c(kept, new_terms)
  }
}
results <- bind_rows(results)

# Robust Wald test for each block, as in Step 2
wald3 <- step3_rows |>
  filter(!is.na(actual)) |>
  group_split(target, lead) |>
  lapply(\(d) {
    bind_rows(lapply(seq_len(nrow(results)), \(i) {
      small <- lm(formulas3[[results$simpler[i]]], data = d)
      big   <- lm(formulas3[[results$block[i]]], data = d)
      w <- waldtest(small, big, vcov = vcovCL(big, cluster = d$month_cluster), test = "F")
      tibble(block = results$block[i], p = w$`Pr(>F)`[2])
    }))
  }) |>
  bind_rows()

results <- results |>
  left_join(wald3 |> group_by(block) |> summarise(n_sig = sum(p < 0.05), p_max = max(p)), by = "block")

saveRDS(list(cells = cells, results = results,
             rows_before = built$rows_before, rows_after = nrow(step3_rows),
             step3_final = current, step3_terms = added[[current]]),
        "results/step3.rds")
cat("Step 3 done\n")
