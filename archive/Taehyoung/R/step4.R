# Step 4: nearby airports.  Needs results/step3.rds.  Saves results/step4.rds.
source("R/common.R")
source("R/spatial.R")

step3_rows <- build_step3_rows(build_model_rows(), build_daily_weather())$rows
step4_rows <- step3_rows |> left_join(build_spatial(), by = c("origin", "airport"))
rm(step3_rows); invisible(gc())

f3 <- add_terms(season_formulas$M4, readRDS("results/step3.rds")$step3_terms)

pcs_by_fold <- setNames(lapply(cv_years, \(yr) national_components(is_training_day(all_dates, yr))), cv_years)
pc_columns  <- function(n) function(yr) pcs_by_fold[[as.character(yr)]][, pc_names(n), drop = FALSE]

# Smallest setting whose MSE is within 2 standard errors of the best one
pick_setting <- function(cells, settings, base) {
  best <- settings[which.max(sapply(settings, \(m) compare(cells, base, m)$gain))]
  for (m in settings) {
    r <- compare(cells, m, best)
    if (m == best || r$gain <= 2 * r$se) return(m)
  }
}
relabel <- function(cells, from, to) bind_rows(cells, mutate(filter(cells, method == from), method = to))

cells     <- make_cells(run_cv_ols(f3, "S3", step4_rows))
formulas4 <- list(S3 = f3)
added     <- list(S3 = character(0))   # terms added to the Step 3 model so far
current   <- "S3"
results   <- list()
tuning    <- list()

test_block <- function(block, setting) {
  r <- compare(cells, current, block)
  list(row = tibble(block = block, setting = setting, simpler = current, r),
       keep = r$decision == "keep new terms")
}

# G. Nearest airports: choose k, then test the block
for (k in c(1, 3, 5, 10)) {
  formulas4[[paste0("G", k)]] <- add_terms(f3, near_terms(k))
  cells <- bind_rows(cells, make_cells(run_cv_ols(formulas4[[paste0("G", k)]], paste0("G", k), step4_rows)))
}
tuning$G <- bind_rows(lapply(c(1, 3, 5, 10), \(k) tibble(block = "G", setting = k, compare(cells, "S3", paste0("G", k)))))
best_G <- pick_setting(cells, paste0("G", c(1, 3, 5, 10)), "S3")
formulas4$G <- formulas4[[best_G]]
added$G     <- near_terms(as.integer(sub("G", "", best_G)))
cells <- relabel(cells, best_G, "G")
t <- test_block("G", paste("k =", sub("G", "", best_G))); results$G <- t$row; if (t$keep) current <- "G"

# I. Pressure gradient
formulas4$I <- add_terms(formulas4[[current]], gradient_terms)
added$I     <- c(added[[current]], gradient_terms)
cells <- bind_rows(cells, make_cells(run_cv_ols(formulas4$I, "I", step4_rows)))
t <- test_block("I", ""); results$I <- t$row; if (t$keep) current <- "I"

# H. Upwind airports
formulas4$H <- add_terms(formulas4[[current]], upwind_terms)
added$H     <- c(added[[current]], upwind_terms)
cells <- bind_rows(cells, make_cells(run_cv_ols(formulas4$H, "H", step4_rows)))
t <- test_block("H", ""); results$H <- t$row; if (t$keep) current <- "H"

# J. National components (fitted inside each fold): choose n, then test the block
before_J <- current
for (n in c(2, 4, 8, 16)) {
  cells <- bind_rows(cells, make_cells(run_cv_ols(formulas4[[before_J]], paste0("J", n), step4_rows,
                                                  daily_extra = pc_columns(n))))
}
tuning$J <- bind_rows(lapply(c(2, 4, 8, 16), \(n) tibble(block = "J", setting = n, compare(cells, before_J, paste0("J", n)))))
best_J <- pick_setting(cells, paste0("J", c(2, 4, 8, 16)), before_J)
n_J    <- as.integer(sub("J", "", best_J))
formulas4$J <- add_terms(formulas4[[before_J]], pc_names(n_J))
cells <- relabel(cells, best_J, "J")
t <- test_block("J", paste("n =", n_J)); results$J <- t$row; if (t$keep) current <- "J"

results     <- bind_rows(results)
step4_final <- current
uses_pcs    <- step4_final == "J"

# Robust Wald test for each block (national components fitted on all ten years here)
wald_rows <- step4_rows |>
  left_join(as_tibble(national_components()[, pc_names(n_J), drop = FALSE]) |> mutate(origin = all_dates),
            by = "origin")
rm(step4_rows); invisible(gc())
wald4 <- wald_rows |>
  filter(!is.na(actual)) |>
  group_split(target, lead) |>
  lapply(\(d) {
    bind_rows(lapply(seq_len(nrow(results)), \(i) {
      small <- lm(formulas4[[results$simpler[i]]], data = d)
      big   <- lm(formulas4[[results$block[i]]], data = d)
      w <- waldtest(small, big, vcov = vcovCL(big, cluster = d$month_cluster), test = "F")
      tibble(block = results$block[i], df = w$Df[2], p = w$`Pr(>F)`[2])
    }))
  }) |>
  bind_rows()
results <- results |>
  left_join(wald4 |> group_by(block) |> summarise(n_terms = first(df), n_sig = sum(p < 0.05), p_max = max(p)),
            by = "block")

saveRDS(list(cells = cells, tuning = bind_rows(tuning), results = results,
             best_G = best_G, best_J = best_J, n_J = n_J,
             step4_final = step4_final, uses_pcs = uses_pcs,
             step4_terms = added[[if (uses_pcs) before_J else step4_final]]),
        "results/step4.rds")
cat("Step 4 done\n")
