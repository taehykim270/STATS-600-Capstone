# Step 5: penalized regression with all airports.
# Needs results/step3.rds and results/step4.rds.
# Saves results/step5.rds and results/step5_forecasts.rds (the best model's forecasts).
source("R/common.R")
source("R/spatial.R")

base_rows <- build_step3_rows(build_model_rows(), build_daily_weather())$rows
invisible(gc())
source("R/penalized.R")

fits <- mclapply(seq_len(nrow(model_keys)), fit_penalized, mc.cores = n_cores)
pen_rows <- bind_rows(lapply(fits, `[[`, "rows"))
n_inputs <- fits[[1]]$n_inputs

# The Step 4 model, scored on the same forecasts
s4 <- readRDS("results/step4.rds")
cells <- s4$cells |> filter(method == s4$step4_final) |> mutate(method = "Step 4 model")
stopifnot(sum(cells$n) == nrow(pen_rows))

lambda_path <- list()
chosen      <- c()
chosen_pred <- list()
for (m in names(alphas)) {
  P <- do.call(rbind, lapply(fits, \(f) f$preds[[m]]))
  Y <- apply(P, 2, \(p) yearly_mse(pen_rows$actual, p, pen_rows$year))   # years x lambda
  pooled <- colMeans((pen_rows$actual - P)^2)
  chosen[m] <- choose_lambda(Y, pooled)
  lambda_path[[m]] <- tibble(method = m, lambda = lambda_grid, mse = pooled)
  chosen_pred[[m]] <- P[, chosen[m]]
  cells <- bind_rows(cells, make_cells(mutate(pen_rows, pred = P[, chosen[m]], method = m)))
}
rm(fits, P); invisible(gc())

overall     <- score(cells)
best_method <- overall |> filter(method != "Step 4 model") |> slice_min(mse) |> pull(method)
step5_final <- if (compare(cells, "Step 4 model", best_method)$decision == "keep new terms") best_method else "Step 4 model"

saveRDS(mutate(pen_rows, pred = chosen_pred[[best_method]], method = best_method),
        "results/step5_forecasts.rds")
saveRDS(list(cells = cells, lambda_path = bind_rows(lambda_path), chosen = chosen,
             lambda_grid = lambda_grid, best_method = best_method, step5_final = step5_final,
             n_inputs = n_inputs, n_models = nrow(model_keys),
             n_per_model = round(nrow(pen_rows) / nrow(model_keys))),
        "results/step5.rds")
cat("Step 5 done\n")
