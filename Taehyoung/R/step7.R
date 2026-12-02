# Step 7: predict the departure from normal (idea from Rumi's study).
# The 15 past target temperatures and the target are departures from the airport's seasonal
# curve, and the forecast adds the normal back. Two versions of the curve:
#   fitted on all ten years (it sees the held-out year), or on each fold's training days only.
# Needs results/step3.rds, step5.rds, step5_forecasts.rds and final_models.rds (from step6.R).
# Saves results/step7.rds and, if the departure model wins, updates final_models.rds.
source("R/common.R")
source("R/spatial.R")

s5 <- readRDS("results/step5.rds")
best_method <- s5$best_method
base_rows <- build_step3_rows(build_model_rows(), build_daily_weather())$rows
invisible(gc())
source("R/penalized.R")
source("R/departure.R")

lams <- lambda_grid[1:16]          # as in step6_older.R: smaller lambdas are slow and worse
versions <- c(all = "Departure, normal from all years", fold = "Departure model")

fit_step7 <- function(i) {
  d  <- penalized_data(i)
  g  <- d$g
  y  <- g$actual
  a  <- model_keys$airport[i]
  tt <- model_keys$target[i]
  P  <- lapply(versions, \(v) matrix(NA_real_, nrow(g), length(lams)))
  for (yr in cv_years) {
    train <- g$origin %in% train_sets[[as.character(yr)]]
    test  <- g$year == yr
    for (k in names(versions)) {
      b  <- normals[[if (k == "all") "all" else as.character(yr)]][[tt]][, a]
      v  <- departure_inputs(g, d$X, b)
      dy <- y - v$normal
      used <- apply(v$X[train, ], 2, sd) > 0
      mu <- mean(dy[train]); s <- sd(dy[train])
      fit <- glmnet(v$X[train, used], (dy[train] - mu) / s, alpha = alphas[[best_method]],
                    lambda = lams, standardize = TRUE)
      P[[k]][test, ] <- v$normal[test] + mu + s * predict(fit, v$X[test, used, drop = FALSE])
    }
  }
  list(rows = select(g, origin, airport, target, lead, year, month, day15, actual), pred = P,
       n_inputs = ncol(d$X) - length(season_cols))
}

fits <- mclapply(seq_len(nrow(model_keys)), fit_step7, mc.cores = n_cores)
rows <- bind_rows(lapply(fits, `[[`, "rows"))
n_inputs <- fits[[1]]$n_inputs

cells  <- filter(s5$cells, method == best_method) |> mutate(method = "Current model")
stopifnot(sum(cells$n) == nrow(rows))
chosen <- c(); paths <- list(); dep_pred <- NULL
for (k in names(versions)) {
  P <- do.call(rbind, lapply(fits, \(f) f$pred[[k]]))
  Y <- apply(P, 2, \(p) yearly_mse(rows$actual, p, rows$year))
  pooled <- colMeans((rows$actual - P)^2)
  chosen[k] <- choose_lambda(Y, pooled)
  paths[[k]] <- tibble(version = versions[[k]], lambda = lams, mse = pooled)
  cells <- bind_rows(cells, make_cells(mutate(rows, pred = P[, chosen[k]], method = versions[[k]])))
  if (k == "fold") dep_pred <- P[, chosen[k]]
}
rm(fits, P); invisible(gc())

lead_compare <- function(new) bind_rows(lapply(c(0, 1:5), \(h) {
  cl <- if (h == 0) cells else filter(cells, lead == h)
  bind_cols(tibble(lead = if (h == 0) "All" else as.character(h)), compare(cl, "Current model", new))
}))
check     <- lead_compare(versions[["fold"]])     # the honest comparison: decides
check_all <- lead_compare(versions[["all"]])      # normal that sees the held-out year
use_departure <- check$decision[check$lead == "All"] == "keep new terms"

# Order (min <= mean <= max) of the final model's forecasts, by lead; fix leads 3-5 only
final_fc <- if (use_departure) mutate(rows, pred = dep_pred) else readRDS("results/step5_forecasts.rds")
triplets <- final_fc |>
  select(origin, airport, lead, year, month, day15, target, actual, pred) |>
  pivot_wider(names_from = target, values_from = c(actual, pred)) |>
  filter(if_all(starts_with("pred_"), \(x) !is.na(x)), if_all(starts_with("actual_"), \(x) !is.na(x)))
pred_cols <- c("pred_Min", "pred_Mean", "pred_Max")
bad <- with(triplets, !(pred_Min <= pred_Mean & pred_Mean <= pred_Max))
fix <- bad & triplets$lead >= 3
fixed <- triplets
if (any(fix)) fixed[fix, pred_cols] <- as.data.frame(t(apply(as.matrix(triplets[fix, pred_cols]), 1, \(z) isoreg(z)$yf)))
to_long <- function(d, name) {
  d |>
    pivot_longer(c(starts_with("actual_"), starts_with("pred_")), names_to = c(".value", "target"), names_sep = "_") |>
    mutate(method = name)
}
order_check <- compare(make_cells(bind_rows(to_long(triplets, "As forecast"), to_long(fixed, "Fixed at leads 3-5"))),
                       "As forecast", "Fixed at leads 3-5")
order_by_lead <- tibble(lead = triplets$lead, bad = bad) |>
  group_by(lead) |>
  summarise(out_of_order = sum(bad), triplets = n())
rm(final_fc, triplets, fixed); invisible(gc())

# Final model on all ten years (only if the departure model wins)
mean_kept <- NA
if (use_departure) {
  final_lams <- lams[seq_len(chosen[["fold"]])]
  final_fits <- mclapply(seq_len(nrow(model_keys)), \(i) {
    d  <- penalized_data(i)
    a  <- model_keys$airport[i]
    tt <- model_keys$target[i]
    v  <- departure_inputs(d$g, d$X, normals$all[[tt]][, a])
    dy <- d$g$actual - v$normal
    used <- apply(v$X, 2, sd) > 0
    mu <- mean(dy); s <- sd(dy)
    fit <- glmnet(v$X[, used], (dy - mu) / s, alpha = alphas[[best_method]],
                  lambda = final_lams, standardize = TRUE)
    b <- as.matrix(coef(fit))[, length(final_lams)]
    list(airport = a, target = tt, lead = model_keys$lead[i],
         mu = mu, s = s, coef = b[b != 0 | names(b) == "(Intercept)"])
  }, mc.cores = n_cores)
  mean_kept <- mean(sapply(final_fits, \(f) length(f$coef) - 1))

  final <- readRDS("final_models.rds")
  final$models         <- final_fits
  final$lambda         <- lams[chosen[["fold"]]]
  final$design         <- "departure"
  final$normals_target <- normals$all
  saveRDS(final, "final_models.rds")
}

saveRDS(list(cells = cells, versions = versions, check = check, check_all = check_all,
             use_departure = use_departure, lambda_path = bind_rows(paths),
             chosen_lambda = setNames(lams[chosen], names(versions)),
             current_lambda = lambda_grid[s5$chosen[best_method]],
             order_by_lead = order_by_lead, order_check = order_check,
             n_inputs = n_inputs, mean_kept = mean_kept),
        "results/step7.rds")
cat("Step 7 done\n")
