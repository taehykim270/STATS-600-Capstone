# Step 6 check: do the values 2 and 3 days before the start day help?
# Needs results/step3.rds, step5.rds and step5_forecasts.rds.  Saves results/step6_older.rds.
# This is the slowest script (about 15-30 minutes).
source("R/common.R")
source("R/spatial.R")

s5 <- readRDS("results/step5.rds")
best_method <- s5$best_method

daily_weather <- build_daily_weather()
base_rows     <- build_step3_rows(build_model_rows(), daily_weather)$rows
source("R/penalized.R")

older_lambdas <- lambda_grid[1:16]       # smaller lambdas are slow to fit, and the MSE only rises there
older_local   <- setdiff(local_cols[!grepl("_d1$", local_cols)], c("pressure", "other_1", "other_2"))

local_older <- daily_weather |>
  group_by(airport) |>
  mutate(across(c(t_Max, t_Mean, t_Min, all_of(older_local)),
                list(d2 = \(x) lag(x, 2), d3 = \(x) lag(x, 3)), .names = "{.col}_{.fn}")) |>
  ungroup() |>
  select(date, airport, ends_with("_d2"), ends_with("_d3"))
rm(daily_weather); invisible(gc())

older_data <- function(i) {
  d  <- penalized_data(i)
  g  <- d$g
  a  <- model_keys$airport[i]
  tt <- model_keys$target[i]
  L  <- local_older[match(paste(g$origin, a), paste(local_older$date, local_older$airport)), ]
  o1 <- if (tt == "Max") "t_Mean" else "t_Max"
  o2 <- if (tt == "Min") "t_Mean" else "t_Min"
  local <- cbind(other_1_d2 = L[[paste0(o1, "_d2")]], other_2_d2 = L[[paste0(o2, "_d2")]],
                 other_1_d3 = L[[paste0(o1, "_d3")]], other_2_d3 = L[[paste0(o2, "_d3")]],
                 as.matrix(L[, as.vector(outer(older_local, c("_d2", "_d3"), paste0))]))
  day   <- match(g$origin, all_dates)
  self  <- match(a, airports)
  press <- setdiff(which(has_press), self)
  other <- cbind(dep_temp[day - 2, -self], dep_temp[day - 3, -self],
                 dep_press[day - 2, press], dep_press[day - 3, press])
  colnames(other) <- c(paste0("t2_", airports[-self]), paste0("t3_", airports[-self]),
                       paste0("p2_", airports[press]), paste0("p3_", airports[press]))
  X <- cbind(d$X, local, other)
  complete <- complete.cases(X)                # drop forecasts with a missing local value
  list(g = g[complete, ], X = X[complete, ])
}

fit_older <- function(i) {
  d <- older_data(i)
  g <- d$g
  X <- d$X
  y <- g$actual
  pf <- as.numeric(!colnames(X) %in% season_cols)
  P  <- matrix(NA_real_, nrow(g), length(older_lambdas))
  for (yr in cv_years) {
    train <- g$origin %in% train_sets[[as.character(yr)]]
    test  <- g$year == yr
    used  <- apply(X[train, ], 2, sd) > 0
    mu <- mean(y[train]); s <- sd(y[train])
    fit <- glmnet(X[train, used], (y[train] - mu) / s, alpha = alphas[[best_method]],
                  lambda = older_lambdas, penalty.factor = pf[used], standardize = TRUE)
    P[test, ] <- mu + s * predict(fit, X[test, used, drop = FALSE])
  }
  list(rows = select(g, origin, airport, target, lead, year, month, day15, actual),
       pred = P, n_inputs = ncol(X))
}

fits <- mclapply(seq_len(nrow(model_keys)), fit_older, mc.cores = n_cores)
rows <- bind_rows(lapply(fits, `[[`, "rows"))
P    <- do.call(rbind, lapply(fits, `[[`, "pred"))
older_n <- fits[[1]]$n_inputs
rm(fits); invisible(gc())

Y <- apply(P, 2, \(p) yearly_mse(rows$actual, p, rows$year))
older_j <- choose_lambda(Y, colMeans((rows$actual - P)^2))

# Compare with the current final model on the same forecasts
key     <- \(d) paste(d$origin, d$airport, d$target, d$lead)
current <- readRDS("results/step5_forecasts.rds")
current <- current[match(key(rows), key(current)), ]
cells   <- make_cells(bind_rows(mutate(current, method = "Current model"),
                                mutate(rows, pred = P[, older_j], method = "With days 2-3")))

saveRDS(list(cells = cells, check = compare(cells, "Current model", "With days 2-3"),
             older_n = older_n, current_n = s5$n_inputs,
             older_lambda = older_lambdas[older_j], current_lambda = lambda_grid[s5$chosen[best_method]]),
        "results/step6_older.rds")
cat("Step 6 (older days) done\n")
