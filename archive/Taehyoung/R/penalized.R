# Penalized per-airport models (Steps 5-6).
# Source after R/common.R and R/spatial.R, once `base_rows` (the Step 3 rows) exists.

local_cols  <- readRDS("results/step3.rds")$step3_terms     # Step 3 inputs
season_cols <- c("sin1", "cos1", "sin2", "cos2")
lambda_grid <- 10^seq(0, -4, length.out = 25)
alphas      <- c(Ridge = 0, `Elastic net` = 0.5, Lasso = 1)
train_sets  <- setNames(lapply(cv_years, training_origins), cv_years)
model_keys  <- distinct(base_rows, airport, target, lead)

# Rows and input matrix for model i (one target airport, temperature type and lead).
# Other airports: t_ = temperature departure, tc_ = its 1-day change, p_ / pc_ = pressure.
penalized_data <- function(i) {
  a <- model_keys$airport[i]
  g <- filter(base_rows, airport == a, target == model_keys$target[i],
              lead == model_keys$lead[i], !is.na(actual))
  day   <- match(g$origin, all_dates)
  self  <- match(a, airports)
  press <- setdiff(which(has_press), self)
  other <- cbind(dep_temp[day, -self], chg_temp[day, -self],
                 dep_press[day, press], chg_press[day, press])
  colnames(other) <- c(paste0("t_", airports[-self]), paste0("tc_", airports[-self]),
                       paste0("p_", airports[press]), paste0("pc_", airports[press]))
  list(g = g, X = cbind(as.matrix(g[, c(lag_cols, local_cols, season_cols)]), other))
}

# Forecasts for every held-out year, method and lambda
fit_penalized <- function(i, years = cv_years, sets = train_sets,
                          methods = alphas, lambdas = lambda_grid) {
  d  <- penalized_data(i)
  g  <- d$g
  X  <- d$X
  pf <- as.numeric(!colnames(X) %in% season_cols)       # 0 = not penalized
  y  <- g$actual
  preds <- lapply(methods, \(al) matrix(NA_real_, nrow(g), length(lambdas)))
  for (yr in years) {
    train <- g$origin %in% sets[[as.character(yr)]]
    test  <- g$year == yr
    used  <- apply(X[train, ], 2, sd) > 0                # drop inputs that never change
    mu <- mean(y[train]); s <- sd(y[train])
    for (m in names(methods)) {
      fit <- glmnet(X[train, used], (y[train] - mu) / s, alpha = methods[[m]],
                    lambda = lambdas, penalty.factor = pf[used], standardize = TRUE)
      preds[[m]][test, ] <- mu + s * predict(fit, X[test, used, drop = FALSE])
    }
  }
  list(rows = select(g, origin, airport, target, lead, year, month, day15, actual),
       preds = preds, n_inputs = ncol(X))
}

# Largest lambda whose MSE is within 2 standard errors of the best one.
# Y: years x lambda matrix of yearly MSEs; pooled: overall MSE of each lambda.
choose_lambda <- function(Y, pooled) {
  best <- which.min(pooled)
  for (j in seq_along(pooled)) {
    d <- Y[, j] - Y[, best]
    if (j == best || mean(d) <= 2 * sd(d) / sqrt(length(d))) return(j)
  }
}
yearly_mse <- function(actual, pred, year) {
  drop(rowsum((actual - pred)^2, year) / rowsum(rep(1, length(actual)), year))
}
