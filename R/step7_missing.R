# Step 7 check: how to fill missing temperatures at the target airport (idea from Rumi's study).
# Refit the final model in each held-out year, hide the three local temperatures on some
# days of every test window, and fill them by different rules.
# Needs results/step3.rds, step5.rds and step7.rds.  Saves results/step7_missing.rds.
source("R/common.R")
source("R/spatial.R")

s5 <- readRDS("results/step5.rds")
s7 <- readRDS("results/step7.rds")
best_method <- s5$best_method
base_rows <- build_step3_rows(build_model_rows(), build_daily_weather())$rows
invisible(gc())
source("R/penalized.R")
source("R/departure.R")

dep_design <- s7$use_departure                     # final design: departure model or Step 5 model
lams <- if (dep_design) lambda_grid[lambda_grid >= s7$chosen_lambda[["fold"]]] else
  lambda_grid[seq_len(s5$chosen[best_method])]

# Hidden days (0 = start day) and the fill rules tried for each pattern
patterns <- list(
  `End, 1 day`     = list(hide = 0,   rules = c("carry", "normal", "half")),
  `End, 2 days`    = list(hide = 0:1, rules = c("carry", "normal", "half")),
  `End, 3 days`    = list(hide = 0:2, rules = c("carry", "normal", "half")),
  `End, 5 days`    = list(hide = 0:4, rules = c("carry", "normal", "half")),
  `Inside, 3 days` = list(hide = 1:3, rules = c("line", "normal")),
  `Inside, 5 days` = list(hide = 1:5, rules = c("line", "normal"))
)

# Raw temperature (R) and normal (N) of one type at lags 0-14: rows x 15
lag_matrices <- function(origin, a, type) {
  day <- match(origin, all_dates)
  b <- normals$all[[type]][, a]
  R <- sapply(0:14, \(k) raw_local[[type]][day - k, a])
  N <- sapply(0:14, \(k) drop(season_at(origin - k) %*% b))
  list(R = R, N = N)
}

# Raw temperatures with the hidden days filled
fill <- function(L, hide, rule) {
  R <- L$R
  last <- R[, max(hide) + 2]                       # last observed day before an end gap
  for (k in hide) {
    R[, k + 1] <- switch(rule,
      carry  = last,
      normal = L$N[, k + 1],
      half   = (last + L$N[, k + 1]) / 2,
      line   = {
        lo <- min(hide) - 1; hi <- max(hide) + 1; w <- (k - lo) / (hi - lo)
        (1 - w) * L$R[, lo + 1] + w * L$R[, hi + 1]
      })
  }
  R
}

rule_cols <- unlist(lapply(names(patterns), \(p) paste(p, patterns[[p]]$rules, sep = " | ")))

fit_masked <- function(i) {
  d  <- penalized_data(i)
  g  <- d$g
  y  <- g$actual
  a  <- model_keys$airport[i]
  tt <- model_keys$target[i]
  o1 <- if (tt == "Max") "Mean" else "Max"
  o2 <- if (tt == "Min") "Mean" else "Min"
  L  <- lapply(c(target = tt, o1 = o1, o2 = o2), \(type) lag_matrices(g$origin, a, type))
  out <- matrix(NA_real_, nrow(g), 1 + length(rule_cols), dimnames = list(NULL, c("None", rule_cols)))
  check <- 0
  for (yr in cv_years) {
    train <- g$origin %in% train_sets[[as.character(yr)]]
    test  <- which(g$year == yr)
    if (dep_design) {
      b <- normals[[as.character(yr)]][[tt]][, a]
      v <- departure_inputs(g, d$X, b)
      S <- sapply(0:14, \(k) drop(season_at(g$origin[test] - k) %*% b))    # fold normal at each lag
    } else {
      v <- list(X = d$X, normal = rep(0, nrow(g)))
      S <- 0                                                                # raw past temperatures
    }
    dy    <- y - v$normal
    used  <- apply(v$X[train, ], 2, sd) > 0
    pf    <- as.numeric(!colnames(v$X) %in% season_cols)
    mu <- mean(dy[train]); s <- sd(dy[train])
    fit <- glmnet(v$X[train, used], (dy[train] - mu) / s, alpha = alphas[[best_method]],
                  lambda = lams, penalty.factor = pf[used], standardize = TRUE)
    pr <- \(Z) v$normal[test] + mu + s * predict(fit, Z[, used, drop = FALSE])[, length(lams)]
    Lt <- lapply(L, \(l) list(R = l$R[test, , drop = FALSE], N = l$N[test, , drop = FALSE]))
    inputs <- function(Rt, R1, R2) {
      Z <- v$X[test, , drop = FALSE]
      Z[, lag_names] <- Rt - S
      Z[, c("other_1", "other_1_d1")] <- (R1 - Lt$o1$N)[, 1:2]
      Z[, c("other_2", "other_2_d1")] <- (R2 - Lt$o2$N)[, 1:2]
      Z
    }
    Z0 <- inputs(Lt$target$R, Lt$o1$R, Lt$o2$R)
    check <- max(check, abs(Z0 - v$X[test, , drop = FALSE]))
    out[test, "None"] <- pr(Z0)
    for (p in names(patterns)) for (rule in patterns[[p]]$rules) {
      hide <- patterns[[p]]$hide
      out[test, paste(p, rule, sep = " | ")] <-
        pr(inputs(fill(Lt$target, hide, rule), fill(Lt$o1, hide, rule), fill(Lt$o2, hide, rule)))
    }
  }
  list(rows = select(g, lead, year, day15, actual), pred = out, check = check)
}

fits  <- mclapply(seq_len(nrow(model_keys)), fit_masked, mc.cores = n_cores)
rows  <- bind_rows(lapply(fits, `[[`, "rows"))
P     <- do.call(rbind, lapply(fits, `[[`, "pred"))
check <- max(sapply(fits, `[[`, "check"))
rm(fits); invisible(gc())
stopifnot(check < 1e-6)                            # filled-in code rebuilds the real inputs

err2 <- (rows$actual - P)^2
yearly   <- rowsum(err2, rows$year) / as.vector(table(rows$year))
yearly15 <- rowsum(err2[rows$day15, ], rows$year[rows$day15]) / as.vector(table(rows$year[rows$day15]))

table_missing <- bind_rows(lapply(names(patterns), \(p) {
  rules <- patterns[[p]]$rules
  ref <- paste(p, rules[1], sep = " | ")
  bind_rows(lapply(rules, \(rule) {
    col  <- paste(p, rule, sep = " | ")
    yearly_gain <- yearly[, ref] - yearly[, col]
    tibble(pattern = p, rule = rule, mse = mean(err2[, col]),
           mse_day15 = mean(err2[rows$day15, col]),
           gain = mean(yearly_gain), se = sd(yearly_gain) / sqrt(length(yearly_gain)),
           years_better = sum(yearly_gain > 0))
  }))
}))

saveRDS(list(table = table_missing,
             no_missing = c(mse = mean(err2[, "None"]), mse_day15 = mean(err2[rows$day15, "None"])),
             check = check), "results/step7_missing.rds")
print(table_missing, n = 30, width = 200)
cat("Step 7 (missing values) done\n")
