# =============================================================================
# STEP 2: OIL-MARKET SHOCKS                    (thesis Sections 4.2 and 5.1)
#
# Input   : oil (Step 1): world oil production growth, global real activity
#           (IGREA) and the real oil price, monthly 1974M01-2024M12
# Does    : (1) estimates the oil-market VAR
#           (2) recovers the three structural shocks, sums them to quarters and
#               standardises them (these are the shocks used in Steps 3-6)
#           (3) model checks: stability, Portmanteau, Breusch-Godfrey and ARCH tests
#           (4) wild bootstrap: bootstrap p-values for the two tests and 90%
#               bands for the oil-market impulse responses
# Method  : VAR(24) with a constant and 11 seasonal dummies; recursive (Cholesky)
#           identification, ordering production -> activity -> price (Kilian 2009);
#           1,999-draw recursive-design Rademacher wild bootstrap
# Output  : results/quarterly_oil_shocks.csv, results/var_model_checks.csv,
#           results/oil_market_responses.csv (Figures 5-6: see 7_figures.R)
# Note    : the bootstrap takes a few minutes.
# =============================================================================


# ---- 1. Estimate the VAR -------------------------------------------------------
y <- as.matrix(oil[c("production_growth", "igrea", "real_oil_price")])
var_model <- VAR(y, p = 24, type = "const", season = 12)


# ---- 2. Quarterly structural shocks (see quarterly_shocks() in functions.R) ---
shocks <- quarterly_shocks(var_model, oil$date)
stopifnot(nrow(shocks) == 92)
write.csv(shocks, "results/quarterly_oil_shocks.csv", row.names = FALSE)


# ---- 3. Model checks -----------------------------------------------------------
max_root <- max(roots(var_model))                                     # < 1 = stable
pt_test  <- serial.test(var_model, lags.pt = 36, type = "PT.adjusted")$serial
bg_test  <- serial.test(var_model, lags.bg = 24, type = "BG")$serial
arch_test <- arch.test(var_model, lags.multi = 5, multivariate.only = TRUE)$arch.mul  # heteroskedasticity


# ---- 4. Wild bootstrap ---------------------------------------------------------
# Each draw: flip the sign of every month's residuals at random (+1 or -1),
# rebuild the data month by month with the estimated VAR, re-estimate the VAR,
# and store the two test statistics and the impulse responses.
coefs <- Bcoef(var_model)                                   # 3 x 84 coefficient matrix
deterministic <- as.matrix(var_model$datamat[, c("const", paste0("sd", 1:11))])  # constant + seasonal dummies
u <- residuals(var_model)
u <- u * sqrt(nrow(u) / (nrow(u) - ncol(coefs)))            # degrees-of-freedom rescaling

n_draws <- 1999
pt_boot <- numeric(n_draws)
bg_boot <- numeric(n_draws)
irf_boot <- array(NA, c(3, 3, 25, n_draws))

set.seed(20261005)
for (b in 1:n_draws) {
  u_star <- u * sample(c(-1, 1), nrow(u), replace = TRUE)
  y_star <- y                                               # first 24 months stay as observed
  for (t in 25:nrow(y)) {
    lags <- as.vector(t(y_star[(t - 1):(t - 24), ]))        # y(t-1), y(t-2), ..., y(t-24)
    y_star[t, ] <- coefs %*% c(lags, deterministic[t - 24, ]) + u_star[t - 24, ]
  }
  var_star <- VAR(y_star, p = 24, type = "const", season = 12)
  pt_boot[b] <- serial.test(var_star, lags.pt = 36, type = "PT.adjusted")$serial$statistic
  bg_boot[b] <- serial.test(var_star, lags.bg = 24, type = "BG")$serial$statistic
  irf_boot[, , , b] <- structural_irf(var_star)
  if (b %% 200 == 0) cat("  bootstrap draw", b, "of", n_draws, "\n")
}

model_checks <- data.frame(
  test = c("Max. root of companion matrix", "Portmanteau (36 lags)", "Breusch-Godfrey (24 lags)",
           "Multivariate ARCH (5 lags)"),
  statistic = c(max_root, pt_test$statistic, bg_test$statistic, arch_test$statistic),
  asymptotic_p = c(NA, pt_test$p.value, bg_test$p.value, arch_test$p.value),
  wild_bootstrap_p = c(NA, (1 + sum(pt_boot >= pt_test$statistic)) / (n_draws + 1),
                           (1 + sum(bg_boot >= bg_test$statistic)) / (n_draws + 1), NA))
write.csv(model_checks, "results/var_model_checks.csv", row.names = FALSE)
print(model_checks)


# ---- 5. Impulse responses with 90% bootstrap bands -----------------------------
responses <- c("Oil production growth (percentage points)", "Global activity (index points)",
               "Real oil price (log percent)")
irf <- expand.grid(response = 1:3, shock = 1:3, horizon = 0:24)   # same order as the arrays
irf$estimate <- as.vector(structural_irf(var_model))
irf$lower <- as.vector(apply(irf_boot, 1:3, quantile, probs = (1 - ci_level) / 2))   # 5th percentile
irf$upper <- as.vector(apply(irf_boot, 1:3, quantile, probs = 1 - (1 - ci_level) / 2))   # 95th
irf$response <- factor(responses[irf$response], levels = responses)
irf$shock <- factor(shock_labels[irf$shock], levels = shock_labels)
write.csv(irf, "results/oil_market_responses.csv", row.names = FALSE)

cat("Step 2 done: oil shocks and model checks.\n")
