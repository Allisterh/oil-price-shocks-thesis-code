# =============================================================================
# Settings and the few functions that several steps share.
# =============================================================================

# ---- Settings ----------------------------------------------------------------

# The 12 countries, in the order used in the thesis tables
countries <- data.frame(
  iso2 = c("NO", "CA", "US", "GB", "DE", "FR", "IT", "TR", "SA", "NG", "KZ", "MX"),
  name = c("Norway", "Canada", "United States", "United Kingdom", "Germany", "France",
           "Italy", "Turkey", "Saudi Arabia", "Nigeria", "Kazakhstan", "Mexico"))

shock_names  <- c("supply", "aggregate", "specific")
shock_labels <- c("Oil supply disruption", "Aggregate demand", "Oil-specific demand")

ci_level <- 0.90                       # 90% confidence intervals = 10% significance level
z <- qnorm(1 - (1 - ci_level) / 2)     # 1.645


# ---- Dates -------------------------------------------------------------------

# "2008-05-01" -> "2008Q2"
to_quarter <- function(date) {
  month <- as.integer(substr(date, 6, 7))
  paste0(substr(date, 1, 4), "Q", (month - 1) %/% 3 + 1)
}

# "2008Q2" -> first day of the quarter as a Date (for the x-axis of figures)
quarter_to_date <- function(quarter) {
  first_month <- 3 * as.integer(substr(quarter, 6, 6)) - 2
  as.Date(paste0(substr(quarter, 1, 4), "-", first_month, "-01"))
}


# ---- Earlier and later quarters within a country -----------------------------
# The panel has one row per country and quarter, in time order within each
# country, and every country has every quarter (missing GDP is NA, not a missing
# row). So "k quarters earlier" is simply the value k rows above it.

lag_q  <- function(x, k, country) ave(x, country, FUN = function(v) c(rep(NA, k), v)[seq_along(v)])
lead_q <- function(x, h, country) ave(x, country, FUN = function(v) c(v, rep(NA, h))[seq_along(v) + h])


# ---- Oil-market VAR: structural shocks and impulse responses (Step 2) --------

# Cholesky impact matrix of the VAR. The sign of the first shock is reversed so
# that a positive supply shock means less oil (a supply disruption).
impact_matrix <- function(var_model) {
  t(chol(cov(residuals(var_model)))) %*% diag(c(-1, 1, 1))
}

# Monthly structural shocks -> sum within each quarter from 2002Q1 ->
# standardise each series to mean 0 and standard deviation 1
quarterly_shocks <- function(var_model, dates) {
  monthly <- t(solve(impact_matrix(var_model), t(residuals(var_model))))
  m <- data.frame(quarter = to_quarter(dates[-(1:24)]), monthly)   # first 24 months are lags
  names(m) <- c("quarter", shock_names)
  m <- m[m$quarter >= "2002Q1", ]
  q <- aggregate(cbind(supply, aggregate, specific) ~ quarter, data = m, FUN = sum)
  for (s in shock_names) q[[s]] <- (q[[s]] - mean(q[[s]])) / sd(q[[s]])
  q
}

# Responses of the three oil-market variables to each one-SD structural shock,
# months 0 to 24. Result: array [response variable, shock, month].
structural_irf <- function(var_model) {
  irf <- Phi(var_model, nstep = 24)              # reduced-form responses (vars package)
  B <- impact_matrix(var_model)
  for (h in 1:25) irf[, , h] <- irf[, , h] %*% B
  irf
}


# ---- Local projections (Steps 3-5) ------------------------------------------

# Add the quarterly shocks and the lagged control variables to the GDP panel
make_lp_data <- function(panel, shocks) {
  d <- merge(panel, shocks, by = "quarter")      # keeps the quarters that have shocks
  d <- d[order(d$iso2, d$quarter), ]
  d$growth <- d$log_gdp - lag_q(d$log_gdp, 1, d$iso2)   # quarterly GDP growth
  for (k in 1:4) {
    d[[paste0("growth_l", k)]]    <- lag_q(d$growth, k, d$iso2)
    d[[paste0("supply_l", k)]]    <- lag_q(d$supply, k, d$iso2)
    d[[paste0("aggregate_l", k)]] <- lag_q(d$aggregate, k, d$iso2)
    d[[paste0("specific_l", k)]]  <- lag_q(d$specific, k, d$iso2)
  }
  # Shock x group variables for the panel equation
  for (s in shock_names) {
    d[[paste0(s, "_E")]] <- d[[s]] * d$exporter
    d[[paste0(s, "_I")]] <- d[[s]] * d$importer
  }
  d
}

# Dependent variable for horizon h: 100 x [log GDP(t+h) - log GDP(t-1)]
add_response <- function(d, h) {
  d$response <- lead_q(d$log_gdp, h, d$iso2) - lag_q(d$log_gdp, 1, d$iso2)
  d
}

# Country equation (thesis Section 4.3): one regression per country and horizon
country_equation <- response ~ supply + aggregate + specific +
  growth_l1 + growth_l2 + growth_l3 + growth_l4 +
  supply_l1 + supply_l2 + supply_l3 + supply_l4 +
  aggregate_l1 + aggregate_l2 + aggregate_l3 + aggregate_l4 +
  specific_l1 + specific_l2 + specific_l3 + specific_l4

# Panel equation (thesis Section 4.3): all countries together; country fixed effects, exporter dummy,
# and separate shock coefficients for exporters (_E) and importers (_I)
group_equation <- response ~ factor(iso2) + exporter +
  supply_E + aggregate_E + specific_E + supply_I + aggregate_I + specific_I +
  growth_l1 + growth_l2 + growth_l3 + growth_l4 +
  supply_l1 + supply_l2 + supply_l3 + supply_l4 +
  aggregate_l1 + aggregate_l2 + aggregate_l3 + aggregate_l4 +
  specific_l1 + specific_l2 + specific_l3 + specific_l4

# HAC covariance matrix with Bartlett weights and bandwidth L.
# Regression scores (regressors x residual) are first added up within each
# quarter: for one country this changes nothing (Newey-West); for the panel it
# gives Driscoll-Kraay standard errors. Quarters are matched by date, so quarters
# removed from the sample (robustness check B) count as a gap.
# Steps 3 and 4 check that the result equals sandwich::NeweyWest / vcovPL.
hac_vcov <- function(model, time_index, L) {
  X <- model.matrix(model)
  scores <- rowsum(X * residuals(model), time_index)      # one row per quarter
  quarters <- as.integer(rownames(scores))
  S <- crossprod(scores)
  for (k in 1:L) {
    now  <- which((quarters - k) %in% quarters)            # quarters that have a quarter k earlier
    then <- match(quarters[now] - k, quarters)
    A <- crossprod(scores[now, , drop = FALSE], scores[then, , drop = FALSE])
    S <- S + (1 - k / (L + 1)) * (A + t(A))
  }
  n <- nrow(X); p <- ncol(X)
  bread <- solve(crossprod(X))
  bread %*% S %*% bread * n / (n - p)                      # small-sample correction n/(n-p)
}

# Estimate the country equation for every country at horizon h
country_lp <- function(d, h) {
  out <- NULL
  for (id in countries$iso2) {
    a <- na.omit(d[d$iso2 == id, c("time_index", all.vars(country_equation))])
    if (nrow(a) < 30) next          # too few quarters (only happens in robustness check C)
    model <- lm(country_equation, data = a)
    se <- sqrt(diag(hac_vcov(model, a$time_index, L = max(4, h + 1))))
    out <- rbind(out, data.frame(country = id, horizon = h, shock = shock_names,
                                 estimate = coef(model)[shock_names], se = se[shock_names],
                                 observations = nrow(a)))
  }
  out$lower <- out$estimate - z * out$se
  out$upper <- out$estimate + z * out$se
  out$significant <- out$lower > 0 | out$upper < 0          # interval excludes zero
  rownames(out) <- NULL
  out
}

# Estimate the panel equation at horizon h with bandwidth L: exporter response,
# importer response and their difference for each shock
group_lp <- function(d, h, L = max(4, h + 1)) {
  a <- na.omit(d[, c("time_index", all.vars(group_equation))])   # drops unclassified quarters
  model <- lm(group_equation, data = a)
  b <- coef(model)
  V <- hac_vcov(model, a$time_index, L)
  out <- NULL
  for (s in shock_names) {
    E <- paste0(s, "_E")
    I <- paste0(s, "_I")
    out <- rbind(out, data.frame(
      horizon = h, shock = s, group = c("Exporter", "Importer", "Exporter minus Importer"),
      estimate = c(b[E], b[I], b[E] - b[I]),
      se = sqrt(c(V[E, E], V[I, I], V[E, E] + V[I, I] - 2 * V[E, I])),   # difference uses the covariance
      observations = nrow(a)))
  }
  out$lower <- out$estimate - z * out$se
  out$upper <- out$estimate + z * out$se
  out$significant <- out$lower > 0 | out$upper < 0
  out$p_value <- 2 * pnorm(-abs(out$estimate / out$se))
  rownames(out) <- NULL
  out
}

# Table cell: "estimate [lower, upper]"
cell <- function(r) sprintf("%.2f [%.2f, %.2f]", r$estimate, r$lower, r$upper)
