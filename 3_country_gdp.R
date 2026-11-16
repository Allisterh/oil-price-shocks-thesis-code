# =============================================================================
# STEP 3: GDP RESPONSES OF EACH COUNTRY          (thesis Sections 4.3 and 5.2)
#
# Input   : panel (Step 1) and the quarterly shocks (Step 2)
# Does    : estimates the country equation (thesis Section 4.3) for each of the
#           12 countries and each horizon
#           h = 0, ..., 20 quarters (12 x 21 = 252 regressions):
#
#             100 x [log GDP(t+h) - log GDP(t-1)] = a + b1 supply(t) + b2 aggregate(t)
#                 + b3 specific(t) + 4 lags of GDP growth + 4 lags of each shock + u
#
#           b1, b2, b3 = cumulative GDP response to a one-SD shock after h quarters
# Method  : local projections (Jorda 2005), OLS; Newey-West standard errors with
#           bandwidth max(4, h+1); 90% interval = estimate +/- 1.645 x SE
# Output  : results/country_gdp_responses_all_horizons.csv, Tables 5-7
#           (Figure 7: see 7_figures.R)
# =============================================================================


# ---- 1. Estimate the country equation for every horizon (see functions.R) ----
d <- make_lp_data(panel, shocks)
country_results <- NULL
for (h in 0:20) {
  d <- add_response(d, h)
  country_results <- rbind(country_results, country_lp(d, h))
}
write.csv(country_results, "results/country_gdp_responses_all_horizons.csv", row.names = FALSE)


# ---- 2. Check: our standard errors = the sandwich package (United States, h = 20)
a <- na.omit(d[d$iso2 == "US", c("time_index", all.vars(country_equation))])
model <- lm(country_equation, data = a)
stopifnot(all.equal(hac_vcov(model, a$time_index, L = 21),
                    NeweyWest(model, lag = 21, prewhite = FALSE, adjust = TRUE)))


# ---- 3. Tables 5-7: impact, 1 year, 3 years and 5 years after the shock --------
table_files <- c(supply = "Table5_supply.csv", aggregate = "Table6_aggregate_demand.csv",
                 specific = "Table7_oil_specific_demand.csv")
for (s in shock_names) {
  r <- country_results[country_results$shock == s, ]
  tab <- data.frame(Country   = countries$name,
                    Impact    = cell(r[r$horizon == 0, ]),
                    `1 year`  = cell(r[r$horizon == 4, ]),
                    `3 years` = cell(r[r$horizon == 12, ]),
                    `5 years` = cell(r[r$horizon == 20, ]), check.names = FALSE)
  write.csv(tab, file.path("results", table_files[s]), row.names = FALSE)
}

cat("Step 3 done: 756 country estimates, Tables 5-7.\n")
