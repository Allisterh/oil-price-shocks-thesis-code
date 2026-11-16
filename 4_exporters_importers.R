# =============================================================================
# STEP 4: NET OIL EXPORTERS vs IMPORTERS          (thesis Sections 4.3 and 5.3)
#
# Input   : the regression data of Step 3 (d), including the previous-quarter
#           exporter / importer status from Step 1
# Does    : estimates the panel equation (thesis Section 4.3) once per horizon
#           h = 0, ..., 20 on all
#           countries together (only quarters with a known trade status):
#
#             100 x [log GDP(t+h) - log GDP(t-1)] = country effect + c exporter(t)
#                 + each shock x exporter(t) + each shock x importer(t)
#                 + 4 lags of GDP growth + 4 lags of each shock + u
#
#           and the exporter-minus-importer difference for each shock and horizon
# Method  : panel local projections with country fixed effects; Driscoll-Kraay
#           standard errors, bandwidth max(4, h+1) (fixed bandwidth 4 as a
#           sensitivity check); the difference uses the joint covariance;
#           Benjamini-Hochberg adjustment over the 63 difference tests
# Output  : results/group_gdp_responses_all_horizons.csv,
#           results/group_gdp_responses_selected_horizons.csv
#           (Figures 8-9: see 7_figures.R)
# =============================================================================


# ---- 1. Estimate the panel equation for every horizon (see functions.R) ------
group_results <- NULL
for (h in 0:20) {
  d <- add_response(d, h)
  group_results <- rbind(group_results,
                         cbind(bandwidth = "max(4, h+1)", group_lp(d, h, L = max(4, h + 1))),
                         cbind(bandwidth = "fixed 4",     group_lp(d, h, L = 4)))
}

# Benjamini-Hochberg adjusted p-values for the 63 exporter-minus-importer tests
group_results$p_bh <- NA
for (bw in c("max(4, h+1)", "fixed 4")) {
  rows <- group_results$bandwidth == bw & group_results$group == "Exporter minus Importer"
  group_results$p_bh[rows] <- p.adjust(group_results$p_value[rows], method = "BH")
}
write.csv(group_results, "results/group_gdp_responses_all_horizons.csv", row.names = FALSE)

main <- group_results[group_results$bandwidth == "max(4, h+1)", ]
diffs <- main[main$group == "Exporter minus Importer", ]
cat("Exporter-minus-importer differences with p < 0.10:", sum(diffs$p_value < 0.10),
    "unadjusted,", sum(diffs$p_bh < 0.10), "after Benjamini-Hochberg (of 63).",
    "Smallest adjusted p-value:", round(min(diffs$p_bh), 2), "\n")


# ---- 2. Check: our standard errors = the sandwich package (h = 0) --------------
d <- add_response(d, 0)
a <- na.omit(d[, c("time_index", all.vars(group_equation))])
model <- lm(group_equation, data = a)
stopifnot(all.equal(hac_vcov(model, a$time_index, L = 4),
                    vcovPL(model, cluster = ~iso2, order.by = ~time_index, lag = 4,
                           kernel = "Bartlett", adjust = TRUE, fix = FALSE)))


# ---- 3. Values quoted in Section 5.3: impact, 1, 3 and 5 years -----------------
tab <- data.frame(Shock     = main$shock[main$horizon == 0],
                  Group     = main$group[main$horizon == 0],
                  Impact    = cell(main[main$horizon == 0, ]),
                  `1 year`  = cell(main[main$horizon == 4, ]),
                  `3 years` = cell(main[main$horizon == 12, ]),
                  `5 years` = cell(main[main$horizon == 20, ]), check.names = FALSE)
write.csv(tab, "results/group_gdp_responses_selected_horizons.csv", row.names = FALSE)

cat("Step 4 done: exporter and importer responses.\n")
