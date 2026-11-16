# =============================================================================
# STEP 5: ROBUSTNESS TO THE COVID-19 PERIOD               (thesis Section 5.4)
#
# Input   : panel and oil (Step 1), shocks (Step 2), the country and panel equations
# Does    : re-estimates the country and group regressions of Steps 3-4 in three
#           samples, because the 2020Q2 supply shock (about 6 SD) coincides with
#           the pandemic GDP collapse:
#             A  Baseline          : as in Sections 5.2-5.3
#             B  Excluding COVID   : drops regressions whose shock quarter is in
#                                    2020Q1-2021Q4
#             C  Pre-COVID         : oil VAR re-estimated on 1974M01-2019M12, shocks
#                                    re-standardised over 2002Q1-2019Q4, GDP data
#                                    up to 2019Q4 only
# Method  : the same local projections, 90% intervals and Benjamini-Hochberg
#           adjustment as Steps 3-4; specification C repeats the VAR of Step 2
# Output  : results/Table8_robustness_covid.csv, results/robustness_summary.csv,
#           results/robustness_country_all_horizons.csv,
#           results/robustness_group_differences.csv (Figure 10: see 7_figures.R)
# =============================================================================

covid_quarters <- c("2020Q1", "2020Q2", "2020Q3", "2020Q4", "2021Q1", "2021Q2", "2021Q3", "2021Q4")
specs <- c("A Baseline", "B Excluding COVID", "C Pre-COVID")


# ---- 1. Pre-COVID oil shocks (specification C) ---------------------------------
oil_pre <- oil[oil$date <= "2019-12-01", ]
var_pre <- VAR(as.matrix(oil_pre[c("production_growth", "igrea", "real_oil_price")]),
               p = 24, type = "const", season = 12)
shocks_pre <- quarterly_shocks(var_pre, oil_pre$date)            # 2002Q1-2019Q4

d_full <- make_lp_data(panel, shocks)          # used by A and B
d_pre  <- make_lp_data(panel, shocks_pre)      # used by C (ends in 2019Q4)


# ---- 2. Estimate the three specifications ----------------------------------------
robust_country <- NULL
robust_group <- NULL
for (h in 0:20) {
  A <- add_response(d_full, h)
  B <- A[!(A$quarter %in% covid_quarters), ]
  C <- add_response(d_pre, h)
  robust_country <- rbind(robust_country,
                          cbind(specification = specs[1], country_lp(A, h)),
                          cbind(specification = specs[2], country_lp(B, h)),
                          cbind(specification = specs[3], country_lp(C, h)))
  robust_group <- rbind(robust_group,
                        cbind(specification = specs[1], group_lp(A, h)),
                        cbind(specification = specs[2], group_lp(B, h)),
                        cbind(specification = specs[3], group_lp(C, h)))
}
robust_group <- robust_group[robust_group$group == "Exporter minus Importer", ]
robust_group$p_bh <- ave(robust_group$p_value, robust_group$specification,   # 63 tests per sample
                         FUN = function(p) p.adjust(p, method = "BH"))

stopifnot(all.equal(robust_country$estimate[robust_country$specification == specs[1]],
                    country_results$estimate))                    # A is the baseline of Step 3
write.csv(robust_country, "results/robustness_country_all_horizons.csv", row.names = FALSE)
write.csv(robust_group, "results/robustness_group_differences.csv", row.names = FALSE)


# ---- 3. Table 8: impact response to a supply disruption --------------------------
impact <- robust_country[robust_country$shock == "supply" & robust_country$horizon == 0, ]
table8 <- data.frame(Country = countries$name)
for (sp in specs) {
  r <- impact[impact$specification == sp, ]
  table8[[sp]] <- cell(r[match(countries$iso2, r$country), ])
}
write.csv(table8, "results/Table8_robustness_covid.csv", row.names = FALSE)


# ---- 4. Summary: how many impact responses are significant in each sample? ------
robust_summary <- NULL
for (sp in specs) for (s in shock_names) {
  r <- robust_country[robust_country$specification == sp & robust_country$shock == s &
                        robust_country$horizon == 0, ]
  g <- robust_group[robust_group$specification == sp & robust_group$shock == s, ]
  robust_summary <- rbind(robust_summary, data.frame(
    specification = sp, shock = s, countries = nrow(r),
    impact_negative = sum(r$estimate < 0),
    impact_significant_negative = sum(r$upper < 0),
    impact_significant_positive = sum(r$lower > 0),
    group_differences_p_below_10pct = sum(g$p_value < 0.10),
    group_differences_after_BH = sum(g$p_bh < 0.10)))
}
write.csv(robust_summary, "results/robustness_summary.csv", row.names = FALSE)
print(robust_summary)
print(tapply(robust_group$p_bh, robust_group$specification, min))   # smallest adjusted p-value

cat("Step 5 done: Table 8 and robustness summary.\n")
