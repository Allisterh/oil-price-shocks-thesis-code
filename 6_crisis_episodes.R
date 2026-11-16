# =============================================================================
# STEP 6: FOUR CRISIS EPISODES                     (thesis Section 6.2, Box 1)
#
# Input   : shocks (Step 2) and panel (Step 1)
# Does    : (1) adds up each shock over the quarters of four episodes
#           (2) observed real GDP change in each country, from the quarter before
#               the episode to its last quarter (100 x log change)
# Method  : descriptive only, no new estimation. GDP losses are not attributed to
#           oil shocks with the Step 3 coefficients: for COVID-19 this would be
#           circular, because those coefficients are driven by 2020Q2 (Step 5).
# Output  : results/crisis_episode_shocks.csv, results/crisis_episode_gdp_changes.csv
#           (Figure 11: see 7_figures.R)
# =============================================================================

episodes <- data.frame(
  episode = c("Global financial crisis", "Oil price collapse", "COVID-19", "Russia-Ukraine war"),
  start   = c("2008Q3", "2014Q3", "2020Q1", "2022Q1"),
  before  = c("2008Q2", "2014Q2", "2019Q4", "2021Q4"),     # quarter before the episode
  end     = c("2009Q2", "2016Q1", "2020Q4", "2022Q4"))


# ---- 1. Sum of each shock during each episode ------------------------------------
episode_shocks <- episodes[c("episode", "start", "end")]
for (s in shock_names) {
  episode_shocks[[s]] <- sapply(1:4, function(i)
    sum(shocks[[s]][shocks$quarter >= episodes$start[i] & shocks$quarter <= episodes$end[i]]))
}
write.csv(episode_shocks, "results/crisis_episode_shocks.csv", row.names = FALSE)
print(episode_shocks, digits = 2)


# ---- 2. Observed GDP change in each country during each episode ------------------
gdp_change <- data.frame(Country = countries$name)
gdp_change$Group <- sapply(countries$iso2, function(id)            # most frequent trade status
  names(which.max(table(panel$group[panel$iso2 == id]))))
for (i in 1:4) {
  gdp_change[[episodes$episode[i]]] <- sapply(countries$iso2, function(id) {
    p <- panel[panel$iso2 == id, ]
    round(p$log_gdp[p$quarter == episodes$end[i]] - p$log_gdp[p$quarter == episodes$before[i]], 2)
  })                                                               # NA if no GDP data yet
}
write.csv(gdp_change, "results/crisis_episode_gdp_changes.csv", row.names = FALSE)
print(gdp_change)

cat("Step 6 done: crisis episode tables.\n")
