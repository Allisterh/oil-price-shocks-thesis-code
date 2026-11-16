# =============================================================================
# STEP 7: FIGURES 5-11
#
# Input   : the results of Steps 2-6 (already in memory)
# Does    : draws the seven figures of the thesis; no calculations
# Method  : ggplot2
# Output  : figures/Figure5 ... Figure11 (.png)
# =============================================================================


# ---- Figure 5: quarterly oil-market shocks (Step 2) ----------------------------
fig5 <- data.frame(date  = quarter_to_date(shocks$quarter),
                   value = c(shocks$supply, shocks$aggregate, shocks$specific),
                   shock = factor(rep(shock_labels, each = nrow(shocks)), levels = shock_labels))
g <- ggplot(fig5, aes(date, value)) +
  geom_hline(yintercept = 0, colour = "grey55") +
  geom_line(colour = "#174B79", linewidth = 0.55) +
  facet_wrap(~shock, ncol = 1) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(title = "Structural oil-market shocks across the full country-response period",
       subtitle = "2002Q1–2024Q4; RAC-based monthly VAR(24), with seasonal dummies",
       x = "Calendar year", y = "Standardized quarterly shock",
       caption = "Each quarter sums three monthly innovations; standardization uses the 92 quarters. Positive supply denotes a disruption.") +
  theme_minimal(base_size = 11)
ggsave("figures/Figure5_oil_shocks.png", g, width = 12, height = 8, dpi = 220)


# ---- Figure 6: oil-market responses with 90% bootstrap bands (Step 2) ----------
g <- ggplot(irf, aes(horizon, estimate)) +
  geom_hline(yintercept = 0, colour = "grey55", linewidth = 0.3) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#174B79", alpha = 0.18) +
  geom_line(colour = "#174B79", linewidth = 0.65) +
  facet_grid(response ~ shock, scales = "free_y") +
  scale_x_continuous(breaks = c(0, 6, 12, 18, 24)) +
  labs(title = "Global oil-market responses to one-standard-deviation structural shocks",
       subtitle = "1974M01–2024M12; VAR(24) with seasonal dummies; recursive identification",
       x = "Months after shock", y = NULL,
       caption = "Pointwise 90% percentile intervals: 1,999 recursive-design Rademacher wild-bootstrap draws.\nResiduals rescaled for degrees of freedom; initial observations fixed.") +
  theme_minimal(base_size = 10) + theme(strip.text.y = element_text(size = 9))
ggsave("figures/Figure6_oil_market_responses.png", g, width = 13, height = 9, dpi = 220)


# ---- Figure 7: GDP responses of each country (Step 3) --------------------------
# Three pages with four countries each; the two countries next to each other on a
# row share the same y-axis range.
plot_country <- function(id, y_range) {
  a <- country_results[country_results$country == id, ]
  a$shock <- factor(a$shock, levels = shock_names,
                    labels = c("Oil supply\ndisruption", "Aggregate\ndemand", "Oil-specific\ndemand"))
  ggplot(a, aes(horizon / 4, estimate)) +
    geom_hline(yintercept = 0, colour = "grey45", linewidth = .35) +
    geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#174B79", alpha = .18) +
    geom_line(colour = "#174B79", linewidth = .55) +
    facet_wrap(~shock, nrow = 1) +
    coord_cartesian(ylim = y_range) +
    scale_x_continuous(breaks = 0:5) +
    labs(title = countries$name[countries$iso2 == id], x = "Years after the shock",
         y = "Cumulative real GDP response\n(log-percentage points)") +
    theme_minimal(base_size = 10) +
    theme(plot.title = element_text(size = 13, face = "bold", hjust = .5),
          strip.text = element_text(size = 10, colour = "black"),
          axis.text = element_text(size = 9, colour = "black"), axis.title = element_text(size = 10),
          panel.spacing = unit(.5, "lines"), plot.margin = margin(12, 12, 12, 12))
}

pages <- list(c("NO", "CA", "US", "GB"), c("DE", "FR", "IT", "TR"), c("SA", "NG", "KZ", "MX"))
for (p in 1:3) {
  png(sprintf("figures/Figure7_country_gdp_part%d.png", p), width = 9, height = 5.8, units = "in", res = 400)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 2)))
  for (row in 1:2) {
    pair <- pages[[p]][c(2 * row - 1, 2 * row)]
    rows <- country_results[country_results$country %in% pair, ]
    y_range <- range(0, rows$lower, rows$upper)
    for (col in 1:2) {
      print(plot_country(pair[col], y_range),
            vp = grid::viewport(layout.pos.row = row, layout.pos.col = col))
    }
  }
  dev.off()
}


# ---- Figures 8 and 9: exporters vs importers (Step 4) --------------------------
main$shock <- factor(main$shock, levels = shock_names, labels = shock_labels)
colours <- c(Exporter = "#174B79", Importer = "#B63B2D", "Exporter minus Importer" = "#174B79")

plot_groups <- function(a, title) {
  ggplot(a, aes(horizon / 4, estimate, colour = group, fill = group)) +
    geom_hline(yintercept = 0, colour = "grey50") +
    geom_ribbon(aes(ymin = lower, ymax = upper), alpha = .15, colour = NA) +
    geom_line(linewidth = .7) +
    facet_wrap(~shock, nrow = 1) +
    scale_x_continuous(breaks = 0:5) +
    scale_colour_manual(values = colours) + scale_fill_manual(values = colours) +
    labs(title = title,
         subtitle = "Previous-quarter net crude-plus-products trade; country fixed effects",
         x = "Years after shock", y = "100 × cumulative log GDP change", colour = NULL, fill = NULL,
         caption = "Pointwise 90% time-aggregated Bartlett HAC (Driscoll–Kraay-style) intervals; bandwidth max(4,h+1).\nFirst-stage shock uncertainty excluded. Group differences use the full joint covariance.") +
    theme_minimal(base_size = 11) + theme(legend.position = "bottom")
}
ggsave("figures/Figure8_exporters_importers.png",
       plot_groups(main[main$group != "Exporter minus Importer", ], "Exporter and importer GDP responses"),
       width = 12, height = 4.8, dpi = 220)
ggsave("figures/Figure9_exporter_minus_importer.png",
       plot_groups(main[main$group == "Exporter minus Importer", ], "Exporter minus importer: GDP response differences"),
       width = 12, height = 4.8, dpi = 220)


# ---- Figure 10: robustness to COVID-19 (Step 5) ---------------------------------
impact$name <- factor(countries$name[match(impact$country, countries$iso2)], levels = rev(countries$name))
g <- ggplot(impact, aes(estimate, name, colour = specification)) +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_pointrange(aes(xmin = lower, xmax = upper), position = position_dodge(width = 0.6), size = 0.3) +
  scale_colour_manual(values = c("#174B79", "#B63B2D", "#E09F3E")) +
  labs(title = "Impact GDP response to a one-SD oil supply disruption: robustness to COVID-19",
       subtitle = "A: baseline; B: shock quarters 2020Q1-2021Q4 excluded; C: oil VAR and GDP regressions end in 2019",
       x = "Real GDP response in the shock quarter (log-percentage points)", y = NULL, colour = NULL,
       caption = "Pointwise 90% Newey-West intervals. Specification C omits Saudi Arabia and Nigeria at horizons with fewer than 30 quarters.") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom")
ggsave("figures/Figure10_robustness_covid.png", g, width = 10, height = 7, dpi = 220, bg = "white")


# ---- Figure 11: shocks with the four crisis episodes shaded (Step 6) ------------
shade <- data.frame(episode = factor(episodes$episode, levels = episodes$episode),
                    from = quarter_to_date(episodes$start),
                    to   = quarter_to_date(episodes$end) + 91)     # to the end of the last quarter
g <- ggplot(fig5) +                                                # same data as Figure 5
  geom_rect(data = shade, aes(xmin = from, xmax = to, ymin = -Inf, ymax = Inf, fill = episode), alpha = 0.25) +
  geom_hline(yintercept = 0, colour = "grey55") +
  geom_line(aes(date, value), colour = "#174B79", linewidth = 0.55) +
  facet_wrap(~shock, ncol = 1) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_fill_manual(values = c("#B63B2D", "#E09F3E", "#6A4C93", "#2A9D8F")) +
  labs(title = "Structural oil-market shocks and four crisis episodes",
       subtitle = "Shaded: 2008Q3-2009Q2, 2014Q3-2016Q1, 2020Q1-2020Q4, 2022Q1-2022Q4",
       x = "Calendar year", y = "Standardized quarterly shock", fill = NULL,
       caption = "Same shocks as Figure 5. Positive supply denotes a disruption.") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom")
ggsave("figures/Figure11_crisis_episodes.png", g, width = 12, height = 8, dpi = 220, bg = "white")

cat("Step 7 done: Figures 5-11.\n")
