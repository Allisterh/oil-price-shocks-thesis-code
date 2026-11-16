# =============================================================================
# STEP 1: DATA                                             (thesis Section 4.1)
#
# Input   : the files in data/ (World Bank GEM real GDP, JODI-Oil trade, EIA world
#           oil production, Dallas Fed IGREA, US CPI, EIA refiner acquisition cost)
# Does    : builds two data sets
#           - panel: 12 countries x 92 quarters (2002Q1-2024Q4): log real GDP and
#             net oil-exporter / importer status in the previous quarter
#           - oil:   612 months (1974M01-2024M12) of the three oil-market variables
# Method  : data preparation only, no estimation
# Output  : results/country_panel.csv, results/oil_market_monthly.csv
# =============================================================================


# ---- 1. Real GDP (seasonally adjusted, constant local currency) --------------
gem <- read_excel("data/gem_real_gdp_quarterly.xlsx", sheet = "quarterly",
                  na = c("", "NA"), .name_repair = "minimal")
names(gem)[1] <- "quarter"
gem <- gem[!is.na(gem$quarter) & gem$quarter >= "2002Q1" & gem$quarter <= "2024Q4", ]

panel <- data.frame(
  iso2    = rep(countries$iso2, each = nrow(gem)),
  country = rep(countries$name, each = nrow(gem)),
  quarter = rep(gem$quarter, times = nrow(countries)),
  gdp     = as.numeric(unlist(gem[countries$name])))
panel$year <- as.integer(substr(panel$quarter, 1, 4))
panel$time_index <- 4 * (panel$year - 2002) + as.integer(substr(panel$quarter, 6, 6))  # 2002Q1 = 1

# GDP index with the country's 2010 average = 100, then 100 x log
panel$log_gdp <- NA
for (id in countries$iso2) {
  rows <- panel$iso2 == id
  gdp_2010 <- mean(panel$gdp[rows & panel$year == 2010])
  panel$log_gdp[rows] <- 100 * log(100 * panel$gdp[rows] / gdp_2010)
}


# ---- 2. Net oil exports (crude oil + oil products, exports - imports) --------
jodi <- rbind(read.csv("data/jodi_crude_trade_monthly_2002_2024.csv"),
              read.csv("data/jodi_total_products_secondary_monthly_2002_2024.csv"))
jodi$value <- suppressWarnings(as.numeric(jodi$OBS_VALUE))        # "-" or "x" = missing
imports <- jodi$FLOW_BREAKDOWN == "TOTIMPSB"
jodi$value[imports] <- -jodi$value[imports]                       # imports count negative
jodi$quarter <- to_quarter(jodi$TIME_PERIOD)

# Quarterly sum of 12 numbers (2 products x exports/imports x 3 months).
# If any of them is missing the quarter stays missing (it is not set to zero).
net <- aggregate(value ~ REF_AREA + quarter, data = jodi, FUN = sum, na.action = na.pass)
panel$net_oil_exports <- net$value[match(paste(panel$iso2, panel$quarter),
                                         paste(net$REF_AREA, net$quarter))]

# A shock in quarter t uses the trade status of quarter t-1
net_before <- lag_q(panel$net_oil_exports, 1, panel$iso2)
panel$exporter <- ifelse(net_before > 0, 1, ifelse(net_before < 0, 0, NA))   # 0 or missing: no group
panel$importer <- 1 - panel$exporter
panel$group <- ifelse(panel$exporter == 1, "Exporter", "Importer")


# ---- 3. Monthly oil-market variables (as in Kilian 2009) ---------------------
production <- read.csv("data/eia_world_crude_bulk_monthly.csv")
production$production_growth <- c(NA, 100 * diff(log(production$world_oil_production_tbpd)))
igrea <- read.csv("data/IGREA_DallasFed_monthly.csv", col.names = c("date", "igrea"))
cpi   <- read.csv("data/CPIAUCSL_US_monthly.csv", col.names = c("date", "us_cpi"))
rac   <- read_excel("data/EIA_US_imported_crude_refiner_acquisition_monthly.xls",
                    sheet = "Data 1", skip = 3, col_names = c("date", "rac"),
                    col_types = c("date", "numeric"))
rac$date <- format(rac$date, "%Y-%m-01")          # EIA dates are the 15th of the month

oil <- merge(merge(merge(production, igrea), cpi), rac)
oil <- oil[oil$date >= "1974-01-01" & oil$date <= "2024-12-01", ]
oil$real_oil_price <- 100 * log(100 * oil$rac / oil$us_cpi)       # real oil price, 100 x log


stopifnot(nrow(panel) == 12 * 92, nrow(oil) == 612, !anyNA(oil))
write.csv(panel, "results/country_panel.csv", row.names = FALSE)
write.csv(oil, "results/oil_market_monthly.csv", row.names = FALSE)
cat("Step 1 done: 12 countries x 92 quarters, 612 months of oil-market data.\n")
