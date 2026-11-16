# Code for "The Effects of Oil Price Changes: An International Perspective"

M. Zedan Aydemir, M.Sc. International Economic Policy, University of Würzburg

This folder reproduces every empirical table and figure in the thesis (Tables 5–8, Figures 5–11, Box 1).
Steps 1–6 do the calculations; all figures are drawn in Step 7, so the analysis files contain only the analysis.

## At a glance

- **Question.** How do oil supply and demand shocks affect real GDP in 12 countries, and do oil exporters and importers respond differently?
- **Shocks.** A VAR(24) on monthly oil-market data (1974–2024), identified with a Cholesky decomposition and checked with a wild bootstrap.
- **Responses.** Local projections for each country, and a panel local projection comparing exporters with importers (2002Q1–2024Q4).
- **Inference.** Newey–West and Driscoll–Kraay standard errors, 90% bands, and a Benjamini–Hochberg adjustment across the 63 group tests.
- **Robustness.** Steps 3–4 re-run on three samples without COVID-19.
- **Reproducibility.** One entry point (`run_all.R`), fixed random seed, base R plus four packages; `results/sessionInfo.txt` records the package versions.

## How to run

1. Double-click `thesis_code.Rproj` to open the folder in RStudio.
2. Open `run_all.R` and click **Source**. Any missing packages (readxl, vars, sandwich, ggplot2) are installed automatically.
   If clicking Source does nothing, type `source("run_all.R")` in the Console and press Enter.
3. The run takes about 3–5 minutes. Most of that time is the bootstrap in Step 2.

Tables are written to `results/` and figures to `figures/`. The random seed is fixed, so every run gives the same numbers.

## The seven steps

Each script begins with a short header that lists its **Input**, what it **Does**, the **Method** and the **Output**.

| Script | Thesis section | What it does | Output |
|---|---|---|---|
| `functions.R` | 4.3 | Holds the settings (12 countries, 90% level), the country and panel regression equations of Section 4.3, and the standard-error function | none |
| `1_data.R` | 4.1 | Builds the GDP panel (12 countries × 2002Q1–2024Q4), net oil-trade status and the monthly oil-market data (1974–2024) | `country_panel.csv`, `oil_market_monthly.csv` |
| `2_oil_shocks.R` | 4.2, 5.1 | Estimates the VAR(24), identifies the shocks with a Cholesky decomposition, runs the model checks and the wild bootstrap | `quarterly_oil_shocks.csv`, `var_model_checks.csv` |
| `3_country_gdp.R` | 4.3, 5.2 | Country equation: one local projection per country and horizon | Tables 5–7 |
| `4_exporters_importers.R` | 4.3, 5.3 | Panel equation: local projection for exporters vs. importers, with Benjamini–Hochberg adjustment | `group_gdp_responses_*.csv` |
| `5_robustness_covid.R` | 5.4 | Re-runs Steps 3–4 without COVID-19 (samples A, B, C) | Table 8 |
| `6_crisis_episodes.R` | 6.2 | Shock sums and observed GDP changes for four crisis episodes (descriptive only) | Box 1 |
| `7_figures.R` | 5.1–6.2 | Draws all figures from the results of Steps 2–6; no calculations | Figures 5–11 |

## Where the numbers in the text come from

- **Section 4.2.** The maximum root (0.985), the bootstrap p-values (0.093, 0.408) and the ARCH test for heteroskedasticity (p < 0.001) are in `results/var_model_checks.csv`.
- **Section 5.2 and Tables 5–7.** See `results/Table5_supply.csv`, `Table6_aggregate_demand.csv` and `Table7_oil_specific_demand.csv`.
- **Section 5.3.** The values are in `results/group_gdp_responses_selected_horizons.csv`. The full set of 63 tests is in `group_gdp_responses_all_horizons.csv`.
- **Section 5.4 and Table 8.** See `results/Table8_robustness_covid.csv` and `robustness_summary.csv`.
- **Box 1.** See `results/crisis_episode_shocks.csv` and `crisis_episode_gdp_changes.csv`.

## Data (`data/`)

| File | Source | Used for |
|---|---|---|
| `gem_real_gdp_quarterly.xlsx` | World Bank, Global Economic Monitor | Real GDP, seasonally adjusted |
| `jodi_crude_trade_monthly_2002_2024.csv` | JODI-Oil World Database | Crude-oil exports and imports |
| `jodi_total_products_secondary_monthly_2002_2024.csv` | JODI-Oil World Database | Oil-product exports and imports |
| `eia_world_crude_bulk_monthly.csv` | U.S. EIA | World crude-oil production |
| `IGREA_DallasFed_monthly.csv` | Federal Reserve Bank of Dallas | Global real economic activity |
| `CPIAUCSL_US_monthly.csv` | FRED (BLS) | US CPI, used to deflate the oil price |
| `EIA_US_imported_crude_refiner_acquisition_monthly.xls` | U.S. EIA | Refiner acquisition cost of imported crude |

The raw files were downloaded from the providers named above and remain subject to each provider's terms of use; please cite the original source when reusing them.

## Note on the standard errors

Steps 3–5 use one short function, `hac_vcov()` in `functions.R`. On the full sample it gives exactly the same result as the standard `sandwich` package:

- `NeweyWest()` for the country regressions;
- `vcovPL()`, the Driscoll–Kraay estimator, for the panel.

Steps 3 and 4 check this every time the code runs.

The code uses its own function for one reason: robustness sample B removes 2020Q1–2021Q4, and that period has to be treated as a gap in time. The package functions would treat 2019Q4 and 2022Q1 as neighbouring quarters.
