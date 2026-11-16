# =============================================================================
# The Effects of Oil Price Changes: An International Perspective
# M.Sc. thesis, M. Zedan Aydemir, University of Würzburg
#
# This file runs the whole analysis and rebuilds every table and figure of
# Chapters 5 and 6. Open thesis_code.Rproj in RStudio, open this file, click "Source".
# Run time: about 3-5 minutes (most of it is the bootstrap in Step 2).
# =============================================================================

packages <- c("readxl", "vars", "sandwich", "ggplot2")
missing_packages <- setdiff(packages, rownames(installed.packages()))
if (length(missing_packages) > 0) install.packages(missing_packages)

library(readxl)     # read Excel files
library(vars)       # VAR model
library(sandwich)   # standard Newey-West / Driscoll-Kraay (used to check our own function)
library(ggplot2)    # figures

dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

source("functions.R")               # settings, the two regression equations, small helpers

source("1_data.R")                  # Section 4.1  data
source("2_oil_shocks.R")            # Section 4.2  oil-market shocks and model checks
source("3_country_gdp.R")           # Section 5.2  each country               -> Tables 5-7
source("4_exporters_importers.R")   # Section 5.3  exporters vs importers
source("5_robustness_covid.R")      # Section 5.4  without COVID-19           -> Table 8
source("6_crisis_episodes.R")       # Section 6.2  four crisis episodes       -> Box 1
source("7_figures.R")               # all figures                             -> Figures 5-11

writeLines(capture.output(sessionInfo()), "results/sessionInfo.txt")
cat("\nDone. Tables are in results/, figures are in figures/.\n")
