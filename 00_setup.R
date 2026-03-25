# =============================================================================
# 00_setup.R
# NBA Tanking & Attendance Analysis
# -----------------------------------------------------------------------------
# Run this script once before anything else.
# Installs all required packages and sets global project options.
# =============================================================================

# ── Required packages ─────────────────────────────────────────────────────────
packages <- c(
  "DBI",        # database interface
  "RSQLite",    # SQLite driver
  "tidyverse",  # data wrangling + ggplot2
  "fixest",     # two-way fixed effects (TWFE)
  "did",        # Callaway-Sant'Anna DiD estimator
  "broom",      # tidy model output
  "patchwork",  # combine ggplot2 panels
  "scales",     # axis formatting helpers
  "shiny",      # fan elasticity interactive app (05_fan_elasticity.R)
  "plotly",     # interactive scatter plot
  "DT"          # interactive results table
)

installed <- rownames(installed.packages())
to_install <- packages[!packages %in% installed]

if (length(to_install) > 0) {
  message("Installing: ", paste(to_install, collapse = ", "))
  install.packages(to_install)
} else {
  message("All packages already installed.")
}

lapply(packages, library, character.only = TRUE)

# ── Global project paths ──────────────────────────────────────────────────────
# Update DB_PATH to wherever your nba.sqlite file lives
DB_PATH    <- "C:/Users/nomin/Downloads/nba.sqlite/nba.sqlite"
OUTPUT_DIR <- "outputs"

if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR)

message("Setup complete. Working directory: ", getwd())
