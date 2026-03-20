# =============================================================================
# 03_analysis.R
# NBA Tanking & Attendance Analysis
# -----------------------------------------------------------------------------
# Runs four econometric models:
#   1. Two-Way Fixed Effects (TWFE) — main specification
#   2. Event study — dynamic attendance effects around tank onset
#   3. Callaway-Sant'Anna DiD — robust to staggered treatment timing
#   4. Heterogeneity — split by whether team received a top-5 draft pick
#
# Outputs:
#   outputs/twfe_results.txt
#   outputs/event_study_coefs.csv
#   outputs/cs_att.csv
# =============================================================================

source("00_setup.R")

panel <- read_csv(file.path(OUTPUT_DIR, "nba_panel_clean.csv"), show_col_types = FALSE)

# Regression sample: exclude bubble season (no attendance) and any missing
# log_attendance rows (e.g. teams with all-zero reported attendance).
reg_data <- panel %>%
  filter(bubble_season == 0, !is.na(log_attendance))

message("Regression sample: ", nrow(reg_data), " team-seasons")

# =============================================================================
# MODEL 1: TWO-WAY FIXED EFFECTS (TWFE)
# -----------------------------------------------------------------------------
# log(attendance_it) = β·tank_it + γ·controls_it + α_i + δ_t + ε_it
#
# α_i = team fixed effect  → absorbs all time-invariant franchise traits
#        (market size, arena capacity, historical brand prestige)
# δ_t = year fixed effect  → absorbs leaguewide shocks
#        (2016 TV rights boom, COVID, CBA changes)
#
# Standard errors clustered at the team level to account for serial
# correlation within franchises across seasons.
# =============================================================================

message("\n── Model 1: TWFE ──")

twfe <- feols(
  log_attendance ~ tank + playoff + top5_picks + pt_diff |
    team_name + season,
  data    = reg_data,
  cluster = ~team_name
)

print(summary(twfe))

# Save regression output to text file
sink(file.path(OUTPUT_DIR, "twfe_results.txt"))
cat("NBA Tanking Analysis — TWFE Results\n")
cat("Dependent variable: log(avg_attendance)\n")
cat("Team FE + Year FE | SEs clustered by team\n")
cat(rep("=", 60), "\n", sep = "")
print(summary(twfe))
cat("\nInterpretation:\n")
cat(sprintf(
  "Tank coefficient: %.4f → approx. %.1f%% change in attendance\n",
  coef(twfe)["tank"],
  (exp(coef(twfe)["tank"]) - 1) * 100
))
sink()

message("Saved: outputs/twfe_results.txt")

# =============================================================================
# MODEL 2: EVENT STUDY
# -----------------------------------------------------------------------------
# Estimates a separate coefficient for each year relative to tank onset
# (event_time = -4 to +5), omitting t = -1 as the baseline.
#
# The pre-period coefficients (t = -4, -3, -2) should be statistically
# indistinct from zero — this is the parallel trends test. If pre-period
# estimates are large and significant, tanking teams were already on a
# diverging trend before they tanked, which would invalidate the DiD design.
# =============================================================================

message("\n── Model 2: Event Study ──")

event_data <- panel %>%
  filter(
    ever_tanked == 1,
    bubble_season == 0,
    !is.na(log_attendance),
    !is.na(event_time),
    between(event_time, -4, 6)
  ) %>%
  mutate(event_time = as.integer(event_time))

event_study <- feols(
  log_attendance ~ i(event_time, ref = -1) + playoff + pt_diff |
    team_name + season,
  data    = event_data,
  cluster = ~team_name
)

print(summary(event_study))

# Extract tidy coefficients + 95% confidence intervals
es_coefs <- broom::tidy(event_study) %>%
  filter(str_detect(term, "event_time")) %>%
  mutate(
    event_time = as.integer(str_extract(term, "-?[0-9]+")),
    ci_low     = estimate - 1.96 * std.error,
    ci_high    = estimate + 1.96 * std.error
  ) %>%
  # Add the omitted baseline at t = -1 (coefficient = 0 by construction)
  bind_rows(
    tibble(term = "baseline", event_time = -1L,
           estimate = 0, std.error = 0,
           statistic = NA, p.value = NA,
           ci_low = 0, ci_high = 0)
  ) %>%
  arrange(event_time)

write_csv(es_coefs, file.path(OUTPUT_DIR, "event_study_coefs.csv"))
message("Saved: outputs/event_study_coefs.csv")

# =============================================================================
# MODEL 3: CALLAWAY-SANT'ANNA STAGGERED DiD
# -----------------------------------------------------------------------------
# Standard TWFE can be biased when treatment effects vary across cohorts
# (i.e. the attendance recovery differs between teams that started tanking
# in 2004 vs 2014). Callaway-Sant'Anna estimates cohort-specific ATT(g,t)
# then aggregates to a single dynamic ATT curve — more robust than TWFE.
#
# Control group: never-treated teams (those that never met the tank threshold).
# =============================================================================

message("\n── Model 3: Callaway-Sant'Anna DiD ──")

cs_data <- panel %>%
  filter(bubble_season == 0, !is.na(log_attendance)) %>%
  mutate(
    team_num    = as.integer(factor(team_name)),
    # did package convention: first_treat = 0 for never-treated units
    first_treat = if_else(ever_tanked == 1L, first_tank, 0L)
  )

cs_out <- att_gt(
  yname         = "log_attendance",
  tname         = "season",
  idname        = "team_num",
  gname         = "first_treat",
  data          = cs_data,
  control_group = "nevertreated",
  bstrap        = TRUE,
  biters        = 500,
  print_details = FALSE
)

# Aggregate cohort-time ATTs to a single event-time (dynamic) average
cs_agg <- aggte(cs_out, type = "dynamic")
print(summary(cs_agg))

cs_df <- tibble(
  event_time = cs_agg$egt,
  att        = cs_agg$att.egt,
  se         = cs_agg$se.egt,
  ci_low     = cs_agg$att.egt - 1.96 * cs_agg$se.egt,
  ci_high    = cs_agg$att.egt + 1.96 * cs_agg$se.egt
)

write_csv(cs_df, file.path(OUTPUT_DIR, "cs_att.csv"))
message("Saved: outputs/cs_att.csv")

# =============================================================================
# MODEL 4: HETEROGENEITY — top-5 draft pick
# -----------------------------------------------------------------------------
# Does the attendance recovery differ between teams that landed a top-5 pick
# during the tank vs those that didn't? We split the sample and re-run TWFE.
# =============================================================================

message("\n── Model 4: Heterogeneity ──")

twfe_top5 <- feols(
  log_attendance ~ tank + playoff + pt_diff |
    team_name + season,
  data    = filter(reg_data, got_top5 == 1),
  cluster = ~team_name
)

twfe_notop5 <- feols(
  log_attendance ~ tank + playoff + pt_diff |
    team_name + season,
  data    = filter(reg_data, got_top5 == 0 | is.na(got_top5)),
  cluster = ~team_name
)

cat("\nGot top-5 pick:\n");    print(summary(twfe_top5))
cat("\nNo top-5 pick:\n");     print(summary(twfe_notop5))

message("\n✓ Analysis complete. Run 04_plots.R to generate figures.")
