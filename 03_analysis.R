# =============================================================================
# 03_analysis.R
# NBA Tanking & Revenue Analysis
# -----------------------------------------------------------------------------
# Runs the full econometric pipeline across five outcome variables:
#   1. log(attendance)      — fan engagement
#   2. log(revenue)         — annual cash flow
#   3. log(franchise value) — asset appreciation
#   4. log(ticket price)    — fan willingness to pay
#   5. log(fan cost index)  — total cost per fan visit
#
# Models:
#   A. TWFE — main specification for each outcome
#   B. Event study — dynamic effects around tank onset
#   C. Callaway-Sant'Anna — robust to heterogeneous timing
#   D. Heterogeneity — top-5 pick split
#   E. NPV calculation — is tanking worth it?
#
# Outputs: outputs/twfe_results.txt, event_study_coefs.csv,
#          cs_att_*.csv, npv_summary.csv
# =============================================================================

source("00_setup.R")

panel <- read_csv(file.path(OUTPUT_DIR, "nba_panel_clean.csv"), show_col_types = FALSE)

# Outcomes and their display labels
OUTCOMES <- list(
  log_attendance = "log(Attendance)",
  log_revenue    = "log(Revenue $M)",
  log_value      = "log(Franchise value $M)",
  log_ticket     = "log(Avg ticket price)",
  log_fci        = "log(Fan cost index)"
)

# ── Regression sample ─────────────────────────────────────────────────────────
# Exclude bubble season (no fans) and lockout season (shortened games)
reg_data <- panel %>%
  filter(bubble_season == 0, lockout_season == 0)

message("Regression sample: ", nrow(reg_data), " team-seasons")

# =============================================================================
# A. TWO-WAY FIXED EFFECTS — all five outcomes
# =============================================================================

message("\n── A. TWFE ──")

twfe_results <- list()
sink(file.path(OUTPUT_DIR, "twfe_results.txt"))
cat("NBA Tanking Analysis — TWFE Results\n")
cat("Team FE + Year FE | SEs clustered by team\n")
cat(rep("=", 70), "\n\n", sep = "")

for (outcome in names(OUTCOMES)) {
  label <- OUTCOMES[[outcome]]
  data_sub <- reg_data %>% filter(!is.na(.data[[outcome]]))

  mod <- feols(
    as.formula(paste(outcome, "~ tank + playoff + top5_picks + pt_diff |
                     team_name + season")),
    data    = data_sub,
    cluster = ~team_name
  )

  twfe_results[[outcome]] <- mod

  cat(sprintf("\nOutcome: %s  (N = %d)\n", label, nobs(mod)))
  cat(rep("-", 50), "\n", sep = "")
  print(coeftable(mod))

  beta <- coef(mod)["tank"]
  pct  <- (exp(beta) - 1) * 100
  cat(sprintf(
    "\nTank effect: β = %.4f → approx. %+.1f%% change in %s\n",
    beta, pct, label
  ))
  cat(rep("=", 70), "\n", sep = "")
}
sink()
message("Saved: outputs/twfe_results.txt")

# Quick console summary
cat("\n── TWFE Tank Coefficients Summary ──\n")
for (outcome in names(OUTCOMES)) {
  tidy_mod <- broom::tidy(twfe_results[[outcome]])
  row      <- tidy_mod[tidy_mod$term == "tank", ]
  beta     <- row$estimate
  pct      <- (exp(beta) - 1) * 100
  p        <- row$p.value
  sig      <- if_else(p < 0.01, "***", if_else(p < 0.05, "**", if_else(p < 0.10, "*", "")))
  cat(sprintf("  %-30s β=%+.4f (%+.1f%%) %s\n",
              OUTCOMES[[outcome]], beta, pct, sig))
}

# =============================================================================
# B. EVENT STUDY — log_attendance + log_revenue (main outcomes)
# =============================================================================

message("\n── B. Event Study ──")

event_data <- panel %>%
  filter(
    ever_tanked == 1,
    bubble_season == 0, lockout_season == 0,
    !is.na(event_time),
    between(event_time, -4, 6)
  ) %>%
  mutate(event_time = as.integer(event_time))

es_all <- list()
for (outcome in c("log_attendance", "log_revenue", "log_value")) {
  data_sub <- event_data %>% filter(!is.na(.data[[outcome]]))

  mod <- feols(
    as.formula(paste(outcome,
                     "~ i(event_time, ref = -1) + playoff + pt_diff |
                     team_name + season")),
    data    = data_sub,
    cluster = ~team_name
  )

  es_coefs <- broom::tidy(mod) %>%
    filter(str_detect(term, "event_time")) %>%
    mutate(
      event_time = as.integer(str_extract(term, "-?[0-9]+")),
      ci_low     = estimate - 1.96 * std.error,
      ci_high    = estimate + 1.96 * std.error,
      outcome    = outcome
    ) %>%
    bind_rows(tibble(
      term = "baseline", event_time = -1L, estimate = 0,
      std.error = 0, statistic = NA, p.value = NA,
      ci_low = 0, ci_high = 0, outcome = outcome
    )) %>%
    arrange(event_time)

  es_all[[outcome]] <- es_coefs
  message("  Event study: ", outcome, " — ", nobs(mod), " obs")
}

es_combined <- bind_rows(es_all)
write_csv(es_combined, file.path(OUTPUT_DIR, "event_study_coefs.csv"))
message("Saved: outputs/event_study_coefs.csv")

# =============================================================================
# C. CALLAWAY-SANT'ANNA — log_attendance + log_revenue + log_value
# =============================================================================

message("\n── C. Callaway-Sant'Anna DiD ──")

cs_data_base <- panel %>%
  filter(bubble_season == 0, lockout_season == 0) %>%
  mutate(
    team_num    = as.integer(factor(team_name)),
    first_treat = if_else(ever_tanked == 1L, first_tank, 0L)
  )

cs_results <- list()
for (outcome in c("log_attendance", "log_revenue", "log_value")) {
  cs_data <- cs_data_base %>% filter(!is.na(.data[[outcome]]))

  cs_out <- att_gt(
    yname         = outcome,
    tname         = "season",
    idname        = "team_num",
    gname         = "first_treat",
    data          = cs_data,
    control_group = "nevertreated",
    bstrap        = TRUE,
    biters        = 500,
    print_details = FALSE
  )

  cs_agg <- aggte(cs_out, type = "dynamic")

  cs_df <- tibble(
    event_time = cs_agg$egt,
    att        = cs_agg$att.egt,
    se         = cs_agg$se.egt,
    ci_low     = cs_agg$att.egt - 1.96 * cs_agg$se.egt,
    ci_high    = cs_agg$att.egt + 1.96 * cs_agg$se.egt,
    outcome    = outcome
  )

  cs_results[[outcome]] <- cs_df
  message("  CS-DiD: ", outcome, " complete")
}

cs_combined <- bind_rows(cs_results)
write_csv(cs_combined, file.path(OUTPUT_DIR, "cs_att.csv"))
message("Saved: outputs/cs_att.csv")

# =============================================================================
# D. HETEROGENEITY — top-5 pick split across all outcomes
# =============================================================================

message("\n── D. Heterogeneity (top-5 pick) ──")

het_rows <- list()
for (outcome in names(OUTCOMES)) {
  for (group_val in c(1, 0)) {
    data_sub <- reg_data %>%
      filter(!is.na(.data[[outcome]]),
             !is.na(got_top5),
             got_top5 == group_val)

    if (nrow(data_sub) < 30) next

    mod <- feols(
      as.formula(paste(outcome,
                       "~ tank + playoff + pt_diff | team_name + season")),
      data    = data_sub,
      cluster = ~team_name
    )

    beta <- coef(mod)["tank"]
    het_tidy <- broom::tidy(mod)
    het_row  <- het_tidy[het_tidy$term == "tank", ]
    
    het_rows[[length(het_rows) + 1]] <- tibble(
      outcome    = outcome,
      label      = OUTCOMES[[outcome]],
      group      = if_else(group_val == 1, "Got top-5 pick", "No top-5 pick"),
      beta       = het_row$estimate,
      pct_change = (exp(het_row$estimate) - 1) * 100,
      se         = het_row$std.error,
      p_value    = het_row$p.value
    )
    
  }
}

het_df <- bind_rows(het_rows)
write_csv(het_df, file.path(OUTPUT_DIR, "heterogeneity.csv"))
message("Saved: outputs/heterogeneity.csv")
print(het_df %>% select(label, group, beta, pct_change, p_value))

# =============================================================================
# E. NPV CALCULATION — is tanking worth it?
# =============================================================================
# Logic:
#   Revenue loss during tank years (t=0 to t+1) = annual cost
#   Franchise value gain by t+5 = capital gain
#   Discount rate = 8% (typical sports franchise hurdle rate)
#
# We use the CS-DiD ATT estimates for the NPV calculation since they are
# more robust to heterogeneous treatment timing than TWFE.

message("\n── E. NPV of Tanking ──")

cs_rev <- cs_results[["log_revenue"]]
cs_val <- cs_results[["log_value"]]

# Average baseline revenue and value (pre-tank, t=-1)
baseline_rev <- panel %>%
  filter(ever_tanked == 1, event_time == -1) %>%
  pull(revenue_m) %>% mean(na.rm = TRUE)

baseline_val <- panel %>%
  filter(ever_tanked == 1, event_time == -1) %>%
  pull(value_m) %>% mean(na.rm = TRUE)

DISCOUNT_RATE <- 0.08

# Revenue loss in tank years (t=0, t=1): ATT × baseline revenue
rev_att <- cs_rev %>% filter(between(event_time, 0, 1)) %>% pull(att)
annual_rev_loss <- mean(rev_att) * baseline_rev  # log-point × baseline ≈ $ change
pv_rev_loss <- sum(annual_rev_loss / (1 + DISCOUNT_RATE)^(0:1))

# Franchise value gain at t=5
val_att_t5 <- cs_val %>% filter(event_time == 5) %>% pull(att)
val_gain   <- val_att_t5 * baseline_val
pv_val_gain <- val_gain / (1 + DISCOUNT_RATE)^5

npv <- pv_val_gain - abs(pv_rev_loss)

npv_summary <- tibble(
  metric               = c("Baseline revenue ($M)",
                            "Baseline franchise value ($M)",
                            "Avg revenue loss during tank ($M/yr)",
                            "PV of 2-year revenue loss ($M)",
                            "Franchise value gain by t+5 (%)",
                            "PV of franchise value gain ($M)",
                            "Net NPV of tanking ($M)"),
  value = c(
    round(baseline_rev, 1),
    round(baseline_val, 1),
    round(annual_rev_loss, 1),
    round(pv_rev_loss, 1),
    round(val_att_t5 * 100, 1),
    round(pv_val_gain, 1),
    round(npv, 1)
  )
)

cat("\n── NPV Summary ──\n")
print(npv_summary, n = Inf)
cat(sprintf(
  "\nVerdict: Tanking has an estimated NPV of $%.0fM\n",
  npv
))
cat(if_else(npv > 0,
  "→ Positive NPV: tanking is economically viable on average.\n",
  "→ Negative NPV: tanking destroys franchise value on average.\n"
))

write_csv(npv_summary, file.path(OUTPUT_DIR, "npv_summary.csv"))
message("Saved: outputs/npv_summary.csv")

message("\n✓ Analysis complete. Run 04_plots.R to generate figures.")
