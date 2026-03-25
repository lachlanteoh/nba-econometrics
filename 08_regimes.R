# =============================================================================
# 08_regimes.R
# NBA Tanking & Revenue Analysis
# -----------------------------------------------------------------------------
# Three-regime analysis: Tank vs Mediocrity vs Contention
#
# Research question:
#   Would mediocre teams (7th-10th seed) be better off trading their best
#   players and deliberately tanking rather than staying stuck in the
#   "valley of mediocrity"?
#
# Three strategic regimes:
#   Tanking    — win% < 0.35, sustained 2+ seasons
#   Mediocre   — made playoffs as 7th-10th seed (season_rank 9-16)
#   Contending — top 6 seed (season_rank <= 8)
#
# Plots:
#   K1) Revenue trajectory — 5 seasons into each regime
#   K2) Franchise value growth — indexed to regime entry
#   K3) Attendance trajectory — indexed to regime entry
#   K4) NPV comparison — which regime wins financially?
#
# No rlang/slider dependency.
# =============================================================================

source("00_setup.R")

panel <- read_csv(file.path(OUTPUT_DIR, "nba_panel_clean.csv"),
                  show_col_types = FALSE)

# Recompute season_rank — not saved in clean CSV
panel <- panel %>%
  group_by(season) %>%
  mutate(season_rank = rank(-win_pct, ties.method = "min")) %>%
  ungroup()
NBA_RED   <- "#C8102E"
NBA_BLUE  <- "#1D428A"
NBA_GOLD  <- "#F7B731"
BG_COL    <- "#F4F1EB"
DISCOUNT  <- 0.08

REGIME_COLS <- c(
  "Tanking"    = NBA_RED,
  "Mediocre"   = NBA_GOLD,
  "Contending" = NBA_BLUE
)

theme_nba <- function() {
  theme_minimal(base_family = "sans") +
    theme(
      plot.background   = element_rect(fill = BG_COL, colour = NA),
      panel.background  = element_rect(fill = BG_COL, colour = NA),
      panel.grid.major  = element_line(colour = "#E0D9CC", linewidth = 0.4),
      panel.grid.minor  = element_blank(),
      plot.title        = element_text(face = "bold", size = 13, colour = "#0D1117"),
      plot.subtitle     = element_text(size = 10, colour = "#6B7280"),
      axis.text         = element_text(size = 9,  colour = "#6B7280"),
      axis.title        = element_text(size = 10, colour = "#0D1117"),
      legend.background = element_rect(fill = BG_COL, colour = NA),
      plot.caption      = element_text(size = 8, colour = "#9CA3AF", hjust = 0)
    )
}

save_plot <- function(plot, filename, w = 7, h = 5) {
  path <- file.path(OUTPUT_DIR, filename)
  ggsave(path, plot, width = w, height = h, dpi = 150, bg = BG_COL)
  message("Saved: ", path)
}

# =============================================================================
# 1. DEFINE REGIMES
# =============================================================================
# Each team-season gets a regime label.
# We then identify sustained spells (>= 2 consecutive seasons) to avoid
# classifying one-off good/bad years as strategic choices.

panel <- panel %>%
  arrange(team_name, season) %>%
  group_by(team_name) %>%
  mutate(
    regime_raw = case_when(
      tank == 1                             ~ "Tanking",
      season_rank >= 9 & season_rank <= 16  ~ "Mediocre",
      season_rank <= 8                      ~ "Contending",
      TRUE                                  ~ "Fringe"
    )
  ) %>%
  ungroup()

# Identify spell starts and event time within each spell
regime_spells <- panel %>%
  filter(regime_raw %in% c("Tanking", "Mediocre", "Contending")) %>%
  arrange(team_name, season) %>%
  group_by(team_name) %>%
  mutate(
    regime_change = regime_raw != lag(regime_raw, 1, default = ""),
    spell_id      = cumsum(regime_change),
    spell_start   = season[regime_change][
      match(spell_id, cumsum(regime_change)[regime_change])
    ]
  ) %>%
  ungroup() %>%
  mutate(spell_event_time = season - spell_start)

# Keep only spells of >= 2 seasons
long_spells <- regime_spells %>%
  group_by(team_name, spell_id) %>%
  filter(n() >= 2) %>%
  ungroup()

message("Regime spell summary:")
long_spells %>%
  group_by(regime_raw) %>%
  summarise(
    spells    = n_distinct(paste(team_name, spell_id)),
    team_seasons = n(),
    .groups = "drop"
  ) %>%
  print()

# =============================================================================
# PLOT K1: Revenue trajectory — 5 seasons into each regime
# =============================================================================

rev_traj <- long_spells %>%
  filter(!is.na(revenue_m), between(spell_event_time, 0, 5)) %>%
  group_by(regime = regime_raw, spell_event_time) %>%
  summarise(
    mean_rev = mean(revenue_m, na.rm = TRUE),
    se_rev   = sd(revenue_m,   na.rm = TRUE) / sqrt(n()),
    n        = n(),
    .groups  = "drop"
  )

p_k1 <- ggplot(rev_traj,
               aes(x = spell_event_time, y = mean_rev,
                   colour = regime, fill = regime)) +
  geom_ribbon(aes(ymin = mean_rev - 1.96 * se_rev,
                  ymax = mean_rev + 1.96 * se_rev),
              alpha = 0.12, colour = NA) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3) +
  scale_colour_manual(values = REGIME_COLS, name = NULL) +
  scale_fill_manual(values = REGIME_COLS,   name = NULL, guide = "none") +
  scale_x_continuous(breaks = 0:5) +
  scale_y_continuous(labels = scales::dollar_format(suffix = "M", scale = 1)) +
  labs(
    title    = "K1) Revenue trajectory — 5 seasons into each regime",
    subtitle = "t=0 = first season of sustained regime spell. Shading = \u00b11.96 SE.",
    x        = "Seasons into regime",
    y        = "Average revenue ($M)",
    caption  = "Only spells of \u22652 consecutive seasons. Shows whether mediocre teams earn more than tanking teams."
  ) +
  theme_nba() +
  theme(legend.position = "top")

save_plot(p_k1, "plot_k1_regime_revenue.png")

# =============================================================================
# PLOT K2: Franchise value growth — indexed to regime entry
# =============================================================================

val_traj <- long_spells %>%
  filter(!is.na(value_m), between(spell_event_time, 0, 5)) %>%
  group_by(regime = regime_raw, spell_event_time) %>%
  summarise(
    mean_val = mean(value_m, na.rm = TRUE),
    se_val   = sd(value_m,   na.rm = TRUE) / sqrt(n()),
    .groups  = "drop"
  ) %>%
  group_by(regime) %>%
  mutate(
    base      = mean_val[spell_event_time == 0],
    val_index = (mean_val / base) * 100,
    ci_low    = ((mean_val - 1.96 * se_val) / base) * 100,
    ci_high   = ((mean_val + 1.96 * se_val) / base) * 100
  ) %>%
  ungroup()

p_k2 <- ggplot(val_traj,
               aes(x = spell_event_time, y = val_index,
                   colour = regime, fill = regime)) +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              alpha = 0.12, colour = NA) +
  geom_hline(yintercept = 100, linetype = "dashed",
             colour = "#9CA3AF", linewidth = 0.5) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3) +
  scale_colour_manual(values = REGIME_COLS, name = NULL) +
  scale_fill_manual(values = REGIME_COLS,   name = NULL, guide = "none") +
  scale_x_continuous(breaks = 0:5) +
  labs(
    title    = "K2) Franchise value growth — indexed to regime entry",
    subtitle = "t=0 = 100. Steeper slope = more asset appreciation for owners.",
    x        = "Seasons into regime",
    y        = "Franchise value index",
    caption  = "Key question: does tanking generate more franchise value than mediocrity?"
  ) +
  theme_nba() +
  theme(legend.position = "top")

save_plot(p_k2, "plot_k2_regime_value.png")

# =============================================================================
# PLOT K3: Attendance trajectory — indexed to regime entry
# =============================================================================

att_traj <- long_spells %>%
  filter(!is.na(avg_attendance), bubble_season == 0,
         between(spell_event_time, 0, 5)) %>%
  group_by(regime = regime_raw, spell_event_time) %>%
  summarise(
    mean_att = mean(avg_attendance, na.rm = TRUE),
    se_att   = sd(avg_attendance,   na.rm = TRUE) / sqrt(n()),
    .groups  = "drop"
  ) %>%
  group_by(regime) %>%
  mutate(
    base      = mean_att[spell_event_time == 0],
    att_index = (mean_att / base) * 100,
    ci_low    = ((mean_att - 1.96 * se_att) / base) * 100,
    ci_high   = ((mean_att + 1.96 * se_att) / base) * 100
  ) %>%
  ungroup()

p_k3 <- ggplot(att_traj,
               aes(x = spell_event_time, y = att_index,
                   colour = regime, fill = regime)) +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              alpha = 0.12, colour = NA) +
  geom_hline(yintercept = 100, linetype = "dashed",
             colour = "#9CA3AF", linewidth = 0.5) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3) +
  scale_colour_manual(values = REGIME_COLS, name = NULL) +
  scale_fill_manual(values = REGIME_COLS,   name = NULL, guide = "none") +
  scale_x_continuous(breaks = 0:5) +
  labs(
    title    = "K3) Attendance trajectory — indexed to regime entry",
    subtitle = "Do mediocre teams bleed fans slower than tanking teams, or faster?",
    x        = "Seasons into regime",
    y        = "Attendance index",
    caption  = "If mediocre teams lose fans as fast as tankers, the revenue case for mediocrity collapses."
  ) +
  theme_nba() +
  theme(legend.position = "top")

save_plot(p_k3, "plot_k3_regime_attendance.png")

# =============================================================================
# PLOT K4: NPV comparison across regimes
# =============================================================================
# For each regime spell we compute:
#   PV of annual revenue vs league average (excess or deficit each season)
#   PV of franchise value change over the spell
#   NPV = sum of both
#
# This directly answers: "should a mediocre team tank instead?"

league_avg <- panel %>%
  filter(!is.na(revenue_m), !is.na(value_m)) %>%
  group_by(season) %>%
  summarise(
    league_avg_rev = mean(revenue_m, na.rm = TRUE),
    league_avg_val = mean(value_m,   na.rm = TRUE),
    .groups = "drop"
  )

npv_by_spell <- long_spells %>%
  filter(!is.na(revenue_m), !is.na(value_m),
         between(spell_event_time, 0, 4)) %>%
  left_join(league_avg, by = "season") %>%
  group_by(team_name, spell_id, regime = regime_raw) %>%
  summarise(
    rev_excess = list(revenue_m - league_avg_rev),
    val_start  = value_m[spell_event_time == 0],
    val_end    = value_m[spell_event_time == max(spell_event_time)],
    n_seasons  = n(),
    .groups    = "drop"
  ) %>%
  filter(n_seasons >= 3, !is.na(val_start), !is.na(val_end)) %>%
  rowwise() %>%
  mutate(
    pv_rev = sum(unlist(rev_excess) /
                   (1 + DISCOUNT)^seq(0, length(unlist(rev_excess)) - 1)),
    pv_val = (val_end - val_start) / (1 + DISCOUNT)^(n_seasons - 1),
    npv    = pv_rev + pv_val
  ) %>%
  ungroup()

npv_summary <- npv_by_spell %>%
  group_by(regime) %>%
  summarise(
    mean_npv   = mean(npv,   na.rm = TRUE),
    median_npv = median(npv, na.rm = TRUE),
    se_npv     = sd(npv,     na.rm = TRUE) / sqrt(n()),
    n          = n(),
    .groups    = "drop"
  ) %>%
  mutate(
    ci_low  = mean_npv - 1.96 * se_npv,
    ci_high = mean_npv + 1.96 * se_npv
  )

message("\nNPV by regime (mean $M):")
print(npv_summary %>% select(regime, mean_npv, median_npv, n))

p_k4 <- ggplot(npv_summary,
               aes(x = reorder(regime, mean_npv),
                   y = mean_npv, fill = regime)) +
  geom_col(width = 0.55, alpha = 0.9) +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high),
                width = 0.15, colour = "#0D1117", linewidth = 0.8) +
  geom_hline(yintercept = 0, colour = "#0D1117", linewidth = 0.5) +
  geom_text(
    aes(label = scales::dollar(mean_npv, suffix = "M", scale = 1, accuracy = 1),
        vjust = if_else(mean_npv >= 0, -0.6, 1.4)),
    size = 4.5, fontface = "bold", colour = "#0D1117"
  ) +
  geom_text(
    aes(label = paste0("n=", n), y = ci_low - 8),
    size = 3, colour = "#6B7280"
  ) +
  scale_fill_manual(values = REGIME_COLS, guide = "none") +
  scale_y_continuous(labels = scales::dollar_format(suffix = "M", scale = 1)) +
  labs(
    title    = "K4) NPV comparison — Tank vs Mediocrity vs Contention",
    subtitle = "NPV = PV(revenue vs league avg) + PV(franchise value change). Bars = 95% CI.",
    x        = NULL,
    y        = "Mean NPV ($M)",
    caption  = paste0(
      "Discount rate = 8%. Spells of \u22653 seasons only.\n",
      "If Tanking NPV > Mediocre NPV, mediocre teams should trade veterans and tank."
    )
  ) +
  theme_nba() +
  theme(axis.text.x = element_text(size = 13, face = "bold"))

save_plot(p_k4, "plot_k4_regime_npv.png", w = 7, h = 6)

# =============================================================================
# BONUS: Box plots — full NPV distribution per regime
# =============================================================================
# Shows not just the mean but the full spread — tanking is high variance

p_k4b <- ggplot(npv_by_spell, aes(x = reorder(regime, npv), y = npv, fill = regime)) +
  geom_hline(yintercept = 0, linetype = "dashed",
             colour = "#9CA3AF", linewidth = 0.6) +
  geom_boxplot(alpha = 0.7, outlier.colour = "#6B7280",
               outlier.size = 2, width = 0.5) +
  geom_jitter(width = 0.15, alpha = 0.5, size = 2,
              colour = "#0D1117") +
  scale_fill_manual(values = REGIME_COLS, guide = "none") +
  scale_y_continuous(labels = scales::dollar_format(suffix = "M", scale = 1)) +
  labs(
    title    = "K4b) NPV distribution — Tank vs Mediocrity vs Contention",
    subtitle = "Box = IQR. Points = individual regime spells. Shows tanking is high-variance.",
    x        = NULL,
    y        = "NPV ($M)",
    caption  = "Tanking has a long upper tail (OKC, Philadelphia) but also a long lower tail."
  ) +
  theme_nba()

save_plot(p_k4b, "plot_k4b_regime_npv_dist.png", w = 7, h = 6)

# =============================================================================
# COMBINED: All four K plots
# =============================================================================

combined_k <- (p_k1 | p_k2) / (p_k3 | p_k4) +
  plot_annotation(
    title    = "Tank vs Mediocrity vs Contention \u2014 Which Strategy Wins?",
    subtitle = paste0(
      "Should mediocre teams (7th\u201310th seed) trade veterans and tank instead?\n",
      "Comparing revenue, franchise value, attendance & NPV across three strategic regimes."
    ),
    theme = theme(
      plot.title      = element_text(face = "bold", size = 16, colour = "#0D1117"),
      plot.subtitle   = element_text(size = 11, colour = "#6B7280"),
      plot.background = element_rect(fill = BG_COL, colour = NA)
    )
  )

# =============================================================================
# HYPOTHESIS TESTS
# =============================================================================
# H1: NPV(tanking) = NPV(mediocre)       — is the mean NPV difference real?
# H2: NPV(contending) = NPV(mediocre)    — how much better is contending?
# H3: Revenue trajectories differ across regimes (TWFE with regime dummies)
# H4: Franchise value growth differs across regimes
# H5: Attendance erosion — mediocre vs tanking (are fan losses equivalent?)
# =============================================================================

message("\n", rep("=", 60), "\nHYPOTHESIS TESTS\n", rep("=", 60))

sink(file.path(OUTPUT_DIR, "hypothesis_tests_regimes.txt"))
cat("NBA Regime Analysis — Hypothesis Tests\n")
cat(rep("=", 60), "\n\n", sep = "")

# ── H1 & H2: t-tests on NPV across regimes ───────────────────────────────────
# Two-sample Welch t-test (does not assume equal variances — appropriate
# given tanking's known high variance relative to mediocrity)

cat("── H1: NPV(Tanking) vs NPV(Mediocre) ──\n")
cat("H0: mean NPV is equal across regimes\n")
cat("H1: tanking generates different NPV than mediocrity\n\n")

npv_tank <- npv_by_spell %>% filter(regime == "Tanking")    %>% pull(npv)
npv_med  <- npv_by_spell %>% filter(regime == "Mediocre")   %>% pull(npv)
npv_cont <- npv_by_spell %>% filter(regime == "Contending") %>% pull(npv)

t1 <- t.test(npv_tank, npv_med, var.equal = FALSE)
print(t1)
cat(sprintf(
  "\nConclusion: Mean NPV difference = $%.1fM (Tank - Mediocre)\n",
  mean(npv_tank, na.rm=TRUE) - mean(npv_med, na.rm=TRUE)
))
cat(if_else(t1$p.value < 0.05,
  "→ REJECT H0: Tanking and mediocrity have statistically different NPVs (p<0.05)\n",
  "→ FAIL TO REJECT H0: No statistically significant NPV difference (p>=0.05)\n"
))

cat("\n── H2: NPV(Contending) vs NPV(Mediocre) ──\n")
t2 <- t.test(npv_cont, npv_med, var.equal = FALSE)
print(t2)
cat(sprintf(
  "\nConclusion: Mean NPV difference = $%.1fM (Contending - Mediocre)\n",
  mean(npv_cont, na.rm=TRUE) - mean(npv_med, na.rm=TRUE)
))
cat(if_else(t2$p.value < 0.05,
  "→ REJECT H0: Contending and mediocrity have statistically different NPVs (p<0.05)\n",
  "→ FAIL TO REJECT H0: No statistically significant NPV difference (p>=0.05)\n"
))

cat("\n── H3: Pairwise NPV comparisons (all three regimes) ──\n")
t3 <- t.test(npv_tank, npv_cont, var.equal = FALSE)
cat(sprintf("Tank vs Contending: diff = $%.1fM, p = %.4f %s\n",
            mean(npv_tank,na.rm=TRUE)-mean(npv_cont,na.rm=TRUE),
            t3$p.value,
            if_else(t3$p.value<0.05,"*","ns")))
cat(sprintf("Tank vs Mediocre:   diff = $%.1fM, p = %.4f %s\n",
            mean(npv_tank,na.rm=TRUE)-mean(npv_med,na.rm=TRUE),
            t1$p.value,
            if_else(t1$p.value<0.05,"*","ns")))
cat(sprintf("Contend vs Mediocre:diff = $%.1fM, p = %.4f %s\n",
            mean(npv_cont,na.rm=TRUE)-mean(npv_med,na.rm=TRUE),
            t2$p.value,
            if_else(t2$p.value<0.05,"*","ns")))

# ── H4: ANOVA — does regime explain NPV variation? ───────────────────────────
cat("\n── H4: One-way ANOVA — does regime explain NPV? ──\n")
cat("H0: mean NPV is equal across all three regimes\n\n")

anova_data <- npv_by_spell %>%
  filter(regime %in% c("Tanking","Mediocre","Contending"))

aov_fit <- aov(npv ~ regime, data = anova_data)
print(summary(aov_fit))

# Tukey HSD post-hoc if ANOVA significant
if (summary(aov_fit)[[1]]$`Pr(>F)`[1] < 0.05) {
  cat("\nTukey HSD post-hoc test:\n")
  print(TukeyHSD(aov_fit))
}

# ── H5: TWFE — revenue trajectories differ across regimes ────────────────────
cat("\n── H5: TWFE — revenue differences across regimes ──\n")
cat("Model: log(revenue) ~ Mediocre + Contending + controls | team + season\n")
cat("Base category: Tanking\n\n")

# Regression sample: use long_spells with regime dummies
# Base = Tanking, so coefficients on Mediocre and Contending show
# revenue premium/penalty relative to tanking
reg_regime <- long_spells %>%
  filter(!is.na(log_revenue), bubble_season == 0) %>%
  mutate(
    regime_mediocre   = as.integer(regime_raw == "Mediocre"),
    regime_contending = as.integer(regime_raw == "Contending")
  )

twfe_regime <- feols(
  log_revenue ~ regime_mediocre + regime_contending +
    playoff + pt_diff | team_name + season,
  data    = reg_regime,
  cluster = ~team_name
)

print(summary(twfe_regime))

# Interpret coefficients
coefs <- coef(twfe_regime)
tidy_r <- broom::tidy(twfe_regime)

med_beta  <- coefs["regime_mediocre"]
cont_beta <- coefs["regime_contending"]

cat(sprintf(
  "\nMediacre vs Tanking:    β = %+.4f → approx %+.1f%% revenue difference\n",
  med_beta, (exp(med_beta)-1)*100
))
cat(sprintf(
  "Contending vs Tanking:  β = %+.4f → approx %+.1f%% revenue difference\n",
  cont_beta, (exp(cont_beta)-1)*100
))

p_med  <- tidy_r$p.value[tidy_r$term == "regime_mediocre"]
p_cont <- tidy_r$p.value[tidy_r$term == "regime_contending"]

cat(sprintf("Mediocre p-value:   %.4f %s\n", p_med,
            if_else(p_med<0.01,"***",if_else(p_med<0.05,"**",
            if_else(p_med<0.10,"*","ns")))))
cat(sprintf("Contending p-value: %.4f %s\n", p_cont,
            if_else(p_cont<0.01,"***",if_else(p_cont<0.05,"**",
            if_else(p_cont<0.10,"*","ns")))))

# ── H6: TWFE — franchise value differences across regimes ────────────────────
cat("\n── H6: TWFE — franchise value differences across regimes ──\n")

twfe_val <- feols(
  log_value ~ regime_mediocre + regime_contending +
    playoff + pt_diff | team_name + season,
  data    = reg_regime %>% filter(!is.na(log_value)),
  cluster = ~team_name
)

print(summary(twfe_val))

tidy_v    <- broom::tidy(twfe_val)
med_v     <- coef(twfe_val)["regime_mediocre"]
cont_v    <- coef(twfe_val)["regime_contending"]
p_med_v   <- tidy_v$p.value[tidy_v$term == "regime_mediocre"]
p_cont_v  <- tidy_v$p.value[tidy_v$term == "regime_contending"]

cat(sprintf(
  "\nMediacre vs Tanking:    β = %+.4f → approx %+.1f%% value difference %s\n",
  med_v, (exp(med_v)-1)*100,
  if_else(p_med_v<0.05,"*","ns")
))
cat(sprintf(
  "Contending vs Tanking:  β = %+.4f → approx %+.1f%% value difference %s\n",
  cont_v, (exp(cont_v)-1)*100,
  if_else(p_cont_v<0.05,"*","ns")
))

# ── H7: Attendance erosion — mediocre vs tanking ─────────────────────────────
cat("\n── H7: TWFE — attendance differences across regimes ──\n")

twfe_att <- feols(
  log_attendance ~ regime_mediocre + regime_contending +
    pt_diff | team_name + season,
  data    = reg_regime %>% filter(!is.na(log_attendance), bubble_season == 0),
  cluster = ~team_name
)

print(summary(twfe_att))

tidy_a   <- broom::tidy(twfe_att)
med_a    <- coef(twfe_att)["regime_mediocre"]
p_med_a  <- tidy_a$p.value[tidy_a$term == "regime_mediocre"]

cat(sprintf(
  "\nAttendance: Mediocre vs Tanking: β = %+.4f (%+.1f%%) %s\n",
  med_a, (exp(med_a)-1)*100,
  if_else(p_med_a<0.05,"*","ns")
))
cat(if_else(
  med_a > 0,
  "→ Mediocre teams draw MORE fans than tanking teams.\n",
  "→ Mediocre teams draw FEWER fans than tanking teams.\n"
))

# ── Summary verdict ───────────────────────────────────────────────────────────
cat("\n", rep("=", 60), "\n", sep = "")
cat("OVERALL VERDICT\n")
cat(rep("=", 60), "\n\n", sep = "")

cat(sprintf("NPV: Tanking = $%.0fM | Mediocre = $%.0fM | Contending = $%.0fM\n",
            mean(npv_tank,na.rm=TRUE),
            mean(npv_med,na.rm=TRUE),
            mean(npv_cont,na.rm=TRUE)))

cat("\nShould mediocre teams tank?\n")
if (mean(npv_tank,na.rm=TRUE) > mean(npv_med,na.rm=TRUE)) {
  cat("→ YES — tanking generates higher average NPV than mediocrity.\n")
  if (t1$p.value < 0.05) {
    cat("   This difference is STATISTICALLY SIGNIFICANT (p<0.05).\n")
  } else {
    cat("   However, this difference is NOT statistically significant (p>=0.05).\n")
    cat("   Likely due to high variance in tanking outcomes (small n).\n")
  }
} else {
  cat("→ NO — mediocrity generates higher average NPV than tanking.\n")
  if (t1$p.value < 0.05) {
    cat("   This difference is STATISTICALLY SIGNIFICANT (p<0.05).\n")
  } else {
    cat("   However, this difference is NOT statistically significant.\n")
  }
}

sink()
message("Saved: outputs/hypothesis_tests_regimes.txt")

# =============================================================================
# PLOT K5: Hypothesis test summary — coefficient plot
# =============================================================================
# Visualises the TWFE regression results across all three outcomes.
# Base category = Tanking. Positive = that regime does better than tanking.

hyp_data <- bind_rows(
  broom::tidy(twfe_regime) %>%
    filter(str_detect(term, "regime")) %>%
    mutate(outcome = "Revenue",
           regime  = if_else(str_detect(term,"mediocre"),
                             "Mediocre","Contending")),
  broom::tidy(twfe_val) %>%
    filter(str_detect(term, "regime")) %>%
    mutate(outcome = "Franchise value",
           regime  = if_else(str_detect(term,"mediocre"),
                             "Mediocre","Contending")),
  broom::tidy(twfe_att) %>%
    filter(str_detect(term, "regime")) %>%
    mutate(outcome = "Attendance",
           regime  = if_else(str_detect(term,"mediocre"),
                             "Mediocre","Contending"))
) %>%
  mutate(
    ci_low   = estimate - 1.96 * std.error,
    ci_high  = estimate + 1.96 * std.error,
    pct      = (exp(estimate) - 1) * 100,
    sig      = case_when(
      p.value < 0.01 ~ "p < 0.01",
      p.value < 0.05 ~ "p < 0.05",
      p.value < 0.10 ~ "p < 0.10",
      TRUE           ~ "Not significant"
    ),
    outcome  = factor(outcome, levels = c("Revenue","Franchise value","Attendance"))
  )

p_k5 <- ggplot(hyp_data,
               aes(x = outcome, y = estimate,
                   colour = regime, shape = sig)) +
  geom_hline(yintercept = 0, linetype = "dashed",
             colour = "#9CA3AF", linewidth = 0.6) +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high),
                position = position_dodge(width = 0.5),
                width = 0.2, linewidth = 0.9) +
  geom_point(position = position_dodge(width = 0.5), size = 4) +
  geom_text(aes(label = sprintf("%+.1f%%", pct),
                y     = ci_high + 0.01),
            position = position_dodge(width = 0.5),
            size = 3.2, colour = "#0D1117", vjust = 0) +
  scale_colour_manual(
    values = c("Mediocre" = NBA_GOLD, "Contending" = NBA_BLUE),
    name   = "Regime vs Tanking (base)"
  ) +
  scale_shape_manual(
    values = c("p < 0.01" = 8, "p < 0.05" = 17,
               "p < 0.10" = 15, "Not significant" = 16),
    name   = "Significance"
  ) +
  labs(
    title    = "K5) TWFE regime coefficients — vs Tanking as base",
    subtitle = "Positive = that regime outperforms tanking. % = approximate effect size.",
    x        = NULL,
    y        = "Log-point coefficient",
    caption  = "Team + year FE. SEs clustered by team. *** p<0.01, ** p<0.05, * p<0.10."
  ) +
  theme_nba() +
  theme(legend.position = "bottom")

save_plot(p_k5, "plot_k5_hypothesis_summary.png", w = 8, h = 6)

# Update combined K panel to include K5
combined_k_full <- (p_k1 | p_k2) / (p_k3 | p_k4) / (p_k5 | p_k4b) +
  plot_annotation(
    title    = "Tank vs Mediocrity vs Contention \u2014 Full Analysis",
    subtitle = "Revenue, franchise value, attendance trajectories + NPV + hypothesis tests",
    theme    = theme(
      plot.title      = element_text(face="bold", size=16, colour="#0D1117"),
      plot.subtitle   = element_text(size=11, colour="#6B7280"),
      plot.background = element_rect(fill=BG_COL, colour=NA)
    )
  )

save_plot(combined_k_full, "nba_regime_comparison_full.png", w = 13, h = 16)

message("\n\u2713 Hypothesis tests complete.")
message("  Text results: outputs/hypothesis_tests_regimes.txt")
message("  Visual summary: outputs/plot_k5_hypothesis_summary.png")
message("  Full combined: outputs/nba_regime_comparison_full.png")
