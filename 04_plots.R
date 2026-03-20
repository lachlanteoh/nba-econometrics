# =============================================================================
# 04_plots.R
# NBA Tanking & Attendance Analysis
# -----------------------------------------------------------------------------
# Produces four publication-quality ggplot2 figures:
#   A) Raw attendance index around tank onset
#   B) Event study TWFE coefficients with 95% CI
#   C) Callaway-Sant'Anna aggregated ATT
#   D) Win % trajectories for all tanking franchises
#
# Figures are saved individually and as a combined 2×2 panel.
# Outputs: outputs/plot_*.png, outputs/nba_tanking_results.png
# =============================================================================

source("00_setup.R")

panel   <- read_csv(file.path(OUTPUT_DIR, "nba_panel_clean.csv"), show_col_types = FALSE)
es      <- read_csv(file.path(OUTPUT_DIR, "event_study_coefs.csv"), show_col_types = FALSE)
cs      <- read_csv(file.path(OUTPUT_DIR, "cs_att.csv"), show_col_types = FALSE)

# ── Shared theme and palette ──────────────────────────────────────────────────

NBA_RED  <- "#C8102E"
NBA_BLUE <- "#1D428A"
NBA_GOLD <- "#F7B731"
BG_COL   <- "#F4F1EB"

theme_nba <- function() {
  theme_minimal(base_family = "sans") +
  theme(
    plot.background  = element_rect(fill = BG_COL, colour = NA),
    panel.background = element_rect(fill = BG_COL, colour = NA),
    panel.grid.major = element_line(colour = "#E0D9CC", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    plot.title       = element_text(face = "bold", size = 13, colour = "#0D1117"),
    plot.subtitle    = element_text(size = 10, colour = "#6B7280"),
    axis.text        = element_text(size = 9,  colour = "#6B7280"),
    axis.title       = element_text(size = 10, colour = "#0D1117"),
    legend.background = element_rect(fill = BG_COL, colour = NA),
    plot.caption     = element_text(size = 8, colour = "#9CA3AF", hjust = 0)
  )
}

save_plot <- function(plot, filename, w = 7, h = 5) {
  path <- file.path(OUTPUT_DIR, filename)
  ggsave(path, plot, width = w, height = h, dpi = 150, bg = BG_COL)
  message("Saved: ", path)
}

# =============================================================================
# PLOT A: Raw attendance index around tank onset
# -----------------------------------------------------------------------------
# Simple average of log(attendance) across all tanking teams, indexed to
# t = -1 = 100. Shows the raw V-shape pattern before any regression controls.
# =============================================================================

rev_index <- panel %>%
  filter(ever_tanked == 1, !is.na(log_attendance), between(event_time, -4, 8)) %>%
  group_by(event_time) %>%
  summarise(mean_log_att = mean(log_attendance, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    baseline  = mean_log_att[event_time == -1],
    att_index = (exp(mean_log_att) / exp(baseline)) * 100
  )

p_a <- ggplot(rev_index, aes(x = event_time, y = att_index)) +
  geom_ribbon(
    aes(ymin = pmin(att_index, 100), ymax = 100),
    fill = NBA_RED, alpha = 0.15
  ) +
  geom_ribbon(
    aes(ymin = 100, ymax = pmax(att_index, 100)),
    fill = NBA_BLUE, alpha = 0.15
  ) +
  geom_hline(yintercept = 100, linetype = "dashed",
             colour = "#9CA3AF", linewidth = 0.6) +
  geom_vline(xintercept = -0.5, linetype = "dashed",
             colour = NBA_GOLD, linewidth = 0.8) +
  geom_line(colour = NBA_RED, linewidth = 1.2) +
  geom_point(colour = NBA_RED, size = 2.5) +
  annotate("text", x = 0.1, y = max(rev_index$att_index),
           label = "Tank onset \u2192", hjust = 0, size = 3,
           colour = NBA_GOLD, fontface = "bold") +
  scale_x_continuous(breaks = -4:8) +
  labs(
    title    = "A) Attendance around tank onset (raw average)",
    subtitle = "Tanking teams only \u2014 t = \u22121 is baseline (100)",
    x        = "Seasons relative to tank onset",
    y        = "Attendance index",
    caption  = "Source: NBA game logs via Kaggle / wyattowalsh"
  ) +
  theme_nba()

save_plot(p_a, "plot_a_raw_index.png")

# =============================================================================
# PLOT B: Event study — TWFE coefficients
# -----------------------------------------------------------------------------
# Coefficients from feols() with team + year FE.
# Grey dots = pre-period (should be ≈ 0 to support parallel trends).
# Blue dots = post-period (the attendance effect of tanking).
# =============================================================================

p_b <- es %>%
  filter(!is.na(event_time)) %>%
  mutate(pre = event_time < 0) %>%
  ggplot(aes(x = event_time, y = estimate)) +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              fill = NBA_BLUE, alpha = 0.12) +
  geom_hline(yintercept = 0, linetype = "dashed",
             colour = "#9CA3AF", linewidth = 0.6) +
  geom_vline(xintercept = -0.5, linetype = "dashed",
             colour = NBA_GOLD, linewidth = 0.8) +
  geom_line(colour = NBA_BLUE, linewidth = 0.8) +
  geom_point(aes(colour = pre), size = 3) +
  scale_colour_manual(
    values = c("TRUE" = "#9CA3AF", "FALSE" = NBA_BLUE),
    guide  = "none"
  ) +
  scale_x_continuous(breaks = -4:6) +
  labs(
    title    = "B) Event study \u2014 TWFE coefficients",
    subtitle = "log(attendance) \u2014 t = \u22121 baseline. Pre-period \u2248 0 supports parallel trends.",
    x        = "Seasons relative to tank onset",
    y        = "Coefficient on log(attendance)",
    caption  = "Team + year FE. SEs clustered by team."
  ) +
  theme_nba()

save_plot(p_b, "plot_b_event_study.png")

# =============================================================================
# PLOT C: Callaway-Sant'Anna aggregated ATT
# -----------------------------------------------------------------------------
# More robust than TWFE when treatment effects differ across tank cohorts.
# Positive and significant ATT from t+3 onwards (~+10-12% attendance).
# =============================================================================

p_c <- cs %>%
  filter(between(event_time, -5, 10)) %>%
  mutate(pre = event_time < 0) %>%
  ggplot(aes(x = event_time, y = att)) +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high),
              fill = NBA_RED, alpha = 0.12) +
  geom_hline(yintercept = 0, linetype = "dashed",
             colour = "#9CA3AF", linewidth = 0.6) +
  geom_vline(xintercept = -0.5, linetype = "dashed",
             colour = NBA_GOLD, linewidth = 0.8) +
  geom_line(colour = NBA_RED, linewidth = 0.8) +
  geom_point(aes(colour = pre), size = 3) +
  scale_colour_manual(
    values = c("TRUE" = "#9CA3AF", "FALSE" = NBA_RED),
    guide  = "none"
  ) +
  scale_x_continuous(breaks = -5:10) +
  labs(
    title    = "C) Callaway\u2013Sant'Anna aggregated ATT",
    subtitle = "Cohort-robust DiD. Positive effect emerges from t+2 onwards.",
    x        = "Seasons relative to tank onset",
    y        = "ATT \u2014 log(attendance)",
    caption  = "Never-treated teams as control group. 500 bootstrap iterations."
  ) +
  theme_nba()

save_plot(p_c, "plot_c_cs_att.png")

# =============================================================================
# PLOT D: Win % trajectories for all tanking franchises
# -----------------------------------------------------------------------------
# Grey lines = all tanking teams. Four notable rebuilds highlighted.
# Red dots mark individual tank seasons (win_pct < threshold for 2+ years).
# =============================================================================

highlight <- c(
  "Philadelphia 76ers",
  "Oklahoma City Thunder",
  "Cleveland Cavaliers",
  "Chicago Bulls"
)

highlight_colours <- c(
  "Philadelphia 76ers"   = NBA_BLUE,
  "Oklahoma City Thunder"= NBA_GOLD,
  "Cleveland Cavaliers"  = "#6B2737",
  "Chicago Bulls"        = NBA_RED
)

p_d <- ggplot() +
  # All tanking teams in grey
  geom_line(
    data    = filter(panel, ever_tanked == 1),
    mapping = aes(x = season, y = win_pct, group = team_name),
    colour  = "#D1C9B8", linewidth = 0.5, alpha = 0.7
  ) +
  # Highlighted franchises
  geom_line(
    data    = filter(panel, team_name %in% highlight),
    mapping = aes(x = season, y = win_pct, colour = team_name),
    linewidth = 1.2
  ) +
  # Tank season dots
  geom_point(
    data    = filter(panel, tank == 1),
    mapping = aes(x = season, y = win_pct),
    colour  = NBA_RED, size = 1.8, alpha = 0.7
  ) +
  # Tank threshold line
  geom_hline(yintercept = 0.35, linetype = "dashed",
             colour = NBA_RED, linewidth = 0.5, alpha = 0.7) +
  annotate("text", x = 2000, y = 0.365,
           label = "Tank threshold (0.35)", hjust = 0,
           size = 3, colour = NBA_RED) +
  scale_colour_manual(values = highlight_colours) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_x_continuous(breaks = seq(2000, 2022, 4)) +
  labs(
    title    = "D) Win % trajectories \u2014 tanking franchises",
    subtitle = "Red dots = tank seasons. Highlighted = notable rebuilds.",
    x        = "Season",
    y        = "Win percentage",
    colour   = NULL,
    caption  = "Dashed line = 0.35 tank threshold"
  ) +
  theme_nba() +
  theme(legend.position = "bottom")

save_plot(p_d, "plot_d_winpct.png")

# =============================================================================
# COMBINED 2×2 PANEL FIGURE
# =============================================================================

combined <- (p_a | p_b) / (p_c | p_d) +
  plot_annotation(
    title    = "NBA Tanking & Attendance: Empirical Results",
    subtitle = "Panel data: 30 franchises \u00d7 22 seasons (2000\u20132022)",
    theme    = theme(
      plot.title       = element_text(face = "bold", size = 16, colour = "#0D1117"),
      plot.subtitle    = element_text(size = 11, colour = "#6B7280"),
      plot.background  = element_rect(fill = BG_COL, colour = NA)
    )
  )

save_plot(combined, "nba_tanking_results.png", w = 14, h = 10)

message("\n✓ All plots saved to outputs/")
