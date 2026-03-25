# =============================================================================
# 04_plots.R
# NBA Tanking & Revenue Analysis
# -----------------------------------------------------------------------------
# Produces six publication-quality figures:
#   A) Raw attendance index around tank onset
#   B) TWFE coefficients — all five outcomes
#   C) Event study — attendance vs revenue vs value
#   D) Callaway-Sant'Anna ATT — attendance + revenue + value
#   E) Win % trajectories — tanking franchises
#   F) "Is tanking worth it?" — NPV summary panel
#
# Outputs: outputs/plot_*.png, outputs/nba_tanking_results.png
# =============================================================================
source("00_setup.R")

panel    <- read_csv(file.path(OUTPUT_DIR, "nba_panel_clean.csv"),   show_col_types = FALSE)
es       <- read_csv(file.path(OUTPUT_DIR, "event_study_coefs.csv"), show_col_types = FALSE)
cs       <- read_csv(file.path(OUTPUT_DIR, "cs_att.csv"),            show_col_types = FALSE)
het      <- read_csv(file.path(OUTPUT_DIR, "heterogeneity.csv"),     show_col_types = FALSE)
npv_data <- read_csv(file.path(OUTPUT_DIR, "npv_summary.csv"),       show_col_types = FALSE)

# ── Palette & theme ───────────────────────────────────────────────────────────
NBA_RED  <- "#C8102E"
NBA_BLUE <- "#1D428A"
NBA_GOLD <- "#F7B731"
BG_COL   <- "#F4F1EB"

OUTCOME_COLOURS <- c(
  log_attendance = NBA_BLUE,
  log_revenue    = NBA_RED,
  log_value      = "#2D6A4F",
  log_ticket     = NBA_GOLD,
  log_fci        = "#6B4C9A"
)

OUTCOME_LABELS <- c(
  log_attendance = "Attendance",
  log_revenue    = "Revenue",
  log_value      = "Franchise value",
  log_ticket     = "Ticket price",
  log_fci        = "Fan cost index"
)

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
# =============================================================================

rev_index <- panel %>%
  filter(ever_tanked == 1, !is.na(log_attendance), between(event_time, -4, 8)) %>%
  group_by(event_time) %>%
  summarise(mean_log = mean(log_attendance, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    baseline  = mean_log[event_time == -1],
    att_index = (exp(mean_log) / exp(baseline)) * 100
  )

p_a <- ggplot(rev_index, aes(x = event_time, y = att_index)) +
  geom_ribbon(aes(ymin = pmin(att_index,100), ymax=100), fill=NBA_RED, alpha=0.15) +
  geom_ribbon(aes(ymin=100, ymax=pmax(att_index,100)), fill=NBA_BLUE, alpha=0.15) +
  geom_hline(yintercept=100, linetype="dashed", colour="#9CA3AF", linewidth=0.6) +
  geom_vline(xintercept=-0.5, linetype="dashed", colour=NBA_GOLD, linewidth=0.8) +
  geom_line(colour=NBA_RED, linewidth=1.2) +
  geom_point(colour=NBA_RED, size=2.5) +
  annotate("text", x=0.1, y=max(rev_index$att_index, na.rm=TRUE),
           label="Tank onset \u2192", hjust=0, size=3, colour=NBA_GOLD, fontface="bold") +
  scale_x_continuous(breaks=-4:8) +
  labs(title="A) Attendance around tank onset (raw average)",
       subtitle="Tanking teams only \u2014 t = \u22121 is baseline (100)",
       x="Seasons relative to tank onset", y="Attendance index",
       caption="Source: NBA game logs via Kaggle / wyattowalsh") +
  theme_nba()

save_plot(p_a, "plot_a_raw_index.png")

# =============================================================================
# PLOT B: TWFE tank coefficients — all five outcomes
# =============================================================================

# Read from twfe_results.txt isn't practical — recompute betas from es coefs
# as a proxy. Instead build from heterogeneity file which has betas.
# Better: use saved TWFE result objects (not saved to disk) — so we rerun
# lightweight TWFE here for plotting only.

reg_data <- panel %>% filter(bubble_season==0, lockout_season==0)

twfe_plot_data <- purrr::map_dfr(names(OUTCOME_LABELS), function(outcome) {
  data_sub <- reg_data %>% filter(!is.na(.data[[outcome]]))
  if (nrow(data_sub) < 50) return(NULL)
  mod <- feols(
    as.formula(paste(outcome,
                     "~ tank + playoff + pt_diff | team_name + season")),
    data=data_sub, cluster=~team_name
  )
  tibble(
    outcome    = outcome,
    label      = OUTCOME_LABELS[[outcome]],
    beta       = coef(mod)["tank"],
    se         = se(mod)["tank"],
    ci_low     = coef(mod)["tank"] - 1.96 * se(mod)["tank"],
    ci_high    = coef(mod)["tank"] + 1.96 * se(mod)["tank"],
    pct_change = (exp(coef(mod)["tank"]) - 1) * 100
  )
})

p_b <- ggplot(twfe_plot_data, aes(x = reorder(label, beta), y = beta, colour = outcome)) +
  geom_hline(yintercept=0, linetype="dashed", colour="#9CA3AF", linewidth=0.6) +
  geom_errorbar(aes(ymin=ci_low, ymax=ci_high), width=0.2, linewidth=1) +
  geom_point(size=4) +
  geom_text(aes(label=sprintf("%+.1f%%", pct_change)),
            hjust=-0.3, size=3.2, colour="#0D1117") +
  scale_colour_manual(values=OUTCOME_COLOURS, guide="none") +
  coord_flip() +
  labs(title="B) TWFE tank effect — all five outcomes",
       subtitle="Point = β, bars = 95% CI. % = approximate change during tank.",
       x=NULL, y="Log-point coefficient",
       caption="Team + year FE. SEs clustered by team.") +
  theme_nba()

save_plot(p_b, "plot_b_twfe_all_outcomes.png")

# =============================================================================
# PLOT C: Event study — attendance + revenue + value
# =============================================================================

es_sub <- es %>%
  filter(outcome %in% c("log_attendance","log_revenue","log_value"),
         !is.na(event_time), between(event_time, -4, 6)) %>%
  mutate(label = OUTCOME_LABELS[outcome])

p_c <- ggplot(es_sub, aes(x=event_time, y=estimate, colour=outcome, fill=outcome)) +
  geom_ribbon(aes(ymin=ci_low, ymax=ci_high), alpha=0.10, colour=NA) +
  geom_hline(yintercept=0, linetype="dashed", colour="#9CA3AF", linewidth=0.5) +
  geom_vline(xintercept=-0.5, linetype="dashed", colour=NBA_GOLD, linewidth=0.8) +
  geom_line(linewidth=0.9) +
  geom_point(aes(shape=outcome %in% c("log_attendance") & event_time < 0),
             size=2.5) +
  scale_colour_manual(values=OUTCOME_COLOURS, labels=OUTCOME_LABELS, name=NULL) +
  scale_fill_manual(values=OUTCOME_COLOURS, guide="none") +
  scale_shape_manual(values=c(16,1), guide="none") +
  scale_x_continuous(breaks=-4:6) +
  labs(title="C) Event study \u2014 TWFE coefficients",
       subtitle="log-point change vs t = \u22121 baseline. Shading = 95% CI.",
       x="Seasons relative to tank onset",
       y="Coefficient",
       caption="Team + year FE. SEs clustered by team.") +
  theme_nba() +
  theme(legend.position="top")

save_plot(p_c, "plot_c_event_study.png")

# =============================================================================
# PLOT D: Callaway-Sant'Anna — attendance + revenue + value
# =============================================================================

cs_sub <- cs %>%
  filter(outcome %in% c("log_attendance","log_revenue","log_value"),
         between(event_time, -5, 10)) %>%
  mutate(label = OUTCOME_LABELS[outcome])

p_d <- ggplot(cs_sub, aes(x=event_time, y=att, colour=outcome, fill=outcome)) +
  geom_ribbon(aes(ymin=ci_low, ymax=ci_high), alpha=0.10, colour=NA) +
  geom_hline(yintercept=0, linetype="dashed", colour="#9CA3AF", linewidth=0.5) +
  geom_vline(xintercept=-0.5, linetype="dashed", colour=NBA_GOLD, linewidth=0.8) +
  geom_line(linewidth=0.9) +
  geom_point(size=2.5) +
  scale_colour_manual(values=OUTCOME_COLOURS, labels=OUTCOME_LABELS, name=NULL) +
  scale_fill_manual(values=OUTCOME_COLOURS, guide="none") +
  scale_x_continuous(breaks=-5:10) +
  labs(title="D) Callaway\u2013Sant'Anna aggregated ATT",
       subtitle="Cohort-robust DiD. Never-treated teams as control group.",
       x="Seasons relative to tank onset",
       y="ATT (log-points)",
       caption="500 bootstrap iterations.") +
  theme_nba() +
  theme(legend.position="top")

save_plot(p_d, "plot_d_cs_att.png")

# =============================================================================
# PLOT E: Win % trajectories
# =============================================================================

highlight <- c("Philadelphia 76ers","Oklahoma City Thunder",
               "Cleveland Cavaliers","Chicago Bulls")

highlight_cols <- c(
  "Philadelphia 76ers"    = NBA_BLUE,
  "Oklahoma City Thunder" = NBA_GOLD,
  "Cleveland Cavaliers"   = "#6B2737",
  "Chicago Bulls"         = NBA_RED
)

p_e <- ggplot() +
  geom_line(data=filter(panel, ever_tanked==1),
            aes(x=season, y=win_pct, group=team_name),
            colour="#D1C9B8", linewidth=0.5, alpha=0.7) +
  geom_line(data=filter(panel, team_name %in% highlight),
            aes(x=season, y=win_pct, colour=team_name), linewidth=1.2) +
  geom_point(data=filter(panel, tank==1),
             aes(x=season, y=win_pct), colour=NBA_RED, size=1.8, alpha=0.7) +
  geom_hline(yintercept=0.35, linetype="dashed", colour=NBA_RED,
             linewidth=0.5, alpha=0.7) +
  annotate("text", x=2000, y=0.365, label="Tank threshold (0.35)",
           hjust=0, size=3, colour=NBA_RED) +
  scale_colour_manual(values=highlight_cols) +
  scale_y_continuous(labels=percent_format(accuracy=1)) +
  scale_x_continuous(breaks=seq(2000,2022,4)) +
  labs(title="E) Win % trajectories \u2014 tanking franchises",
       subtitle="Red dots = tank seasons. Highlighted = notable rebuilds.",
       x="Season", y="Win percentage", colour=NULL,
       caption="Dashed line = 0.35 tank threshold") +
  theme_nba() +
  theme(legend.position="bottom")

save_plot(p_e, "plot_e_winpct.png")

# =============================================================================
# PLOT F: Is tanking worth it? — NPV summary
# =============================================================================

npv_val <- as.numeric(npv_data$value[npv_data$metric == "Net NPV of tanking ($M)"])
rev_loss <- abs(as.numeric(npv_data$value[npv_data$metric == "PV of 2-year revenue loss ($M)"]))
val_gain <- as.numeric(npv_data$value[npv_data$metric == "PV of franchise value gain ($M)"])

waterfall_data <- tibble(
  label  = c("Revenue loss\n(t=0 to t+1)", "Franchise value\ngain (t+5)", "Net NPV"),
  value  = c(-rev_loss, val_gain, npv_val),
  type   = c("cost", "gain", if_else(npv_val >= 0, "gain", "cost"))
)

p_f <- ggplot(waterfall_data, aes(x=label, y=value, fill=type)) +
  geom_col(width=0.55, alpha=0.85) +
  geom_hline(yintercept=0, colour="#0D1117", linewidth=0.6) +
  geom_text(aes(label=sprintf("$%+.0fM", value),
                vjust=if_else(value >= 0, -0.4, 1.2)),
            size=4, fontface="bold", colour="#0D1117") +
  scale_fill_manual(values=c("cost"=NBA_RED, "gain"="#2D6A4F"), guide="none") +
  scale_y_continuous(labels=scales::dollar_format(suffix="M")) +
  labs(title="F) Is tanking worth it? — NPV of tanking",
       subtitle="PV of revenue losses vs franchise value gain. Discount rate = 8%.",
       x=NULL, y="Present value ($M)",
       caption="Based on CS-DiD ATT estimates. Baseline = avg franchise at tank onset.") +
  theme_nba()

save_plot(p_f, "plot_f_npv.png")

# =============================================================================
# COMBINED 2×3 PANEL
# =============================================================================

combined <- (p_a | p_b) / (p_c | p_d) / (p_e | p_f) +
  plot_annotation(
    title    = "NBA Tanking: Is It Worth It? — Empirical Results",
    subtitle = "30 franchises \u00d7 22 seasons (2000\u20132023) | Forbes revenue, valuation, ticket & FCI data",
    theme    = theme(
      plot.title      = element_text(face="bold", size=16, colour="#0D1117"),
      plot.subtitle   = element_text(size=11, colour="#6B7280"),
      plot.background = element_rect(fill=BG_COL, colour=NA)
    )
  )

save_plot(combined, "nba_tanking_results.png", w=14, h=18)
message("\n\u2713 All plots saved to outputs/")
