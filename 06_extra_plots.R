# =============================================================================
# 06_extra_plots.R
# NBA Tanking & Revenue Analysis
# -----------------------------------------------------------------------------
# Four additional plots designed to directly answer "is tanking worth it?":
#
#   G) Before/after bar chart — revenue pre vs post tank per franchise
#   H) Revenue vs win% scatter — coloured by tank status
#   I) Heatmap — revenue growth rate by team × season
#   J) Density plot — revenue distribution tanking vs non-tanking
#
# No rlang, slider, or ggrepel dependency — base tidyverse only.
# =============================================================================

source("00_setup.R")

panel <- read_csv(file.path(OUTPUT_DIR, "nba_panel_clean.csv"),
                  show_col_types = FALSE)

NBA_RED  <- "#C8102E"
NBA_BLUE <- "#1D428A"
NBA_GOLD <- "#F7B731"
BG_COL   <- "#F4F1EB"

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
# PLOT G: Before/after bar chart — revenue per tanking franchise
# =============================================================================
# The most direct answer to "is tanking worth it?" for each franchise.
# Shows average revenue in the 3 seasons before vs 3 seasons after the tank.
# Ordered by post-tank revenue so winners are obvious.

before_after <- panel %>%
  filter(ever_tanked == 1, !is.na(revenue_m)) %>%
  group_by(team_name) %>%
  summarise(
    pre_rev  = mean(revenue_m[between(event_time, -3, -1)], na.rm = TRUE),
    post_rev = mean(revenue_m[between(event_time,  2,  5)], na.rm = TRUE),
    .groups  = "drop"
  ) %>%
  filter(!is.na(pre_rev), !is.na(post_rev)) %>%
  mutate(
    change     = post_rev - pre_rev,
    pct_change = (post_rev / pre_rev - 1) * 100,
    worth_it   = if_else(post_rev > pre_rev, "Revenue increased", "Revenue decreased"),
    # Shorten names for chart readability
    short_name = str_remove(team_name, "New Orleans |Los Angeles |Golden State |Oklahoma City |San Antonio |Portland Trail |Minnesota |New York |Washington |Philadelphia |Milwaukee |Cleveland |Charlotte |Indiana ") %>%
                 str_remove(" Trail Blazers| Timberwolves"),
    short_name = case_when(
      team_name == "Los Angeles Lakers"    ~ "LA Lakers",
      team_name == "Los Angeles Clippers"  ~ "LA Clippers",
      team_name == "Golden State Warriors" ~ "GS Warriors",
      team_name == "Oklahoma City Thunder" ~ "OKC Thunder",
      team_name == "Portland Trail Blazers"~ "Portland",
      TRUE ~ short_name
    )
  ) %>%
  pivot_longer(c(pre_rev, post_rev),
               names_to = "period", values_to = "revenue") %>%
  mutate(period = recode(period,
                         pre_rev  = "3 seasons before tank",
                         post_rev = "3 seasons after tank"))

# Order teams by post-tank revenue
team_order <- before_after %>%
  filter(period == "3 seasons after tank") %>%
  arrange(desc(revenue)) %>%
  pull(short_name)

before_after <- before_after %>%
  mutate(short_name = factor(short_name, levels = rev(team_order)))

p_g <- ggplot(before_after,
              aes(x = short_name, y = revenue, fill = period)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.65, alpha = 0.9) +
  geom_hline(yintercept = 0, colour = "#0D1117", linewidth = 0.4) +
  coord_flip() +
  scale_fill_manual(
    values = c("3 seasons before tank" = "#9CA3AF",
               "3 seasons after tank"  = NBA_BLUE),
    name = NULL
  ) +
  scale_y_continuous(labels = scales::dollar_format(suffix = "M", scale = 1)) +
  labs(
    title    = "G) Revenue before vs after tank — per franchise",
    subtitle = "Avg revenue in 3 seasons pre-tank vs 3 seasons post-tank. Blue = post.",
    x        = NULL,
    y        = "Average revenue ($M)",
    caption  = "Source: Forbes NBA financials via Rodney Fort Sports Business Data"
  ) +
  theme_nba() +
  theme(legend.position = "top",
        axis.text.y = element_text(size = 8))

save_plot(p_g, "plot_g_before_after.png", w = 8, h = 7)

# =============================================================================
# PLOT H: Revenue vs win% scatter — all team-seasons
# =============================================================================
# Shows the fundamental revenue-winning relationship and where tank seasons sit.
# Faceted by era to show whether the relationship changed over time.

scatter_data <- panel %>%
  filter(!is.na(revenue_m), !is.na(win_pct), bubble_season == 0) %>%
  mutate(
    status = case_when(
      tank == 1        ~ "Tank season",
      playoff == 1     ~ "Playoff season",
      TRUE             ~ "Regular season"
    ),
    era = case_when(
      season <= 2009 ~ "2001\u20132009",
      season <= 2015 ~ "2010\u20132015",
      TRUE           ~ "2016\u20132023"
    )
  )

# League-average trend line per era
era_trend <- scatter_data %>%
  group_by(era) %>%
  summarise(
    lm_intercept = coef(lm(revenue_m ~ win_pct))[1],
    lm_slope     = coef(lm(revenue_m ~ win_pct))[2],
    .groups = "drop"
  )

p_h <- ggplot(scatter_data,
              aes(x = win_pct, y = revenue_m, colour = status)) +
  geom_point(alpha = 0.45, size = 1.6) +
  geom_smooth(method = "lm", se = FALSE, colour = "#0D1117",
              linewidth = 0.8, linetype = "dashed") +
  facet_wrap(~era, scales = "free_y") +
  scale_colour_manual(
    values = c("Tank season"    = NBA_RED,
               "Playoff season" = NBA_BLUE,
               "Regular season" = "#9CA3AF"),
    name = NULL
  ) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_y_continuous(labels = scales::dollar_format(suffix = "M", scale = 1)) +
  labs(
    title    = "H) Revenue vs win % — all team-seasons",
    subtitle = "Red = tank seasons. Blue = playoff seasons. Line = OLS fit per era.",
    x        = "Win percentage",
    y        = "Revenue ($M)",
    caption  = "Each point = one team-season. Bubble season excluded."
  ) +
  theme_nba() +
  theme(legend.position = "top",
        strip.text = element_text(face = "bold", size = 10))

save_plot(p_h, "plot_h_revenue_scatter.png", w = 10, h = 5)

# =============================================================================
# PLOT I: Heatmap — revenue growth rate by team × season
# =============================================================================
# Shows the full panel at once. Revenue growth relative to each team's
# own prior-season revenue. Tank seasons outlined in red.

heatmap_data <- panel %>%
  filter(!is.na(revenue_m), bubble_season == 0) %>%
  arrange(team_name, season) %>%
  group_by(team_name) %>%
  mutate(
    rev_growth = (revenue_m / lag(revenue_m, 1) - 1) * 100
  ) %>%
  ungroup() %>%
  filter(!is.na(rev_growth)) %>%
  # Shorten names
  mutate(short_name = str_replace_all(team_name, c(
    "Los Angeles " = "LA ",
    "Golden State " = "GS ",
    "Oklahoma City " = "OKC ",
    "Portland Trail Blazers" = "Portland",
    "Minnesota Timberwolves" = "Minnesota",
    "New Orleans " = "NO "
  )))

# Order teams: tanking teams first, then alphabetical
team_order_heat <- heatmap_data %>%
  distinct(team_name, short_name) %>%
  mutate(tanker = team_name %in% (panel %>%
    filter(ever_tanked==1) %>% distinct(team_name) %>% pull())) %>%
  arrange(desc(tanker), short_name) %>%
  pull(short_name)

heatmap_data <- heatmap_data %>%
  mutate(short_name = factor(short_name, levels = team_order_heat))

# Cap growth at ±40% for colour scale (outliers distort otherwise)
heatmap_data <- heatmap_data %>%
  mutate(rev_growth_capped = pmin(pmax(rev_growth, -40), 40))

p_i <- ggplot(heatmap_data,
              aes(x = season, y = short_name, fill = rev_growth_capped)) +
  geom_tile(colour = BG_COL, linewidth = 0.3) +
  # Outline tank seasons
  geom_tile(data = filter(heatmap_data, tank == 1),
            colour = NBA_RED, linewidth = 0.8, fill = NA) +
  scale_fill_gradient2(
    low      = NBA_RED,
    mid      = "#F4F1EB",
    high     = NBA_BLUE,
    midpoint = 0,
    limits   = c(-40, 40),
    labels   = function(x) paste0(x, "%"),
    name     = "Revenue\ngrowth"
  ) +
  scale_x_continuous(breaks = seq(2002, 2022, 4)) +
  labs(
    title    = "I) Revenue growth rate — all 30 franchises × all seasons",
    subtitle = "Blue = growth, red = decline. Red outline = tank season. Tanking teams listed first.",
    x        = "Season",
    y        = NULL,
    caption  = "Capped at \u00b140% for colour scale. Source: Forbes via Rodney Fort."
  ) +
  theme_nba() +
  theme(
    axis.text.y      = element_text(size = 7),
    legend.position  = "right",
    panel.grid.major = element_blank()
  )

save_plot(p_i, "plot_i_heatmap.png", w = 11, h = 8)

# =============================================================================
# PLOT J: Density plot — revenue distribution tanking vs non-tanking
# =============================================================================
# Shows the full revenue distribution shift. Three panels:
# (1) During tank, (2) 1-2 years post-tank, (3) 3-5 years post-tank
# compared against never-tanked teams in the same seasons.

density_data <- panel %>%
  filter(!is.na(revenue_m), bubble_season == 0) %>%
  mutate(
    group = case_when(
      ever_tanked == 0                       ~ "Never tanked",
      tank == 1                              ~ "During tank",
      ever_tanked == 1 & between(event_time, 1, 2) ~ "1\u20132 yrs post-tank",
      ever_tanked == 1 & between(event_time, 3, 5) ~ "3\u20135 yrs post-tank",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(group)) %>%
  mutate(group = factor(group, levels = c(
    "Never tanked", "During tank",
    "1\u20132 yrs post-tank", "3\u20135 yrs post-tank"
  )))

# Median per group for reference lines
group_medians <- density_data %>%
  group_by(group) %>%
  summarise(med = median(revenue_m, na.rm = TRUE), .groups = "drop")

group_colours <- c(
  "Never tanked"       = "#9CA3AF",
  "During tank"        = NBA_RED,
  "1\u20132 yrs post-tank" = NBA_GOLD,
  "3\u20135 yrs post-tank" = NBA_BLUE
)

p_j <- ggplot(density_data, aes(x = revenue_m, fill = group, colour = group)) +
  geom_density(alpha = 0.25, linewidth = 0.8) +
  geom_vline(data = group_medians,
             aes(xintercept = med, colour = group),
             linetype = "dashed", linewidth = 0.8) +
  geom_text(data = group_medians,
            aes(x = med, y = 0, label = scales::dollar(med, suffix="M", scale=1),
                colour = group),
            angle = 90, vjust = -0.4, hjust = -0.1, size = 3,
            inherit.aes = FALSE) +
  scale_fill_manual(values = group_colours, name = NULL) +
  scale_colour_manual(values = group_colours, name = NULL) +
  scale_x_continuous(labels = scales::dollar_format(suffix = "M", scale = 1),
                     limits = c(0, 600)) +
  labs(
    title    = "J) Revenue distribution — tanking vs non-tanking",
    subtitle = "Dashed lines = group medians. Shows how revenue distribution shifts over time post-tank.",
    x        = "Revenue ($M)",
    y        = "Density",
    caption  = "Source: Forbes NBA financials via Rodney Fort Sports Business Data"
  ) +
  theme_nba() +
  theme(legend.position = "top")

save_plot(p_j, "plot_j_density.png", w = 9, h = 5)

# =============================================================================
# COMBINED 2×2
# =============================================================================

combined <- (p_g | p_h) / (p_i | p_j) +
  plot_annotation(
    title    = "NBA Tanking: Is It Worth It? \u2014 Supporting Evidence",
    subtitle = "Revenue before/after, win-revenue relationship, full panel heatmap & distribution shift",
    theme    = theme(
      plot.title      = element_text(face = "bold", size = 16, colour = "#0D1117"),
      plot.subtitle   = element_text(size = 11, colour = "#6B7280"),
      plot.background = element_rect(fill = BG_COL, colour = NA)
    )
  )

save_plot(combined, "nba_tanking_extra.png", w = 18, h = 14)
message("\n\u2713 All extra plots saved to outputs/")
