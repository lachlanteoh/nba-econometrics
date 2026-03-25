# =============================================================================
# 02_clean.R
# NBA Tanking & Revenue Analysis
# -----------------------------------------------------------------------------
# Key change from v1: teams can have MULTIPLE distinct tank episodes.
# e.g. Philadelphia 76ers tanked in 2005 AND again in 2014 (The Process).
# Each episode gets its own episode_id and event_time, so the CS-DiD and
# event study treat them as separate treatments.
#
# Also removes dependency on 'slider' package (uses base R zoo::rollmean
# or manual rolling average instead).
# =============================================================================

source("00_setup.R")

panel  <- read_csv(file.path(OUTPUT_DIR, "nba_panel_raw.csv"), show_col_types = FALSE)
forbes <- read_csv("forbes_master.csv",                        show_col_types = FALSE)

# ── 1. Standardise team names ─────────────────────────────────────────────────
name_map <- c(
  "Seattle SuperSonics"               = "Oklahoma City Thunder",
  "New Jersey Nets"                   = "Brooklyn Nets",
  "New Orleans Hornets"               = "New Orleans Pelicans",
  "New Orleans/Oklahoma City Hornets" = "New Orleans Pelicans",
  "Charlotte Bobcats"                 = "Charlotte Hornets",
  "Vancouver Grizzlies"               = "Memphis Grizzlies",
  "LA Clippers"                       = "Los Angeles Clippers"
)
panel <- panel %>% mutate(team_name = recode(team_name, !!!name_map))

# ── 2. Dedup, playoff, draft, flags ──────────────────────────────────────────
panel <- panel %>%
  group_by(team_name, season) %>%
  slice_max(w + l, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  group_by(season) %>%
  mutate(season_rank = rank(-win_pct, ties.method = "min"),
         playoff     = as.integer(season_rank <= 16)) %>%
  ungroup() %>%
  mutate(
    picks_total    = replace_na(picks_total, 0),
    best_pick      = replace_na(best_pick,   99),
    top5_picks     = replace_na(top5_picks,  0),
    top10_picks    = replace_na(top10_picks, 0),
    lockout_season = as.integer(season == 2012),
    bubble_season  = as.integer(season == 2020),
    pt_diff        = pts_scored_home - pts_allowed_home
  )

# ── 3. Tank indicator ─────────────────────────────────────────────────────────
TANK_THRESHOLD  <- 0.35
TANK_MIN_CONSEC <- 2

panel <- panel %>%
  arrange(team_name, season) %>%
  group_by(team_name) %>%
  mutate(
    low_wins       = as.integer(win_pct < TANK_THRESHOLD),
    consec_low     = sequence(rle(low_wins)$lengths) * low_wins,
    win_pct_lag    = lag(win_pct, 1),
    win_pct_change = win_pct - win_pct_lag,

    # Sustained tank: >= 2 consecutive low-win seasons
    tank_sustained = as.integer(consec_low >= TANK_MIN_CONSEC),

    # Single-season intentional tank: sudden collapse from competitive record
    tank_single = as.integer(
      win_pct < TANK_THRESHOLD &
        !is.na(win_pct_lag) &
        win_pct_lag > 0.45 &
        win_pct_change < -0.15
    ),

    tank = as.integer(tank_sustained == 1 | tank_single == 1)
  ) %>%
  ungroup()

# ── 4. Multiple tank episodes per team ───────────────────────────────────────
# A new episode starts when tank goes from 0 → 1 after at least one
# non-tank season since the previous episode ended.
# e.g. Philadelphia: episode 1 = 2005, episode 2 = 2014
#
# We assign each tank season a unique episode_id = "team_YYYY" where YYYY
# is the first season of that episode. This allows the CS-DiD to treat each
# episode as a separate treatment cohort.

panel <- panel %>%
  arrange(team_name, season) %>%
  group_by(team_name) %>%
  mutate(
    # Detect episode starts: tank==1 and previous season was tank==0 (or first season)
    tank_start = tank == 1 & (lag(tank, 1, default = 0) == 0),

    # Cumulative count of episodes per team
    episode_num = cumsum(tank_start) * tank,

    # Episode ID: team + first season of this episode
    episode_id = if_else(
      episode_num > 0,
      paste0(team_name, "_ep", episode_num),
      NA_character_
    ),

    # First season of each episode
    first_tank_season = if_else(
      tank == 1,
      season[tank_start][match(episode_num, cumsum(tank_start)[tank_start])],
      NA_real_
    )
  ) %>%
  ungroup()

# ── 5. Event time relative to each episode ───────────────────────────────────
# Each team-season gets an event_time relative to the START of whichever
# tank episode it belongs to (or is near).
# For non-tank seasons near a tank, we look at the nearest episode.

panel <- panel %>%
  arrange(team_name, season) %>%
  group_by(team_name) %>%
  mutate(
    # For the CS-DiD we need a single first_treat per unit.
    # We use the FIRST ever tank episode start for ever_tanked/first_tank.
    # Individual episode analysis uses episode_id.
    ever_tanked    = as.integer(any(tank == 1)),
    first_tank     = if_else(ever_tanked == 1, min(season[tank == 1]), 0L),
    event_time     = if_else(ever_tanked == 1, season - first_tank, NA_real_),

    # Also compute event time relative to NEAREST episode start
    # (useful for multi-episode teams in the event study)
    event_time_nearest = {
      episode_starts <- season[tank_start & tank == 1]
      if (length(episode_starts) == 0) {
        rep(NA_real_, n())
      } else {
        sapply(season, function(s) {
          diffs <- s - episode_starts
          nearest <- episode_starts[which.min(abs(diffs))]
          s - nearest
        })
      }
    }
  ) %>%
  ungroup()

# ── 6. Top-5 pick per episode ─────────────────────────────────────────────────
panel <- panel %>%
  group_by(team_name) %>%
  mutate(
    got_top5 = as.integer(
      any(top5_picks > 0 & season >= first_tank & season <= first_tank + 3)
    )
  ) %>%
  ungroup()

# ── 7. Merge Forbes data ──────────────────────────────────────────────────────
panel <- panel %>% left_join(forbes, by = c("team_name", "season"))

# ── 8. Interpolate missing seasons (2017, 2020, 2023) ────────────────────────
interpolate_series <- function(x) {
  if (sum(!is.na(x)) < 2) return(x)
  approx(seq_along(x), x, xout = seq_along(x),
         method = "linear", rule = 1)$y
}

panel <- panel %>%
  arrange(team_name, season) %>%
  group_by(team_name) %>%
  mutate(
    revenue_m_i = interpolate_series(revenue_m),
    value_m_i   = interpolate_series(value_m),
    ticket_i    = interpolate_series(avg_ticket_price),
    fci_i       = interpolate_series(fan_cost_index)
  ) %>%
  ungroup()

# ── 9. Log-transform outcomes ─────────────────────────────────────────────────
panel <- panel %>%
  mutate(
    avg_attendance = if_else(bubble_season == 1, NA_real_, avg_attendance),
    log_attendance = log(avg_attendance),
    log_revenue    = log(revenue_m_i),
    log_value      = log(value_m_i),
    log_ticket     = log(ticket_i),
    log_fci        = log(fci_i)
  )

# ── 10. Final column selection ────────────────────────────────────────────────
panel <- panel %>%
  select(
    team_name, team_id, season,
    w, l, win_pct, pt_diff, playoff,
    tank, tank_sustained, tank_single, consec_low,
    episode_num, episode_id, first_tank_season,
    first_tank, event_time, event_time_nearest, ever_tanked, got_top5,
    avg_attendance, log_attendance, total_attendance,
    revenue_m, log_revenue, value_m, log_value,
    avg_ticket_price, log_ticket, fan_cost_index, log_fci,
    picks_total, best_pick, top5_picks, top10_picks,
    lockout_season, bubble_season
  ) %>%
  arrange(team_name, season)

# ── 11. Summary ───────────────────────────────────────────────────────────────
# Show all episodes, not just first tank
all_episodes <- panel %>%
  filter(tank == 1) %>%
  group_by(team_name, episode_num) %>%
  summarise(
    start   = min(season),
    end     = max(season),
    seasons = n(),
    .groups = "drop"
  ) %>%
  arrange(start)

message("\nClean panel: ", nrow(panel), " rows | ",
        n_distinct(panel$team_name), " teams | ",
        n_distinct(panel$season), " seasons")
message("Total tank episodes: ", nrow(all_episodes))
message("\nAll tank episodes:")
print(all_episodes, n = Inf)

write_csv(panel, file.path(OUTPUT_DIR, "nba_panel_clean.csv"))
message("\nSaved: outputs/nba_panel_clean.csv")
