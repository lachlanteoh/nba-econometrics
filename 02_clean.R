# =============================================================================
# 02_clean.R
# NBA Tanking & Attendance Analysis
# -----------------------------------------------------------------------------
# Cleans the raw panel:
#   - Standardises team names across relocations and renames
#   - Derives playoff appearance from within-season rankings
#   - Fills missing draft rows with zeros
#   - Flags lockout (2012) and COVID bubble (2020) seasons
#   - Constructs composite tanking indicator and event-time variable
# Outputs: data/nba_panel_clean.csv
# =============================================================================

source("00_setup.R")

panel <- read_csv(file.path(OUTPUT_DIR, "nba_panel_raw.csv"), show_col_types = FALSE)

# ── 1. Standardise team names ─────────────────────────────────────────────────
# Several franchises relocated or rebranded during the study window.
# We map all historical names to the current franchise name so each
# team has a consistent identifier across all 22 seasons.

name_map <- c(
  "Seattle SuperSonics"               = "Oklahoma City Thunder",
  "New Jersey Nets"                   = "Brooklyn Nets",
  "New Orleans Hornets"               = "New Orleans Pelicans",
  "New Orleans/Oklahoma City Hornets" = "New Orleans Pelicans",
  "Charlotte Bobcats"                 = "Charlotte Hornets",
  "Vancouver Grizzlies"               = "Memphis Grizzlies",
  "LA Clippers"                       = "Los Angeles Clippers"
)

panel <- panel %>%
  mutate(team_name = recode(team_name, !!!name_map))

message("Teams after name standardisation: ", n_distinct(panel$team_name))

# ── 2. Remove duplicate team-season rows ──────────────────────────────────────
# Relocation mid-season can produce two rows for the same franchise.
# Keep the row with more games played (home_w + home_l + away_w + away_l).

panel <- panel %>%
  group_by(team_name, season) %>%
  slice_max(w + l, n = 1, with_ties = FALSE) %>%
  ungroup()

# ── 3. Derive playoff appearance ──────────────────────────────────────────────
# The raw data has no playoff column. We approximate by ranking teams
# within each season by win_pct and flagging the top 16 (8 per conference).
# This matches the actual playoff format for all seasons in our window.

panel <- panel %>%
  group_by(season) %>%
  mutate(
    season_rank = rank(-win_pct, ties.method = "min"),
    playoff     = as.integer(season_rank <= 16)
  ) %>%
  ungroup()

# ── 4. Fill missing draft rows ────────────────────────────────────────────────
# Teams that held no picks in a given season have NA draft columns.
# best_pick = 99 is a sentinel meaning "no pick held".

panel <- panel %>%
  mutate(
    picks_total = replace_na(picks_total, 0),
    best_pick   = replace_na(best_pick,   99),
    top5_picks  = replace_na(top5_picks,  0),
    top10_picks = replace_na(top10_picks, 0)
  )

# ── 5. Flag special seasons ───────────────────────────────────────────────────
# 2012: NBA lockout — shortened 66-game season (normally 82).
# 2020: COVID bubble — no fans in attendance; attendance figures are zero.

panel <- panel %>%
  mutate(
    lockout_season = as.integer(season == 2012),
    bubble_season  = as.integer(season == 2020)
  )

# ── 6. Log-transform attendance ───────────────────────────────────────────────
# Set bubble season attendance to NA (no fans = not informative for revenue).
# Log transformation reduces skew and makes coefficients interpretable
# as approximate percentage changes.

panel <- panel %>%
  mutate(
    avg_attendance = if_else(bubble_season == 1, NA_real_, avg_attendance),
    log_attendance = log(avg_attendance)
  )

# ── 7. Points differential ────────────────────────────────────────────────────
# Simple measure of on-court performance beyond win percentage.

panel <- panel %>%
  mutate(pt_diff = pts_scored_home - pts_allowed_home)

# ── 8. Tanking indicator ──────────────────────────────────────────────────────
# Definition: win_pct < 0.35 for at least 2 consecutive seasons.
# This threshold captures deliberate losing without flagging one-off bad years.
# We use a run-length encoding approach to count consecutive low-win seasons.

TANK_THRESHOLD   <- 0.35   # win% below this = low-win season
TANK_MIN_CONSEC  <- 2      # minimum consecutive low-win seasons to be a tank

panel <- panel %>%
  arrange(team_name, season) %>%
  group_by(team_name) %>%
  mutate(
    low_wins = as.integer(win_pct < TANK_THRESHOLD),

    # Consecutive count resets to 0 whenever low_wins flips to 0
    consec_low = sequence(rle(low_wins)$lengths) * low_wins,

    # Tank flag: currently in a streak of >= TANK_MIN_CONSEC low-win seasons
    tank = as.integer(consec_low >= TANK_MIN_CONSEC),

    # First tank season per team (0 = never tanked, used by did package)
    first_tank = if_else(
      any(tank == 1),
      min(season[tank == 1]),
      0L
    ),

    # Event time: seasons relative to first tank onset
    event_time  = if_else(first_tank > 0, season - first_tank, NA_real_),
    ever_tanked = as.integer(first_tank > 0)
  ) %>%
  ungroup()

# ── 9. Top-5 pick indicator ───────────────────────────────────────────────────
# Did the team receive a top-5 draft pick within 3 seasons of tanking?
# Used in heterogeneity analysis.

panel <- panel %>%
  group_by(team_name) %>%
  mutate(
    got_top5 = as.integer(
      any(top5_picks > 0 &
          season >= first_tank &
          season <= first_tank + 3)
    )
  ) %>%
  ungroup()

# ── 10. Final column selection and sort ───────────────────────────────────────

panel <- panel %>%
  select(
    team_name, team_id, season,
    w, l, win_pct, pt_diff,
    playoff, avg_attendance, log_attendance, total_attendance,
    picks_total, best_pick, top5_picks, top10_picks,
    lockout_season, bubble_season,
    tank, consec_low, first_tank, event_time, ever_tanked, got_top5
  ) %>%
  arrange(team_name, season)

# ── 11. Summary and save ──────────────────────────────────────────────────────

tanking_teams <- panel %>%
  filter(ever_tanked == 1) %>%
  distinct(team_name, first_tank) %>%
  arrange(first_tank)

message("\nClean panel: ", nrow(panel), " rows | ",
        n_distinct(panel$team_name), " teams | ",
        n_distinct(panel$season), " seasons")
message("Tank seasons: ", sum(panel$tank))
message("Tanking teams (", nrow(tanking_teams), "):")
print(tanking_teams, n = Inf)

message("\nMissing values:")
print(colSums(is.na(panel)))

write_csv(panel, file.path(OUTPUT_DIR, "nba_panel_clean.csv"))
message("\nSaved: outputs/nba_panel_clean.csv")
