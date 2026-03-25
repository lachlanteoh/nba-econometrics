# =============================================================================
# 01_extract.R
# NBA Tanking & Attendance Analysis
# -----------------------------------------------------------------------------
# Connects to nba.sqlite and extracts three tables:
#   - Season win/loss records (from game table)
#   - Home attendance per team per season (from game + game_info)
#   - Draft pick history (from draft_history)
# Outputs: data/nba_panel_raw.csv
# =============================================================================

source("00_setup.R")

conn <- dbConnect(RSQLite::SQLite(), DB_PATH)

# ── 1. Season win/loss records ────────────────────────────────────────────────
# The game table stores one row per game with home + away results.
# season_id format is "1YYYY" — we strip the leading "1" to get the year.
# We aggregate home and away records separately then combine.

message("Extracting game records...")

games_raw <- dbGetQuery(conn, "
  SELECT
    season_id,
    team_id_home, team_name_home,
    team_id_away, team_name_away,
    wl_home, wl_away,
    pts_home, pts_away,
    game_id
  FROM game
  WHERE season_type = 'Regular Season'
") %>%
  mutate(season = as.integer(substr(season_id, 2, 5)))

message("  Game rows: ", nrow(games_raw),
        " | Seasons: ", min(games_raw$season), "-", max(games_raw$season))

# Home record
home <- games_raw %>%
  group_by(team_id = team_id_home, team_name = team_name_home, season) %>%
  summarise(
    home_w           = sum(wl_home == "W", na.rm = TRUE),
    home_l           = sum(wl_home == "L", na.rm = TRUE),
    pts_scored_home  = mean(pts_home, na.rm = TRUE),
    pts_allowed_home = mean(pts_away, na.rm = TRUE),
    .groups = "drop"
  )

# Away record
away <- games_raw %>%
  group_by(team_id = team_id_away, team_name = team_name_away, season) %>%
  summarise(
    away_w = sum(wl_away == "W", na.rm = TRUE),
    away_l = sum(wl_away == "L", na.rm = TRUE),
    .groups = "drop"
  )

# Combined season record
standings <- home %>%
  left_join(away, by = c("team_id", "team_name", "season")) %>%
  mutate(
    w       = home_w + away_w,
    l       = home_l + away_l,
    win_pct = w / (w + l)
  )

# ── 2. Attendance per team per season ─────────────────────────────────────────
# game_info holds per-game attendance; we join to game for team + season info.

message("Extracting attendance...")

attendance <- dbGetQuery(conn, "
  SELECT
    g.team_id_home                    AS team_id,
    substr(g.season_id, 2, 5)        AS season,
    gi.attendance
  FROM game g
  JOIN game_info gi ON g.game_id = gi.game_id
  WHERE g.season_type = 'Regular Season'
") %>%
  mutate(season = as.integer(season)) %>%
  group_by(team_id, season) %>%
  summarise(
    avg_attendance   = mean(attendance, na.rm = TRUE),
    total_attendance = sum(attendance,  na.rm = TRUE),
    .groups = "drop"
  )

message("  Attendance rows: ", nrow(attendance))

# ── 3. Draft pick history ─────────────────────────────────────────────────────
# Summarise picks per team per season: total picks, best pick, top-5/top-10.

message("Extracting draft data...")

drafts <- dbGetQuery(conn, "
  SELECT
    team_id,
    season,
    COUNT(*)                                            AS picks_total,
    MIN(overall_pick)                                   AS best_pick,
    SUM(CASE WHEN overall_pick <= 5  THEN 1 ELSE 0 END) AS top5_picks,
    SUM(CASE WHEN overall_pick <= 10 THEN 1 ELSE 0 END) AS top10_picks
  FROM draft_history
  WHERE draft_type = 'Draft'
    AND season >= 2000
  GROUP BY team_id, season
") %>%
  mutate(season = as.integer(season))

message("  Draft rows: ", nrow(drafts))

# ── 4. Merge into panel ───────────────────────────────────────────────────────

panel <- standings %>%
  left_join(attendance, by = c("team_id", "season")) %>%
  left_join(drafts,     by = c("team_id", "season")) %>%
  filter(season >= 2000) %>%
  arrange(team_name, season)

message("\nRaw panel: ", nrow(panel), " rows | ",
        n_distinct(panel$team_name), " teams | ",
        n_distinct(panel$season), " seasons")

# ── 5. Save ───────────────────────────────────────────────────────────────────

write_csv(panel, file.path(OUTPUT_DIR, "nba_panel_raw.csv"))
message("Saved: outputs/nba_panel_raw.csv")

dbDisconnect(conn)
