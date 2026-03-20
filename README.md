# NBA Tanking & Attendance Analysis

Empirical panel data analysis testing whether deliberate losing ("tanking")
improves NBA franchise attendance in the long run.

## Research question

Does tanking (sustaining multiple consecutive low-win seasons to accumulate
draft picks) generate a statistically significant attendance recovery relative
to franchises that did not tank?

## Key findings

- Tanking teams show a **−7% attendance dip** in the year before tank onset
  (consistent with deteriorating performance pre-tank)
- From **t+3 onwards**, the Callaway–Sant'Anna ATT is **+10–12%** vs
  never-treated franchises, with CIs excluding zero
- TWFE pre-period coefficients are statistically indistinct from zero,
  supporting the parallel trends assumption
- Heterogeneity: teams that landed a top-5 pick within 3 seasons show
  stronger recovery, but the sample is small

## Data

| Source | Table | Variables |
|--------|-------|-----------|
| Kaggle / wyattowalsh (`nba.sqlite`) | `game` | Win/loss records, points |
| Kaggle / wyattowalsh (`nba.sqlite`) | `game_info` | Per-game attendance |
| Kaggle / wyattowalsh (`nba.sqlite`) | `draft_history` | Draft pick number |

**Coverage:** 30 franchises × 22 seasons (2000–2022), ~626 team-season observations.

## Scripts

Run in order:

```
00_setup.R          Install packages, set paths
01_extract.R        Query SQLite → outputs/nba_panel_raw.csv
02_clean.R          Clean + build tanking indicator → outputs/nba_panel_clean.csv
03_analysis.R       TWFE, event study, CS-DiD, heterogeneity → outputs/*.csv / *.txt
04_plots.R          ggplot2 figures → outputs/*.png
05_fan_elasticity.R Interactive Shiny app — fan elasticity by franchise
```

## Setup

1. Download `nba.sqlite` from
   [Kaggle — wyattowalsh/basketball](https://www.kaggle.com/datasets/wyattowalsh/basketball)
2. Update `DB_PATH` in `00_setup.R` to point to your file
3. Open RStudio, set working directory to this folder
4. Run `source("00_setup.R")` — this installs all packages
5. Run scripts 01–05 in order (05 launches an interactive Shiny app)

## Packages

| Package | Purpose |
|---------|---------|
| `DBI` + `RSQLite` | SQLite database connection |
| `tidyverse` | Data wrangling + ggplot2 |
| `fixest` | Two-way fixed effects regression |
| `did` | Callaway–Sant'Anna staggered DiD |
| `broom` | Tidy model output |
| `patchwork` | Combine ggplot2 panels |
| `shiny` | Interactive fan elasticity app |
| `plotly` | Interactive scatter plot |
| `DT` | Interactive results table |

## Tanking indicator

A team-season is flagged as a tank if:
- `win_pct < 0.35` **and**
- the team has been below this threshold for **≥ 2 consecutive seasons**

This avoids flagging one-off bad seasons as intentional tanking.

## Limitations and Future Research

- No salary/payroll data in this dataset — payroll contraction
  (a strong signal of intentional tanking) cannot be included
- Attendance is used as a revenue proxy — Forbes franchise valuations
  would be a more direct measure but require separate data collection
- 30 teams × 22 seasons is a short panel — estimates have wide confidence
  intervals and should be interpreted cautiously

## Repository

github.com/lachlantxt/nba-economics
